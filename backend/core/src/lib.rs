//! In-memory search over the Hackage Directory, exposed to Haskell via a C ABI.
//!
//! The corpus is a list of packages, each of which holds the contents of all
//! its text files in a single contiguous buffer. Searches are performed with
//! ripgrep's own libraries (grep-regex, grep-searcher), so the regex dialect
//! and line-oriented matching semantics are the same as in `rg`.
//!
//! See Note [Corpus snapshots] and Note [Search budget].

#![allow(clippy::missing_safety_doc)] // the C ABI is documented in Search.hs

use std::collections::HashMap;
use std::ffi::{c_char, c_int};
use std::fs;
use std::io;
use std::path::Path;
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::sync::{Arc, Mutex, MutexGuard, PoisonError};

use grep_matcher::Matcher;
use grep_regex::{RegexMatcher, RegexMatcherBuilder};
use grep_searcher::{Searcher, SearcherBuilder, Sink, SinkContext, SinkMatch};
use rayon::prelude::*;

/* Note [Corpus snapshots]
~~~~~~~~~~~~~~~~~~~~~~~~~~
The corpus holds an Arc<Snapshot>. A search clones the Arc when it starts, so
it sees a consistent set of packages for its entire duration, even if the
corpus is updated in the meantime.

Package directories are immutable once they appear in the Hackage Directory
(the downloader moves them into place atomically and never modifies them), so
an update only needs to load the packages that are new to the manifest. The
rest are shared with the previous snapshot. This keeps the peak memory usage
during an update close to the size of the corpus, rather than double that.
*/

struct File {
    path: Box<str>, // relative to the package directory
    start: usize,
    end: usize,
}

struct Package {
    id: Box<str>,
    files: Vec<File>,
    data: Vec<u8>,
}

#[derive(Default)]
struct Snapshot {
    packages: Vec<Arc<Package>>,
}

pub struct Corpus {
    current: Mutex<Arc<Snapshot>>,
}

impl Corpus {
    // The lock is never held across code that can panic, but don't turn a
    // poisoned mutex into a panic on every subsequent call either.
    fn lock(&self) -> MutexGuard<'_, Arc<Snapshot>> {
        self.current.lock().unwrap_or_else(PoisonError::into_inner)
    }

    fn snapshot(&self) -> Arc<Snapshot> {
        self.lock().clone()
    }
}

// Mimic `rg --sort path` without `--hidden`: entries are visited in the order
// of their file names, and hidden files and directories are skipped.
fn collect_files(
    dir: &Path,
    rel: &str,
    files: &mut Vec<File>,
    data: &mut Vec<u8>,
) -> io::Result<()> {
    let mut entries = fs::read_dir(dir)?.collect::<io::Result<Vec<_>>>()?;
    entries.sort_by_key(|e| e.file_name());
    for entry in entries {
        let name = entry.file_name();
        let Some(name) = name.to_str() else { continue }; // non-UTF-8 path
        if name.starts_with('.') {
            continue;
        }
        let rel_path = if rel.is_empty() { name.to_owned() } else { format!("{rel}/{name}") };
        let file_type = entry.file_type()?;
        if file_type.is_dir() {
            collect_files(&entry.path(), &rel_path, files, data)?;
        } else if file_type.is_file() {
            let contents = fs::read(entry.path())?;
            if contents.contains(&0) {
                continue; // binary file
            }
            let start = data.len();
            data.extend_from_slice(&contents);
            files.push(File { path: rel_path.into(), start, end: data.len() });
        }
    }
    Ok(())
}

fn load_package(packages_dir: &Path, id: &str) -> io::Result<Package> {
    let mut files = Vec::new();
    let mut data = Vec::new();
    collect_files(&packages_dir.join(id), "", &mut files, &mut data)?;
    data.shrink_to_fit();
    Ok(Package { id: id.into(), files, data })
}

/// Bring the corpus in sync with the given list of package ids.
/// Returns the number of packages that failed to load.
fn update(corpus: &Corpus, packages_dir: &Path, ids: &[&str]) -> usize {
    let old = corpus.snapshot();
    let reusable: HashMap<&str, &Arc<Package>> =
        old.packages.iter().map(|p| (&*p.id, p)).collect();
    let failures = std::sync::atomic::AtomicUsize::new(0);
    let packages: Vec<Arc<Package>> = ids
        .par_iter()
        .filter_map(|id| {
            if let Some(p) = reusable.get(id) {
                return Some(Arc::clone(p));
            }
            match load_package(packages_dir, id) {
                Ok(p) => Some(Arc::new(p)),
                Err(err) => {
                    eprintln!("hackage-search-core: could not load {id}: {err}");
                    failures.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                    None
                }
            }
        })
        .collect();
    *corpus.lock() = Arc::new(Snapshot { packages });
    failures.into_inner()
}

/* Note [Search budget]
~~~~~~~~~~~~~~~~~~~~~~~
Finding the next matching file might require scanning a large portion of the
corpus. A foreign call can't be interrupted by the GHC runtime, so if the
client disconnects, the Haskell thread would only notice after the call
returns. To keep cancellation responsive, `hs_search_next` gives up after
scanning SEARCH_BUDGET bytes and returns SEARCH_PENDING; the caller is expected
to simply call it again.
*/
const SEARCH_BUDGET: usize = 32 * 1024 * 1024;

const SEARCH_DONE: c_int = 0;
const SEARCH_FILE: c_int = 1;
const SEARCH_PENDING: c_int = 2;
const SEARCH_ERROR: c_int = 3;

pub struct Search {
    snapshot: Arc<Snapshot>,
    matcher: Result<RegexMatcher, String>,
    searcher: Searcher,
    package_ix: usize,
    file_ix: usize,
    output: Vec<u8>, // the JSON-encoded result, valid until the next call
}

// Equivalent to the relevant subset of `rg --context 2 --json`.
fn new_search(snapshot: Arc<Snapshot>, pattern: &str) -> Search {
    let matcher = no_panic("compiling a regex", Err("internal error".to_owned()), || {
        RegexMatcherBuilder::new()
            .line_terminator(Some(b'\n'))
            .ban_byte(Some(0))
            .build(pattern)
            .map_err(|e| e.to_string())
    });
    let searcher = SearcherBuilder::new()
        .line_number(true)
        .before_context(2)
        .after_context(2)
        .build();
    Search { snapshot, matcher, searcher, package_ix: 0, file_ix: 0, output: Vec::new() }
}

struct FileSink<'a> {
    matcher: &'a RegexMatcher,
    lines: Vec<u8>, // JSON array elements, comma-separated
    matched_lines: u64,
    matches: u64,
}

impl FileSink<'_> {
    fn push_line(&mut self, line_number: Option<u64>, line: &[u8], is_match: bool) -> io::Result<()> {
        let mut submatches = Vec::new();
        if is_match {
            self.matched_lines += 1;
            let haystack = trim_line_terminator(line);
            self.matcher
                .find_iter(haystack, |m| {
                    submatches.push(m);
                    true
                })
                .map_err(io::Error::other)?;
            self.matches += submatches.len() as u64;
        }
        // Lines that aren't valid UTF-8 are not shown, but still counted.
        let Ok(line) = std::str::from_utf8(line) else { return Ok(()) };
        if !self.lines.is_empty() {
            self.lines.push(b',');
        }
        let out = &mut self.lines;
        out.extend_from_slice(b"{\"number\":");
        out.extend_from_slice(line_number.unwrap_or(0).to_string().as_bytes());
        out.extend_from_slice(b",\"parts\":[");
        let mut first = true;
        let mut part = |kind: &str, s: &str| {
            if s.is_empty() {
                return;
            }
            if !first {
                out.push(b',');
            }
            first = false;
            out.extend_from_slice(b"{\"");
            out.extend_from_slice(kind.as_bytes());
            out.extend_from_slice(b"\":");
            serde_json::to_writer(&mut *out, s).unwrap();
            out.push(b'}');
        };
        let mut last = 0;
        for m in submatches {
            // Empty matches (e.g. for `x?`) have nothing to highlight, and
            // they are reported at every byte offset, even inside multi-byte
            // characters. Skip them.
            if m.is_empty() {
                continue;
            }
            // Byte patterns like `(?-u:\xe2)` can match part of a character,
            // so widen the match to character boundaries.
            let start = line.floor_char_boundary(m.start()).max(last);
            let end = line.ceil_char_boundary(m.end()).max(start);
            part("context", &line[last..start]);
            part("match", &line[start..end]);
            last = end;
        }
        part("context", &line[last..]);
        out.extend_from_slice(b"]}");
        Ok(())
    }
}

impl Sink for FileSink<'_> {
    type Error = io::Error;

    fn matched(&mut self, _: &Searcher, mat: &SinkMatch<'_>) -> io::Result<bool> {
        self.push_line(mat.line_number(), mat.bytes(), true)?;
        Ok(true)
    }

    fn context(&mut self, _: &Searcher, ctx: &SinkContext<'_>) -> io::Result<bool> {
        self.push_line(ctx.line_number(), ctx.bytes(), false)?;
        Ok(true)
    }
}

fn trim_line_terminator(line: &[u8]) -> &[u8] {
    line.strip_suffix(b"\n").unwrap_or(line)
}

struct FileResult {
    matched_lines: u64,
    matches: u64,
}

fn search_next(search: &mut Search) -> Result<Option<FileResult>, String> {
    let matcher = match &search.matcher {
        Ok(m) => m,
        Err(e) => return Err(e.clone()),
    };
    let mut scanned = 0;
    while let Some(package) = search.snapshot.packages.get(search.package_ix) {
        while let Some(file) = package.files.get(search.file_ix) {
            search.file_ix += 1;
            let contents = &package.data[file.start..file.end];
            scanned += contents.len();
            let mut sink = FileSink { matcher, lines: Vec::new(), matched_lines: 0, matches: 0 };
            search
                .searcher
                .search_slice(matcher, contents, &mut sink)
                .map_err(|e| e.to_string())?;
            if sink.matched_lines > 0 {
                let out = &mut search.output;
                out.clear();
                out.extend_from_slice(b"{\"type\":\"file\",\"package\":");
                serde_json::to_writer(&mut *out, &*package.id).unwrap();
                out.extend_from_slice(b",\"path\":");
                serde_json::to_writer(&mut *out, &*file.path).unwrap();
                out.extend_from_slice(b",\"lines\":[");
                out.extend_from_slice(&sink.lines);
                out.extend_from_slice(b"]}");
                return Ok(Some(FileResult {
                    matched_lines: sink.matched_lines,
                    matches: sink.matches,
                }));
            }
            if scanned >= SEARCH_BUDGET {
                return Ok(None);
            }
        }
        search.package_ix += 1;
        search.file_ix = 0;
    }
    Ok(None)
}

fn search_is_done(search: &Search) -> bool {
    search.package_ix >= search.snapshot.packages.len()
}

///////////////////////////////// C ABI ////////////////////////////////////////

/* Note [Panics]
~~~~~~~~~~~~~~~~
A panic that reaches an `extern "C"` function aborts the process, i.e. takes
the whole server down. Every entry point that runs non-trivial code (regex
compilation and search, which are driven by user input, and corpus loading)
does so under `no_panic`, which turns a panic into an error result; the panic
hook still logs the details to stderr. The remaining entry points only
allocate, lock (see Corpus::lock), and read fields.

This relies on `panic = "unwind"`, which is pinned in Cargo.toml. Note that
some failures abort regardless of this: running out of memory and stack
overflow.
*/

fn no_panic<T>(what: &str, fallback: T, f: impl FnOnce() -> T) -> T {
    catch_unwind(AssertUnwindSafe(f)).unwrap_or_else(|_| {
        eprintln!("hackage-search-core: panic while {what}");
        fallback
    })
}

// Haskell always passes UTF-8, but don't panic if it doesn't.
unsafe fn str_arg<'a>(ptr: *const c_char, len: usize) -> std::borrow::Cow<'a, str> {
    let bytes = unsafe { std::slice::from_raw_parts(ptr as *const u8, len) };
    String::from_utf8_lossy(bytes)
}

#[unsafe(no_mangle)]
pub extern "C" fn hs_corpus_new() -> *mut Corpus {
    Box::into_raw(Box::new(Corpus { current: Mutex::new(Arc::new(Snapshot::default())) }))
}

/// `ids` is a newline-separated list of package ids.
/// Returns the number of packages that failed to load.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hs_corpus_update(
    corpus: *const Corpus,
    packages_dir: *const c_char,
    packages_dir_len: usize,
    ids: *const c_char,
    ids_len: usize,
) -> usize {
    let corpus = unsafe { &*corpus };
    let packages_dir = unsafe { str_arg(packages_dir, packages_dir_len) };
    let ids = unsafe { str_arg(ids, ids_len) };
    let ids: Vec<&str> = ids.lines().filter(|s| !s.is_empty()).collect();
    // On a panic, the corpus keeps its previous snapshot.
    no_panic("updating the corpus", ids.len(), || update(corpus, Path::new(&*packages_dir), &ids))
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn hs_corpus_stats(
    corpus: *const Corpus,
    packages: *mut u64,
    files: *mut u64,
    bytes: *mut u64,
) {
    let snapshot = unsafe { &*corpus }.snapshot();
    unsafe {
        *packages = snapshot.packages.len() as u64;
        *files = snapshot.packages.iter().map(|p| p.files.len() as u64).sum();
        *bytes = snapshot.packages.iter().map(|p| p.data.len() as u64).sum();
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn hs_search_new(
    corpus: *const Corpus,
    pattern: *const c_char,
    pattern_len: usize,
) -> *mut Search {
    let snapshot = unsafe { &*corpus }.snapshot();
    let pattern = unsafe { str_arg(pattern, pattern_len) };
    Box::into_raw(Box::new(new_search(snapshot, &pattern)))
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn hs_search_free(search: *mut Search) {
    drop(unsafe { Box::from_raw(search) });
}

/// Advance the search. Returns one of:
///   SEARCH_FILE: a matching file was found; `out`/`out_len` point to its
///     JSON encoding, `matched_lines` and `matches` are set.
///   SEARCH_PENDING: the budget was exhausted; call again.
///   SEARCH_DONE: no more results.
///   SEARCH_ERROR: `out`/`out_len` point to the error message.
/// The output buffer is owned by the search and is valid until the next call.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hs_search_next(
    search: *mut Search,
    out: *mut *const u8,
    out_len: *mut usize,
    matched_lines: *mut u64,
    matches: *mut u64,
) -> c_int {
    let search = unsafe { &mut *search };
    // See Note [Panics]
    match no_panic("searching", Err("internal error".to_owned()), || search_next(search)) {
        Ok(Some(r)) => unsafe {
            *out = search.output.as_ptr();
            *out_len = search.output.len();
            *matched_lines = r.matched_lines;
            *matches = r.matches;
            SEARCH_FILE
        },
        Ok(None) if search_is_done(search) => SEARCH_DONE,
        Ok(None) => SEARCH_PENDING,
        Err(e) => unsafe {
            search.output = e.into_bytes();
            search.package_ix = search.snapshot.packages.len();
            *out = search.output.as_ptr();
            *out_len = search.output.len();
            SEARCH_ERROR
        },
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn render(pattern: &str, line: &str) -> String {
        let matcher = new_search(Arc::default(), pattern).matcher.unwrap();
        let mut sink = FileSink { matcher: &matcher, lines: Vec::new(), matched_lines: 0, matches: 0 };
        sink.push_line(Some(1), line.as_bytes(), true).unwrap();
        String::from_utf8(sink.lines).unwrap()
    }

    #[test]
    fn empty_matches_inside_characters() {
        // `x?` matches the empty string at every byte offset, including
        // offsets inside the three-byte em dash.
        assert_eq!(render("x?", "a—b\n"), r#"{"number":1,"parts":[{"context":"a—b\n"}]}"#);
    }

    #[test]
    fn byte_match_inside_character() {
        // Matches the first byte of the em dash only; highlight the whole character.
        assert_eq!(
            render(r"(?-u:\xe2)", "a—b\n"),
            r#"{"number":1,"parts":[{"context":"a"},{"match":"—"},{"context":"b\n"}]}"#
        );
    }

    #[test]
    fn panic_becomes_fallback() {
        assert_eq!(no_panic("testing", 42, || panic!("boom")), 42);
    }

    #[test]
    fn c_abi_end_to_end() {
        let dir = std::env::temp_dir().join(format!("hackage-search-core-test-{}", std::process::id()));
        fs::create_dir_all(dir.join("p-1/src")).unwrap();
        fs::write(dir.join("p-1/src/A.hs"), "a—b\n").unwrap();
        fs::write(dir.join("p-1/.hidden"), "a—b\n").unwrap();
        fs::write(dir.join("p-1/binary"), "a—b\0\n").unwrap();
        let dir_str = dir.to_str().unwrap();
        let ids = "p-1\nmissing-1\n";
        let pattern = "—|x?";
        unsafe {
            let corpus = hs_corpus_new();
            let failures = hs_corpus_update(corpus, dir_str.as_ptr().cast(), dir_str.len(), ids.as_ptr().cast(), ids.len());
            assert_eq!(failures, 1); // missing-1
            let search = hs_search_new(corpus, pattern.as_ptr().cast(), pattern.len());
            let (mut out, mut out_len, mut matched_lines, mut matches) = (std::ptr::null(), 0, 0, 0);
            macro_rules! next {
                () => { hs_search_next(search, &mut out, &mut out_len, &mut matched_lines, &mut matches) };
            }
            assert_eq!(next!(), SEARCH_FILE);
            assert_eq!((matched_lines, matches), (1, 3)); // same as rg, which counts empty matches
            let json = std::str::from_utf8(std::slice::from_raw_parts(out, out_len)).unwrap();
            assert_eq!(
                json,
                r#"{"type":"file","package":"p-1","path":"src/A.hs","lines":[{"number":1,"parts":[{"context":"a"},{"match":"—"},{"context":"b\n"}]}]}"#
            );
            assert_eq!(next!(), SEARCH_DONE);
            hs_search_free(search);
        }
        fs::remove_dir_all(dir).unwrap();
    }

    #[test]
    fn ordinary_match() {
        assert_eq!(
            render("λ+", "f = λλ x\n"),
            r#"{"number":1,"parts":[{"context":"f = "},{"match":"λλ"},{"context":" x\n"}]}"#
        );
    }
}
