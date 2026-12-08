//! In-memory search over the Hackage Directory, exposed to Haskell via a C ABI.
//!
//! The corpus is a list of packages, each of which holds the contents of all
//! its text files in a single contiguous buffer. Searches are performed with
//! ripgrep's own libraries (grep-regex, grep-searcher), so the regex dialect
//! and line-oriented matching semantics are the same as in `rg`.
//!
//! See Note [Corpus snapshots], Note [Search budget] and Note [Result cache].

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
use lru::LruCache;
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
    generation: u64, // incremented on every update
    packages: Vec<Arc<Package>>,
}

pub struct Corpus {
    current: Mutex<Arc<Snapshot>>,
    cache: Mutex<Cache>, // See Note [Result cache]
}

// Locks are never held across code that can panic, but don't turn a poisoned
// mutex into a panic on every subsequent call either.
fn lock<T>(mutex: &Mutex<T>) -> MutexGuard<'_, T> {
    mutex.lock().unwrap_or_else(PoisonError::into_inner)
}

impl Corpus {
    fn snapshot(&self) -> Arc<Snapshot> {
        lock(&self.current).clone()
    }
}

// Mimic `rg --sort path` without `--hidden`: entries are visited in the order
// of their file names, and hidden files and directories are skipped. Returns
// the entries with their names.
fn visible_entries(dir: &Path) -> io::Result<Vec<(String, fs::DirEntry)>> {
    let mut entries = Vec::new();
    for entry in fs::read_dir(dir)? {
        let entry = entry?;
        let Ok(name) = entry.file_name().into_string() else { continue }; // non-UTF-8 path
        if !name.starts_with('.') {
            entries.push((name, entry));
        }
    }
    entries.sort_by(|(a, _), (b, _)| a.cmp(b));
    Ok(entries)
}

fn collect_files(
    dir: &Path,
    rel: &str,
    files: &mut Vec<File>,
    data: &mut Vec<u8>,
) -> io::Result<()> {
    for (name, entry) in visible_entries(dir)? {
        let rel_path = if rel.is_empty() { name } else { format!("{rel}/{name}") };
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

/// The number of bytes `collect_files` would read, without reading the files.
/// It's an overestimate, as binary files are only detected by reading them.
fn files_size(dir: &Path) -> io::Result<u64> {
    let mut size = 0;
    for (_, entry) in visible_entries(dir)? {
        let file_type = entry.file_type()?;
        if file_type.is_dir() {
            size += files_size(&entry.path())?;
        } else if file_type.is_file() {
            size += entry.metadata()?.len();
        }
    }
    Ok(size)
}

/// An estimate of the memory needed for a corpus with the given packages,
/// including the result cache. Packages that can't be read count as empty.
fn memory_needed(packages_dir: &Path, ids: &[&str]) -> u64 {
    let corpus: u64 = ids.par_iter().map(|id| files_size(&packages_dir.join(id)).unwrap_or(0)).sum();
    corpus + CACHE_CAPACITY as u64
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
    let generation = old.generation + 1;
    *lock(&corpus.current) = Arc::new(Snapshot { generation, packages });
    lock(&corpus.cache).reset(generation);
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

A search runs on the calling thread only: the server handles many clients at
once, and they keep the cores busy as it is.
*/
const SEARCH_BUDGET: usize = mebibytes(32);

const fn mebibytes(n: usize) -> usize {
    n * 1024 * 1024
}

const fn megabytes(n: usize) -> usize {
    n * 1000 * 1000
}

/* Note [Result cache]
~~~~~~~~~~~~~~~~~~~~~~
Searches whose output is small enough are cached, keyed by the pattern. An
entry doesn't hold the output itself, only references to the matching files
(see FileRef); on a cache hit, just those files are searched again to render
the results. So an entry costs a few bytes per matching file, while replaying
it costs about as much as rendering its output.

  * Only searches whose output is at most CACHE_OUTPUT_MAX bytes are cached.
    This is the same as the burst allowance in Note [Rate limiting] in
    Search.hs, so cached results are always sent without delay. Larger
    results would gain little from caching, since replaying them would
    approach the cost of a full search.
  * The cache holds up to CACHE_CAPACITY bytes (as accounted for by
    `entry_size`), evicting the least recently used entries.
  * Only searches that run to completion are cached, not failed or abandoned
    ones.
  * Entries are keyed by the file and package match limits and the file
    filter as well as the pattern, since replaying an entry relies on them,
    see Note [Match limits] and Note [File filter]. The search match limit is
    the same for all searches.
  * A FileRef is only meaningful for the snapshot it came from, so entries are
    tagged with a snapshot generation, and the cache is cleared on every
    update. A search that started before an update doesn't populate the new
    cache.
*/
const CACHE_OUTPUT_MAX: usize = megabytes(10);
const CACHE_CAPACITY: usize = mebibytes(400);

/// A file in a snapshot: indices into `Snapshot::packages` and `Package::files`.
#[derive(Clone, Copy)]
struct FileRef {
    package: u32,
    file: u32,
}

type CacheEntry = Arc<[FileRef]>;

/// The pattern, the file and package match limits, and the file filter of a
/// search.
type CacheKey = (Box<str>, u64, u64, FileFilter);

struct Cache {
    generation: u64,
    entries: LruCache<CacheKey, CacheEntry>,
    size: usize,
}

fn entry_size(key: &CacheKey, entry: &CacheEntry) -> usize {
    const OVERHEAD: usize = 128; // hash table slot, LRU links, allocation headers
    OVERHEAD + key.0.len() + std::mem::size_of_val(&**entry)
}

impl Cache {
    fn new() -> Cache {
        Cache { generation: 0, entries: LruCache::unbounded(), size: 0 }
    }

    fn get(&mut self, generation: u64, key: &CacheKey) -> Option<CacheEntry> {
        if generation != self.generation {
            return None;
        }
        self.entries.get(key).cloned()
    }

    fn insert(&mut self, generation: u64, key: CacheKey, entry: CacheEntry) {
        if generation != self.generation {
            return; // the search used an outdated snapshot
        }
        self.size += entry_size(&key, &entry);
        if let Some((key, old)) = self.entries.push(key, entry) {
            self.size -= entry_size(&key, &old);
        }
        while self.size > CACHE_CAPACITY {
            let Some((k, v)) = self.entries.pop_lru() else { break };
            self.size -= entry_size(&k, &v);
        }
    }

    fn reset(&mut self, generation: u64) {
        self.generation = generation;
        self.entries.clear();
        self.size = 0;
    }
}

const SEARCH_DONE: c_int = 0;
const SEARCH_FILE: c_int = 1;
const SEARCH_PENDING: c_int = 2;
const SEARCH_ERROR: c_int = 3;
const SEARCH_PACKAGE: c_int = 4;

/// The scope of a match limit, from the narrowest. See Note [Match limits]
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Limit {
    File = 1,
    Package = 2,
    Search = 3,
}

impl Limit {
    fn name(self) -> &'static str {
        match self {
            Limit::File => "file",
            Limit::Package => "package",
            Limit::Search => "search",
        }
    }
}

/// A matching file.
struct FileResult {
    file: FileRef,
    json: Box<[u8]>,
    matches: u64,
    truncated: Option<Limit>, // See Note [Match limits]
}

/// The package of the results returned so far. See Note [Package summaries]
#[derive(Clone, Copy)]
struct PackageProgress {
    package: u32,
    matches: u64,
    truncated: Option<Limit>, // See Note [Match limits]
}

/* Note [File filter]
~~~~~~~~~~~~~~~~~~~~~
A search goes through all files, only Haskell modules (`.hs`, `.hs-boot`,
`.lhs` and `.lhs-boot`), or only package descriptions (`.cabal`), as the client
asks. The files that the filter excludes are skipped without being searched, so
they don't count towards the budget, see Note [Search budget].

A replayed cache entry lists only the files that the filter of its search
includes, so the filter is part of the cache key.
*/

/// The files a search goes through. See Note [File filter]
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum FileFilter {
    All = 0,
    Haskell = 1,
    Cabal = 2,
}

impl FileFilter {
    fn from_c(filter: c_int) -> Option<FileFilter> {
        match filter {
            0 => Some(FileFilter::All),
            1 => Some(FileFilter::Haskell),
            2 => Some(FileFilter::Cabal),
            _ => None,
        }
    }

    fn includes(self, path: &str) -> bool {
        match self {
            FileFilter::All => true,
            FileFilter::Haskell => [".hs", ".hs-boot", ".lhs", ".lhs-boot"].iter().any(|ext| path.ends_with(ext)),
            FileFilter::Cabal => path.ends_with(".cabal"),
        }
    }
}

/// The position of the first file at or after `ix` that the filter includes,
/// or the end.
fn skip_excluded(files: &[File], filter: FileFilter, ix: usize) -> usize {
    ix + files[ix..].iter().take_while(|f| !filter.includes(&f.path)).count()
}

/// Which files a search goes through.
enum Plan {
    /// All files in the snapshot that the filter includes, starting from the
    /// given position. Once a file is returned, the position is at the next
    /// included file of its package or at its end, see is_past_package.
    All { package_ix: usize, file_ix: usize, filter: FileFilter },
    /// The files from a cache entry, starting from the given position.
    Listed { files: CacheEntry, ix: usize },
}

struct Running {
    matcher: RegexMatcher,
    searcher: Searcher,
    plan: Plan,
    current: Option<FileResult>, // the last returned result
    // Until its summary is returned. See Note [Package summaries]
    package: Option<PackageProgress>,
    matches: u64, // in the results returned so far
    // A file, a package, and the whole search, stop being searched once they
    // have more matches than these. See Note [Match limits]
    file_match_limit: u64,
    package_match_limit: u64,
    search_match_limit: u64,
    // Of the results returned so far, see Note [Match limits]. Once it's
    // Limit::Search, only the first matching line of each package is returned.
    truncated: Option<Limit>,
    summary: Vec<u8>, // the last returned package summary
    // Files returned so far and the size of their output, while it's small
    // enough to be cached. See Note [Result cache]
    recording: Option<(Vec<FileRef>, usize)>,
}

enum State {
    Running(Box<Running>),
    Failed(String),
    Done,
}

pub struct Search {
    corpus: &'static Corpus,
    key: CacheKey, // See Note [Result cache]
    snapshot: Arc<Snapshot>,
    state: State,
    truncated: Option<Limit>, // that of Running, kept once it's done
    error: Vec<u8>, // the error message, valid until the next call
}

fn build_matcher(pattern: &str) -> Result<RegexMatcher, String> {
    no_panic("compiling a regex", Err("internal error".to_owned()), || {
        check_syntax(pattern)?;
        RegexMatcherBuilder::new()
            .line_terminator(Some(b'\n'))
            .ban_byte(Some(0))
            // grep-regex defaults to ripgrep's generous limits (100 MiB and
            // 1000 MiB); use those of the regex crate instead, since patterns
            // come from untrusted users. See Note [Search limits] in Search.hs
            .size_limit(mebibytes(10))
            .dfa_size_limit(mebibytes(2))
            .build(pattern)
            .map_err(|e| e.to_string())
    })
}

// grep-regex parses `(?:PATTERN)` rather than the pattern, which accepts a
// pattern that closes the wrapper and opens a group, as in `a)(b`, and shows
// the wrapper in its error messages. So the pattern is parsed on its own first,
// as grep-regex parses it, but with one level less of its nest limit (250),
// which the wrapper takes up.
fn check_syntax(pattern: &str) -> Result<(), String> {
    regex_syntax::ast::parse::ParserBuilder::new()
        .nest_limit(249)
        .octal(false)
        .ignore_whitespace(false)
        .build()
        .parse(pattern)
        .map(|_| ())
        .map_err(|e| e.to_string())
}

// Equivalent to the relevant subset of `rg --context 2 --json`.
fn build_searcher() -> Searcher {
    SearcherBuilder::new().line_number(true).before_context(2).after_context(2).build()
}

fn new_search(
    corpus: &'static Corpus,
    pattern: &str,
    filter: Option<FileFilter>,
    file_match_limit: u64,
    package_match_limit: u64,
    search_match_limit: u64,
) -> Search {
    // The limit of the search takes precedence. A limit above that of a wider
    // scope has the same effect as it, so it shares cache entries with it.
    let package_match_limit = package_match_limit.min(search_match_limit);
    let file_match_limit = file_match_limit.min(package_match_limit);
    // An unknown filter fails the search; its key is never used.
    let key: CacheKey = (pattern.into(), file_match_limit, package_match_limit, filter.unwrap_or(FileFilter::All));
    let snapshot = corpus.snapshot();
    let cached = lock(&corpus.cache).get(snapshot.generation, &key);
    let matcher = filter.ok_or_else(|| "unknown file filter".to_owned()).and_then(|f| Ok((f, build_matcher(pattern)?)));
    let state = match matcher {
        Err(e) => State::Failed(e),
        Ok((filter, matcher)) => State::Running(Box::new(Running {
            matcher,
            searcher: build_searcher(),
            current: None,
            package: None,
            matches: 0,
            file_match_limit,
            package_match_limit,
            search_match_limit,
            truncated: None,
            summary: Vec::new(),
            recording: if cached.is_some() { None } else { Some((Vec::new(), 0)) },
            plan: match cached {
                Some(files) => Plan::Listed { files, ix: 0 },
                None => Plan::All { package_ix: 0, file_ix: 0, filter },
            },
        })),
    };
    Search { corpus, key, snapshot, state, truncated: None, error: Vec::new() }
}

struct FileSink<'a> {
    matcher: &'a RegexMatcher,
    lines: Vec<u8>, // JSON array elements, comma-separated
    matched_lines: u64,
    matches: u64,
    limit: u64, // the search of the file stops once `matches` exceeds it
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
        Ok(self.matches <= self.limit)
    }

    fn context(&mut self, _: &Searcher, ctx: &SinkContext<'_>) -> io::Result<bool> {
        self.push_line(ctx.line_number(), ctx.bytes(), false)?;
        Ok(true)
    }
}

fn trim_line_terminator(line: &[u8]) -> &[u8] {
    line.strip_suffix(b"\n").unwrap_or(line)
}

/// Search a file, stopping once it has more than `limit` matches, which are
/// those left under the given limit.
fn search_file(
    searcher: &mut Searcher,
    matcher: &RegexMatcher,
    snapshot: &Snapshot,
    file_ref: FileRef,
    (limit, scope): (u64, Limit),
) -> Result<Option<FileResult>, String> {
    let package = &snapshot.packages[file_ref.package as usize];
    let file = &package.files[file_ref.file as usize];
    let mut sink = FileSink { matcher, lines: Vec::new(), matched_lines: 0, matches: 0, limit };
    searcher
        .search_slice(matcher, &package.data[file.start..file.end], &mut sink)
        .map_err(|e| e.to_string())?;
    if sink.matched_lines == 0 {
        return Ok(None);
    }
    let mut out = Vec::with_capacity(sink.lines.len() + package.id.len() + file.path.len() + 48);
    out.extend_from_slice(b"{\"type\":\"file\",\"package\":");
    serde_json::to_writer(&mut out, &*package.id).unwrap();
    out.extend_from_slice(b",\"path\":");
    serde_json::to_writer(&mut out, &*file.path).unwrap();
    out.extend_from_slice(b",\"lines\":[");
    out.extend_from_slice(&sink.lines);
    out.extend_from_slice(b"]");
    let truncated = (sink.matches > limit).then_some(scope);
    if let Some(scope) = truncated {
        out.extend_from_slice(b",\"truncated\":");
        serde_json::to_writer(&mut out, scope.name()).unwrap();
    }
    out.extend_from_slice(b"}");
    Ok(Some(FileResult { file: file_ref, json: out.into_boxed_slice(), matches: sink.matches, truncated }))
}

impl Running {
    /// The next file to search, and its size.
    fn next_file(&mut self, snapshot: &Snapshot) -> Option<(FileRef, usize)> {
        match &mut self.plan {
            Plan::All { package_ix, file_ix, filter } => loop {
                let package = snapshot.packages.get(*package_ix)?;
                *file_ix = skip_excluded(&package.files, *filter, *file_ix);
                if let Some(file) = package.files.get(*file_ix) {
                    let file_ref = FileRef { package: *package_ix as u32, file: *file_ix as u32 };
                    *file_ix = skip_excluded(&package.files, *filter, *file_ix + 1);
                    return Some((file_ref, file.end - file.start));
                }
                *package_ix += 1;
                *file_ix = 0;
            },
            Plan::Listed { files, ix } => {
                let file_ref = *files.get(*ix)?;
                *ix += 1;
                let file = &snapshot.packages[file_ref.package as usize].files[file_ref.file as usize];
                Some((file_ref, file.end - file.start))
            }
        }
    }

    /// Skip the rest of the files of the given package, the current one.
    fn skip_package(&mut self, snapshot: &Snapshot, package: u32) {
        match &mut self.plan {
            Plan::All { package_ix, file_ix, .. } => {
                if *package_ix == package as usize {
                    *file_ix = snapshot.packages[*package_ix].files.len();
                }
            }
            Plan::Listed { files, ix } => {
                while files.get(*ix).is_some_and(|f| f.package == package) {
                    *ix += 1;
                }
            }
        }
    }

    /// Whether the files of the given package have all been searched.
    fn is_past_package(&self, snapshot: &Snapshot, package: u32) -> bool {
        match &self.plan {
            // Excluded files at the end of the package were skipped already.
            Plan::All { package_ix, file_ix, .. } => {
                *package_ix != package as usize || *file_ix >= snapshot.packages[*package_ix].files.len()
            }
            Plan::Listed { files, ix } => files.get(*ix).is_none_or(|f| f.package != package),
        }
    }

    /// Search files until one matches, the package of the results so far is
    /// done, the budget is exhausted, or there are no more files to search.
    /// See Note [Search budget] and Note [Package summaries]
    fn scan(&mut self, snapshot: &Snapshot) -> Result<Scan, String> {
        let mut scanned = 0;
        while scanned < SEARCH_BUDGET {
            if let Some(progress) = self.package
                && self.is_past_package(snapshot, progress.package)
            {
                return Ok(Scan::PackageDone);
            }
            let Some((file_ref, size)) = self.next_file(snapshot) else { break };
            scanned += size;
            let limit = self.limit_left();
            if let Some(result) = search_file(&mut self.searcher, &self.matcher, snapshot, file_ref, limit)? {
                return Ok(Scan::File(result));
            }
        }
        Ok(Scan::Stopped)
    }

    fn is_exhausted(&self, snapshot: &Snapshot) -> bool {
        match &self.plan {
            Plan::All { package_ix, .. } => *package_ix >= snapshot.packages.len(),
            Plan::Listed { files, ix } => *ix >= files.len(),
        }
    }

    /// The matches left under the nearest limit, for the next file.
    fn limit_left(&self) -> (u64, Limit) {
        if self.truncated == Some(Limit::Search) {
            return (0, Limit::Search); // the first matching line exceeds it
        }
        // A file of a new package only comes after the summary of the last.
        let package_left = self.package_match_limit - self.package.map_or(0, |p| p.matches);
        let search_left = self.search_match_limit - self.matches;
        // On a tie, the wider limit is the one that counts, since it's
        // exceeded as well.
        if search_left <= package_left && search_left <= self.file_match_limit {
            (search_left, Limit::Search)
        } else if package_left <= self.file_match_limit {
            (package_left, Limit::Package)
        } else {
            (self.file_match_limit, Limit::File)
        }
    }

    /// The summary of the package of the results returned so far.
    fn finish_package(&mut self, snapshot: &Snapshot) -> Next {
        let progress = self.package.take().unwrap();
        self.summary.clear();
        self.summary.extend_from_slice(b"{\"type\":\"package\",\"package\":");
        serde_json::to_writer(&mut self.summary, &*snapshot.packages[progress.package as usize].id).unwrap();
        self.summary.extend_from_slice(b",\"matches\":");
        serde_json::to_writer(&mut self.summary, &progress.matches).unwrap();
        if let Some(limit) = progress.truncated {
            self.summary.extend_from_slice(b",\"truncated\":");
            serde_json::to_writer(&mut self.summary, limit.name()).unwrap();
        }
        self.summary.extend_from_slice(b"}");
        Next::Package { json: self.summary.as_ptr(), len: self.summary.len() }
    }

    fn record(&mut self, result: &FileResult) {
        if let Some((files, output_size)) = &mut self.recording {
            *output_size += result.json.len();
            if *output_size > CACHE_OUTPUT_MAX {
                self.recording = None;
            } else {
                files.push(result.file);
            }
        }
    }
}

enum Scan {
    File(FileResult),
    PackageDone,
    Stopped, // the budget is exhausted, or there are no more files to search
}

enum Next {
    File { json: *const u8, len: usize, matches: u64 },
    Package { json: *const u8, len: usize },
    Pending,
    Done,
}

fn search_next(search: &mut Search) -> Result<Next, String> {
    let running = match &mut search.state {
        State::Running(running) => running,
        State::Failed(e) => return Err(std::mem::take(e)),
        State::Done => return Ok(Next::Done),
    };
    let result = match running.scan(&search.snapshot)? {
        Scan::File(result) => result,
        Scan::PackageDone => return Ok(running.finish_package(&search.snapshot)),
        Scan::Stopped => {
            if !running.is_exhausted(&search.snapshot) {
                return Ok(Next::Pending);
            }
            if let Some((files, _)) = running.recording.take() {
                lock(&search.corpus.cache).insert(search.snapshot.generation, search.key.clone(), files.into());
            }
            search.truncated = running.truncated;
            search.state = State::Done;
            return Ok(Next::Done);
        }
    };
    // scan stops at the end of a package with results, so this result is
    // from the same package or starts a new one.
    let previous = running.package;
    running.package = Some(PackageProgress {
        package: result.file.package,
        matches: previous.map_or(0, |p| p.matches) + result.matches,
        truncated: previous.and_then(|p| p.truncated).max(result.truncated),
    });
    running.matches += result.matches;
    running.truncated = running.truncated.max(result.truncated);
    // A file cut short at its own limit doesn't stop the package.
    if result.truncated >= Some(Limit::Package) {
        running.skip_package(&search.snapshot, result.file.package);
    }
    running.record(&result);
    let result = running.current.insert(result);
    Ok(Next::File { json: result.json.as_ptr(), len: result.json.len(), matches: result.matches })
}

/* Note [Package summaries]
~~~~~~~~~~~~~~~~~~~~~~~~~~~
A search goes through the corpus one package at a time (see next_file), and a
replayed cache entry lists files in the order they were found, so the results
of a package come in a row. After the last of them, the search returns a
summary of the package with its total number of matches, so the client knows
it's complete without waiting for the whole search to finish.

Whether a result is the last one of its package is only known once the rest of
the package has been searched. So once a package has results, scan checks
before each file whether it has gone past that package, and if so, stops for
the summary to be returned. A search that ends with an error or is abandoned
doesn't summarise its last package.
*/

/* Note [Match limits]
~~~~~~~~~~~~~~~~~~~~~~~
A file stops being searched once it has more than `file_match_limit` matches, a
package once it has more than `package_match_limit`, and the whole search once
it has more than `search_match_limit`, since a pattern that matches that often
(e.g. `the` or `import`) would otherwise produce a flood of results that nobody
reads. The file and package limits are up to the client, while the search limit
is set by the server and takes precedence (see Search.hs).

Each file is searched with the matches left under the nearest limit (see
limit_left), and cut short after the line that exceeds it, so its matches are
a little over the limit, depending on that line. If that was the limit of the
file, the search goes on with the next file. Otherwise the rest of the package
is skipped (see skip_package).

A file, a package, or the whole search is *truncated* if it has more matches
than it shows, because of a limit, and its result, summary, or the summary of
the search says which one with `"truncated":"file"`, `"package"` or `"search"`:
the widest limit that cut short any file in it. So a package that says "file"
was searched to the end, while one that says "package" or "search" was not.

Past the limit of the search, the search goes on, but only up to the first
matching line of each package, which is truncated by the limit of the search.
That way the client still learns of every matching package, so the number of
them is accurate, and each one has at least a match to show. This costs a line
of output per package on top of the limit, a few thousand at most, and less
searching than the rest of a full search would. The first package truncated by
the limit of the search is the one in which it was reached.

hs_search_truncated tells how the search is truncated, for Search.hs to say so
in the summary of the search.

Files are searched in the same order on a replay of a cache entry, which lists
the files found up to the limits, so a replay truncates at the same points.
*/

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
    Box::into_raw(Box::new(Corpus {
        current: Mutex::new(Arc::new(Snapshot::default())),
        cache: Mutex::new(Cache::new()),
    }))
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

/// `ids` is a newline-separated list of package ids.
/// Returns an estimate of the memory needed for the corpus, in bytes.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hs_corpus_memory_needed(
    packages_dir: *const c_char,
    packages_dir_len: usize,
    ids: *const c_char,
    ids_len: usize,
) -> u64 {
    let packages_dir = unsafe { str_arg(packages_dir, packages_dir_len) };
    let ids = unsafe { str_arg(ids, ids_len) };
    let ids: Vec<&str> = ids.lines().filter(|s| !s.is_empty()).collect();
    // On a panic, don't stand in the way of starting the server.
    no_panic("estimating memory", 0, || memory_needed(Path::new(&*packages_dir), &ids))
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

/// `filter` is 0 to search all files, 1 for Haskell modules only, 2 for
/// .cabal files only. See
/// Note [File filter]
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hs_search_new(
    corpus: *const Corpus,
    pattern: *const c_char,
    pattern_len: usize,
    filter: c_int,
    file_match_limit: u64,
    package_match_limit: u64,
    search_match_limit: u64,
) -> *mut Search {
    // The corpus is never freed.
    let corpus: &'static Corpus = unsafe { &*corpus };
    let pattern = unsafe { str_arg(pattern, pattern_len) };
    let filter = FileFilter::from_c(filter);
    Box::into_raw(Box::new(new_search(corpus, &pattern, filter, file_match_limit, package_match_limit, search_match_limit)))
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn hs_search_free(search: *mut Search) {
    drop(unsafe { Box::from_raw(search) });
}

/// How the search is truncated, once it returned SEARCH_DONE: 0 if it isn't,
/// or the widest limit that cut short a file, 1 for the limit of a file, 2 of a
/// package, 3 of the search. See Note [Match limits]
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hs_search_truncated(search: *const Search) -> c_int {
    unsafe { (*search).truncated.map_or(0, |limit| limit as c_int) }
}

/// Advance the search. Returns one of:
///   SEARCH_FILE: a matching file was found; `out`/`out_len` point to its
///     JSON encoding, `matches` is set.
///   SEARCH_PACKAGE: all results of a package have been returned; `out`/`out_len`
///     point to the JSON encoding of its summary. See Note [Package summaries]
///   SEARCH_PENDING: the budget was exhausted; call again.
///   SEARCH_DONE: no more results.
///   SEARCH_ERROR: `out`/`out_len` point to the error message.
/// The output buffer is owned by the search and is valid until the next call.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hs_search_next(
    search: *mut Search,
    out: *mut *const u8,
    out_len: *mut usize,
    matches: *mut u64,
) -> c_int {
    let search = unsafe { &mut *search };
    // See Note [Panics]
    match no_panic("searching", Err("internal error".to_owned()), || search_next(search)) {
        Ok(Next::File { json, len, matches: n }) => unsafe {
            *out = json;
            *out_len = len;
            *matches = n;
            SEARCH_FILE
        },
        Ok(Next::Package { json, len }) => unsafe {
            *out = json;
            *out_len = len;
            SEARCH_PACKAGE
        },
        Ok(Next::Pending) => SEARCH_PENDING,
        Ok(Next::Done) => SEARCH_DONE,
        Err(e) => unsafe {
            search.state = State::Done;
            search.error = e.into_bytes();
            *out = search.error.as_ptr();
            *out_len = search.error.len();
            SEARCH_ERROR
        },
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn render(pattern: &str, line: &str) -> String {
        let matcher = build_matcher(pattern).unwrap();
        let mut sink = FileSink { matcher: &matcher, lines: Vec::new(), matched_lines: 0, matches: 0, limit: u64::MAX };
        sink.push_line(Some(1), line.as_bytes(), true).unwrap();
        String::from_utf8(sink.lines).unwrap()
    }

    #[test]
    fn parsed_without_the_wrapper() {
        // Not `(?:a)(b)`, see check_syntax.
        let e = build_matcher("a)(b").err().unwrap();
        assert!(e.contains("a)(b") && !e.contains("(?:"), "{e}");
        let nested = |n| "(".repeat(n) + &")".repeat(n);
        assert!(build_matcher(&nested(249)).is_ok());
        let e = build_matcher(&nested(250)).err().unwrap();
        assert!(!e.contains("(?:"), "{e}");
    }

    #[test]
    fn stops_past_the_limit() {
        let matcher = build_matcher("a").unwrap();
        let mut sink = FileSink { matcher: &matcher, lines: Vec::new(), matched_lines: 0, matches: 0, limit: 2 };
        build_searcher().search_slice(&matcher, b"a\naa\na\na\n", &mut sink).unwrap();
        // The second line takes it past the limit; the rest is not searched.
        assert_eq!((sink.matched_lines, sink.matches), (2, 3));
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
        fs::create_dir_all(dir.join("q-1")).unwrap();
        fs::write(dir.join("q-1/B.hs"), "—\n").unwrap();
        fs::write(dir.join("q-1/C.hs"), "—\n").unwrap();
        let dir_str = dir.to_str().unwrap();
        let ids = "p-1\nmissing-1\nq-1\n";
        let pattern = "—|x?";
        unsafe {
            let corpus = hs_corpus_new();
            let failures = hs_corpus_update(corpus, dir_str.as_ptr().cast(), dir_str.len(), ids.as_ptr().cast(), ids.len());
            assert_eq!(failures, 1); // missing-1
            let cached = || lock(&(*corpus).cache).entries.len();
            // The first search populates the cache, the second one replays it.
            for expected_cached in [0, 1] {
                assert_eq!(cached(), expected_cached);
                let search = hs_search_new(corpus, pattern.as_ptr().cast(), pattern.len(), 0, u64::MAX, u64::MAX, u64::MAX);
                let (mut out, mut out_len, mut matches) = (std::ptr::null(), 0, 0);
                macro_rules! next {
                    () => { hs_search_next(search, &mut out, &mut out_len, &mut matches) };
                }
                macro_rules! json {
                    () => { std::str::from_utf8(std::slice::from_raw_parts(out, out_len)).unwrap() };
                }
                assert_eq!(next!(), SEARCH_FILE);
                assert_eq!(matches, 3); // same as rg, which counts empty matches
                assert_eq!(
                    json!(),
                    r#"{"type":"file","package":"p-1","path":"src/A.hs","lines":[{"number":1,"parts":[{"context":"a"},{"match":"—"},{"context":"b\n"}]}]}"#
                );
                // Searched the rest of p-1.
                assert_eq!(next!(), SEARCH_PACKAGE);
                assert_eq!(json!(), r#"{"type":"package","package":"p-1","matches":3}"#);
                assert_eq!(next!(), SEARCH_FILE);
                assert!(json!().contains(r#""path":"B.hs""#));
                assert_eq!(next!(), SEARCH_FILE);
                assert!(json!().contains(r#""path":"C.hs""#));
                // Ran out of files.
                assert_eq!(next!(), SEARCH_PACKAGE);
                assert_eq!(json!(), r#"{"type":"package","package":"q-1","matches":2}"#);
                assert_eq!(next!(), SEARCH_DONE);
                hs_search_free(search);
            }
            assert_eq!(cached(), 1);
            // Errors are reported once, and not cached.
            let bad = "(";
            let search = hs_search_new(corpus, bad.as_ptr().cast(), bad.len(), 0, u64::MAX, u64::MAX, u64::MAX);
            let (mut out, mut out_len, mut matches) = (std::ptr::null(), 0, 0);
            assert_eq!(hs_search_next(search, &mut out, &mut out_len, &mut matches), SEARCH_ERROR);
            assert_eq!(hs_search_next(search, &mut out, &mut out_len, &mut matches), SEARCH_DONE);
            hs_search_free(search);
            assert_eq!(cached(), 1);
            // An update clears the cache.
            hs_corpus_update(corpus, dir_str.as_ptr().cast(), dir_str.len(), ids.as_ptr().cast(), ids.len());
            assert_eq!(cached(), 0);
        }
        fs::remove_dir_all(dir).unwrap();
    }

    #[test]
    fn file_filter() {
        let dir = std::env::temp_dir().join(format!("hackage-search-core-filter-{}", std::process::id()));
        fs::create_dir_all(dir.join("p-1/src")).unwrap();
        fs::write(dir.join("p-1/Setup.lhs"), "x\n").unwrap();
        fs::write(dir.join("p-1/p.cabal"), "x\n").unwrap();
        fs::write(dir.join("p-1/src/A.hs"), "x\n").unwrap();
        fs::write(dir.join("p-1/src/A.hs-boot"), "x\n").unwrap();
        fs::write(dir.join("p-1/src/B.hsc"), "x\n").unwrap();
        fs::write(dir.join("p-1/src/README"), "x\n").unwrap(); // after the last module
        fs::create_dir_all(dir.join("q-1")).unwrap();
        fs::write(dir.join("q-1/q.cabal"), "x\n").unwrap();
        fs::create_dir_all(dir.join("r-1")).unwrap();
        fs::write(dir.join("r-1/R.hs"), "x\n").unwrap();
        let dir_str = dir.to_str().unwrap();
        let ids = "p-1\nq-1\nr-1\n";
        let pattern = "x";
        // The paths of the files and the packages of the summaries, in order.
        let run = |corpus: *mut Corpus, filter: c_int| -> Vec<String> {
            unsafe {
                let search = hs_search_new(corpus, pattern.as_ptr().cast(), pattern.len(), filter, u64::MAX, u64::MAX, u64::MAX);
                let (mut out, mut out_len, mut matches) = (std::ptr::null(), 0, 0);
                let mut seen = Vec::new();
                loop {
                    let r = hs_search_next(search, &mut out, &mut out_len, &mut matches);
                    let json: serde_json::Value =
                        serde_json::from_slice(std::slice::from_raw_parts(out, out_len)).unwrap_or_default();
                    match r {
                        SEARCH_FILE => seen.push(format!("{}/{}", json["package"].as_str().unwrap(), json["path"].as_str().unwrap())),
                        SEARCH_PACKAGE => seen.push(format!("[{}]", json["package"].as_str().unwrap())),
                        SEARCH_PENDING => {}
                        SEARCH_DONE => break,
                        _ => panic!("search failed"),
                    }
                }
                hs_search_free(search);
                seen
            }
        };
        unsafe {
            let corpus = hs_corpus_new();
            hs_corpus_update(corpus, dir_str.as_ptr().cast(), dir_str.len(), ids.as_ptr().cast(), ids.len());
            let haskell = ["p-1/Setup.lhs", "p-1/src/A.hs", "p-1/src/A.hs-boot", "[p-1]", "r-1/R.hs", "[r-1]"];
            // Searched, then replayed from the cache, which the filters don't share.
            for _ in 0..2 {
                assert_eq!(run(corpus, 1), haskell);
                assert_eq!(run(corpus, 2), ["p-1/p.cabal", "[p-1]", "q-1/q.cabal", "[q-1]"]);
                assert_eq!(run(corpus, 0).len(), 11); // 8 files, 3 summaries
            }
            // An unknown filter fails the search.
            let search = hs_search_new(corpus, pattern.as_ptr().cast(), pattern.len(), 3, u64::MAX, u64::MAX, u64::MAX);
            let (mut out, mut out_len, mut matches) = (std::ptr::null(), 0, 0);
            assert_eq!(hs_search_next(search, &mut out, &mut out_len, &mut matches), SEARCH_ERROR);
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
