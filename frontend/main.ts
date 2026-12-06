"use strict";

const utf8_decoder = new TextDecoder("utf-8");

// A file, a package, or the whole search is truncated if it has more matches
// than it shows, because of a match limit, the widest that cut short any file
// in it. See Note [Match limits] in backend/core/src/lib.rs
type Limit = "file" | "package" | "search"

type SearchOut =
  | {
      type: "file"
      package: string
      path: string
      lines: SearchOutLine[]
      truncated?: Limit
    }
  | {
      type: "package"
      package: string
      matches: number
      truncated?: Limit
    }
  | {
      type: "summary"
      matches: number
      truncated?: Limit
    }
  | {
      type: "error"
      message: string
    }

type SearchOutLine =
  {
    number: number
    parts: SearchOutLinePart[]
  }

type SearchOutLinePart =
  {
    context?: string
    match?: string
  }

type PkgResult =
  {
    element: HTMLDetailsElement
    status: Element
    pending: number // file results that are parsed but not yet rendered
    jobs: JobList // render jobs of its files not yet taken as priority jobs
    summary: string | null // set once the backend has sent all of its file results
    truncated: Limit | null
    visible: boolean // expanded and in view, so its jobs are priority jobs
  }

interface PkgResultMap { [index: string]: PkgResult }

type Results =
  {
    element: Element
    items: Element
    footer: Element
    status: Element
    backend_done: boolean // the response has been read to the end
    failed: boolean // the backend reported an error
  }

// The machine-readable result offered by the download button: the same data
// as the response, grouped by package. See instantiate_download_template.
type SearchDownload =
  {
    query: string
    matches: number
    truncated: Limit | null
    packages: SearchDownloadPkg[]
  }

type SearchDownloadPkg =
  {
    name: string
    matches: number
    truncated: Limit | null
    files: SearchDownloadFile[]
  }

type SearchDownloadFile =
  {
    path: string
    lines: SearchOutLine[]
    truncated: Limit | null
  }

type PkgCount =
  {
    n: number
    matches: number // in the packages summarised so far
    truncated: boolean // whether any of them is truncated
    search_limit: boolean // whether any of them is truncated by the limit of the search
  }

type RenderJob =
  {
    run: (() => void) | null // null once done, so running it again is a no-op
  }

type JobList =
  {
    jobs: (RenderJob | null)[]
    head: number
  }

type RenderQueue =
  {
    priority: PkgResult[] // packages that came into view expanded, latest last
    normal: JobList // all jobs, in the order the results arrived
    closed: boolean
    wake: (() => void) | null
    visibility: IntersectionObserver // of the package statuses, see watch_pkg
    watched: Map<Element, PkgResult> // by status
  }

window.onload = function () {
  const search_field = <HTMLInputElement>document.getElementById("search-field");
  search_field.onkeydown =
    event => {
      if(event.key === "Enter") {
        set_search_q(search_field.value);
        run_search(search_field.value);
      }
    };
  const search_q = get_search_q();
  if (search_q != null) {
    search_field.value = search_q;
    run_search(search_q);
  }
  // The package and file names in the results stick below the search bar,
  // whose height changes, e.g. when the controls wrap on a narrow screen.
  const search = document.querySelector(".search")!;
  new ResizeObserver(entries => {
    const height = entries[0].borderBoxSize[0].blockSize;
    document.documentElement.style.setProperty("--search-height", `${height}px`);
  }).observe(search);
  const button_expand_all = document.getElementById("button-expand-all")!;
  const button_collapse_all = document.getElementById("button-collapse-all")!;
  button_expand_all.addEventListener("click", event => { set_details_open(true) });
  button_collapse_all.addEventListener("click", event => { set_details_open(false) });
}

function set_details_open (open_value: boolean) {
  const results = document.getElementById("results");
  if (results != null) {
    results.querySelectorAll("details").forEach(details => {
      details.open = open_value;
    })
  }
}

function run_search(q: string) {
  set_title(q);
  const result_map: PkgResultMap = {}
  const old_results = document.getElementById("results")!;
  const results = instantiate_results_template();
  old_results.parentNode!.replaceChild(results.element, old_results);
  const resource = rg_endpoint(q);
  fetch_and_process(q, resource, result_map, results).catch(
    error => {
      const err = instantiate_error_template(error.toString());
      results.items.append(err);
      results.status.textContent = "Search failed";
    });
}

function endpoint_path(endpoint: string): string {
  const current_path = window.location.pathname;
  const slash = current_path.substr(-1) == '/' ? '' : '/';
  return current_path + slash + endpoint + '/';
}

// ?limits=N,M on the page is passed on to the backend, which stops searching a
// file once it has more than N matches, and a package once it has more than M.
// See Note [Search limits] in backend/Search.hs
function rg_endpoint(q: string): string {
  const limits = new URL(window.location.href).searchParams.get("limits");
  const query = limits === null ? "" : "?limits=" + encodeURIComponent(limits);
  return endpoint_path('rg') + encodeURIComponent(q) + query;
}

function viewfile_endpoint(filepath: string, line_number_str: string): string {
  const upath = filepath.split('/').map(s => encodeURIComponent(s)).join('/');
  return endpoint_path('viewfile') + upath + '#line-' + line_number_str;
}

function get_search_q(): (string | null) {
  return new URL(window.location.href).searchParams.get("q");
}

function set_search_q(q: string) {
  const new_url = new URL(window.location.href);
  new_url.searchParams.set("q", q);
  history.replaceState(null, "", new_url.toString());
}

function set_title(q: string) {
  document.title = "Hackage Search: " + q;
}

async function fetch_and_process(q: string, resource: string, result_map: PkgResultMap, results: Results) {
  const controller = new AbortController();
  const response = await fetch(resource, { signal: controller.signal });
  check_response_status(response);
  const pkg_count = { n: 0, matches: 0, truncated: false, search_limit: false }
  const is_live = () => document.body.contains(results.element);
  const watched = new Map<Element, PkgResult>();
  const render_queue: RenderQueue =
    {
      priority: [],
      normal: { jobs: [], head: 0 },
      closed: false,
      wake: null,
      visibility: new IntersectionObserver(entries => {
        for (const entry of entries) {
          const pkg = watched.get(entry.target)!;
          pkg.visible = entry.isIntersecting;
          if (pkg.visible && pkg.pending > 0) prioritise_render_jobs(render_queue, pkg);
        }
      }),
      watched: watched
    };
  const renderer = run_render_queue(render_queue, is_live);
  // The response as received, kept for the download button. Raw UTF-8 takes
  // less memory than the decoded lines or the parsed results.
  const chunks: Uint8Array<ArrayBuffer>[] = [];
  let complete = false;
  try {
    for await (const line of read_lines(response.body!, chunks)) {
      if (!is_live()) {
        console.log("Canceling query:", resource);
        controller.abort();
        break;
      }
      const j = <SearchOut>JSON.parse(line);
      process_search_out(j, pkg_count, result_map, results, render_queue);
    }
    complete = is_live() && !results.failed;
  }
  finally {
    finish_backend(result_map, results);
    close_render_queue(render_queue);
  }
  if (complete) {
    results.footer.append(instantiate_download_template(q, chunks));
  }
  await renderer;
}

function check_response_status(response: Response): void {
  if (!response.ok) {
    throw response.status.toString() + ': ' + response.statusText;
  }
}

async function* read_lines(stream: ReadableStream<Uint8Array<ArrayBuffer>>, chunks: Uint8Array<ArrayBuffer>[]): AsyncIterable<string> {
  const reader = stream.getReader();
  // Holds the incomplete last line of the stream so far. Each chunk is
  // decoded once; `stream: true` keeps multi-byte characters that straddle
  // chunk boundaries intact.
  let tail = "";
  while (true) {
    const chunk = await reader.read();
    if (chunk.done) break;
    chunks.push(chunk.value);
    const text = tail + utf8_decoder.decode(chunk.value, { stream: true });
    let start = 0;
    while (true) {
      const pivot = text.indexOf("\n", start);
      if (pivot === -1) break;
      yield text.substring(start, pivot);
      start = pivot + 1;
    }
    tail = text.substring(start);
  }
  tail += utf8_decoder.decode();
  if (tail.length !== 0) yield tail;
}

function init_pkg(pkg_count: PkgCount, result_map: PkgResultMap, pkg_name: string, results: Results, render_queue: RenderQueue) {
  if (!result_map.hasOwnProperty(pkg_name)) {
    const pkg = instantiate_pkg_template(pkg_name);
    const pkg_result: PkgResult =
      {
        element: pkg,
        status: pkg.querySelector(".package-status")!,
        pending: 0,
        jobs: { jobs: [], head: 0 },
        summary: null,
        truncated: null,
        visible: false
      };
    result_map[pkg_name] = pkg_result;
    watch_pkg(render_queue, pkg_result);
    results.items.append(pkg);
    if (pkg_count.n === 0) {
      pkg.open = true;
      pkg.querySelector("summary")!.focus();
    };
    pkg_count.n++;
  }
}

function process_search_out(j: SearchOut, pkg_count: PkgCount, result_map: PkgResultMap, results: Results, render_queue: RenderQueue) {
  if (j.type === "file") {
    // Package labels are cheap, so show them right away; the file contents
    // are rendered later. See Note [Render queue]
    init_pkg(pkg_count, result_map, j.package, results, render_queue);
    const pkg = result_map[j.package];
    pkg.pending++;
    update_pkg_status(pkg, results);
    const job = { run: () => render_file(pkg, j.package, j.path, j.lines, results) };
    pkg.jobs.jobs.push(job);
    push_render_job(render_queue, job);
    if (pkg.visible) prioritise_render_jobs(render_queue, pkg);
  }
  if (j.type === "package") {
    const pkg = result_map[j.package];
    pkg.truncated = j.truncated ?? null;
    // The first package truncated by the limit of the search is the one in
    // which it was reached; the rest only have their first match.
    const past_search_limit = pkg_count.search_limit;
    pkg.summary =
      pkg.truncated === "file" ? "over " + pluralise(j.matches, "match", "matches") + " in " + j.package :
      pkg.truncated === "package" ? "Interrupted: too many matches in a single package" :
      pkg.truncated === "search" && !past_search_limit ? "Interrupted: search limit reached" :
      pkg.truncated === "search" ? "Only the first match shown: search limit reached" :
      pluralise(j.matches, "match", "matches") + " in " + j.package;
    update_pkg_status(pkg, results);
    pkg_count.matches += j.matches;
    pkg_count.truncated ||= pkg.truncated !== null;
    pkg_count.search_limit ||= pkg.truncated === "search";
    if (!results.failed) {
      results.status.textContent =
        "Search in progress... ("
          + summary_message(pkg_count.matches, pkg_count.n, pkg_count.truncated)
          + " so far)";
    }
  }
  if (j.type === "error") {
    const err = instantiate_error_template(j.message);
    results.items.append(err);
    results.status.textContent = "Search failed";
    results.failed = true;
  }
  if (j.type === "summary") {
    // Shown as soon as the backend is done, even if file contents are still
    // being rendered: all package labels are already there.
    const truncated = pkg_count.truncated || j.truncated !== undefined;
    results.status.textContent = summary_message(j.matches, pkg_count.n, truncated);
  }
}

function finish_backend(result_map: PkgResultMap, results: Results) {
  results.backend_done = true;
  for (const pkg_name in result_map) {
    update_pkg_status(result_map[pkg_name], results);
  }
}

function update_pkg_status(pkg: PkgResult, results: Results) {
  const done = pkg.pending === 0 && pkg.summary !== null;
  pkg.status.textContent =
    pkg.pending > 0 ? "Processing..." :     // more of it in the render queue
    pkg.summary !== null ? pkg.summary :
    !results.backend_done ? "Loading..." :  // the backend may send more of it
    "Interrupted";  // the search ended before the backend summarised this package
  // Only those that weren't searched to the end, not those with files cut short.
  const interrupted = pkg.truncated === "package" || pkg.truncated === "search";
  pkg.status.classList.toggle("interrupted", done && interrupted);
}

function render_file(pkg: PkgResult, pkg_name: string, path: string, lines: SearchOutLine[], results: Results) {
  const result = instantiate_result_template(path);
  const result_code = result.querySelector(".result-code")!;
  const filepath = pkg_name + '/' + path;
  let last_line_number = null;
  let omissions = 0;
  for (const result_line of lines) {
    if (append_line_of_code(filepath, result_line, result_code, last_line_number)) {
      omissions++;
    }
    last_line_number = result_line.number;
  }
  // For the estimated height of the file while it is out of view, see `.result`.
  const style = (result as HTMLElement).style;
  style.setProperty("--lines", lines.length.toString());
  style.setProperty("--omissions", omissions.toString());
  pkg.status.before(result);
  pkg.pending--;
  update_pkg_status(pkg, results);
}

function push_render_job(queue: RenderQueue, job: RenderJob) {
  queue.normal.jobs.push(job);
  wake_render_queue(queue);
}

// Makes the jobs of the package priority jobs while it is expanded and in
// view, whether the user expanded it, scrolled to it, or used Expand All.
// Its status is only shown while it is expanded, and sticks to the bottom
// of the screen while any of it is in view, so it is what is watched.
function watch_pkg(queue: RenderQueue, pkg: PkgResult) {
  queue.watched.set(pkg.status, pkg);
  queue.visibility.observe(pkg.status);
}

// Enough for the packages that fit on the screen at once.
const MAX_PRIORITY_PKGS = 16;

// Makes the jobs of the package priority jobs, ahead of those of packages
// that came into view before it. Their order within the package is kept.
// They stay in the normal list too, where they are no-ops by the time it gets
// to them, so the package that came into view the longest ago can be dropped
// to keep the list short.
function prioritise_render_jobs(queue: RenderQueue, pkg: PkgResult) {
  const i = queue.priority.indexOf(pkg);
  if (i !== -1) queue.priority.splice(i, 1);
  queue.priority.push(pkg);
  if (queue.priority.length > MAX_PRIORITY_PKGS) queue.priority.shift();
}

// The next job of the package that came into view last and has any left.
function take_priority_job(queue: RenderQueue): RenderJob | null {
  while (queue.priority.length > 0) {
    const job = take_render_job(queue.priority[queue.priority.length - 1].jobs);
    if (job !== null) return job;
    queue.priority.pop();
  }
  return null;
}

// The next job of the list that is not done yet, if any.
function take_render_job(list: JobList): RenderJob | null {
  while (list.head < list.jobs.length) {
    const job = list.jobs[list.head]!;
    list.jobs[list.head] = null;
    list.head++;
    if (job.run !== null) return job;
  }
  list.jobs = [];
  list.head = 0;
  return null;
}

function close_render_queue(queue: RenderQueue) {
  queue.closed = true;
  wake_render_queue(queue);
}

function wake_render_queue(queue: RenderQueue) {
  const wake = queue.wake;
  queue.wake = null;
  if (wake !== null) wake();
}

async function run_render_queue(queue: RenderQueue, is_live: () => boolean) {
  try {
    await run_render_jobs(queue, is_live);
  }
  finally {
    queue.visibility.disconnect();
  }
}

async function run_render_jobs(queue: RenderQueue, is_live: () => boolean) {
  while (is_live()) {
    const job = take_priority_job(queue) ?? take_render_job(queue.normal);
    if (job === null) {
      if (queue.closed) return;
      await new Promise<void>(r => queue.wake = r);
      continue;
    }
    const run = job.run!;
    job.run = null; // let the parsed result be collected
    run();
    await new Promise(r => setTimeout(r, 10));
  }
}

type ProcessedLine = { element: Element, is_match: boolean }

function process_line_parts(viewfile_href: string, line_parts: SearchOutLinePart[]): ProcessedLine {
  const fmt_line = document.createElement("code");
  let is_match = false;
  for (const line_part of line_parts) {
    const context = line_part.context ?? null;
    if (context != null) {
      fmt_line.append(context);
    }
    const match = line_part.match ?? null;
    if (match != null) {
      is_match = true;
      let fmt_a = document.createElement("a");
      fmt_a.href = viewfile_href;
      fmt_a.classList.add("match");
      fmt_a.textContent = match;
      fmt_line.append(fmt_a);
    }
  }
  return { element: fmt_line, is_match: is_match };
}

function summary_message(matches: number, pkg_count: number, truncated: boolean): string {
  // e.g. "15 matches across 10 packages", "2 matches in 1 package",
  // "over 150 matches across 3 packages" if the backend stopped searching some
  return (
    (truncated ? "over " : "")
      + pluralise(matches, "match", "matches")
      + (pkg_count === 1 ? " in " : " across ")
      + pluralise(pkg_count, "package", "packages")
    );
}

function pluralise(n: number, singular: string, plural: string): string {
  return n.toString() + ' ' + (n === 1 ? singular : plural);
}

/* Note [Render queue]
---------------------

In JavaScript, data processing and UI rendering happens in the same thread
(without WebWorkers). So if the server responds with lots of data, we must
take breaks from processing to let the browser handle UI events and render the
page.

Building the DOM for file contents is the expensive part, so it goes through a
render queue: run_render_queue takes a 10ms break after every job, which seems
to yield best UX. Reading and parsing the response is not throttled, and
package labels are added as soon as their first result is parsed, so the list
of packages fills in at the speed of the backend while the contents catch up.
When a package that is expanded comes into view, by expanding it or scrolling
to it, its jobs become priority jobs, which run before the rest, the package
that came into view last first, and so do its new ones while it stays in view.
A job is a no-op once done, so the copy left in the normal list costs nothing;
jobs that are no-ops are skipped without a break.

*/

type Result =
  {
    element: Element
    last_line_number: number | null;
  }

// Returns whether an omission bar was added before the line.
function append_line_of_code(filepath: string, result_line: SearchOutLine, result_code: Element, last_line_number: number | null): boolean {
  const line_of_code = instantiate_line_of_code_template(filepath, result_line);
  const continuous = last_line_number === null || last_line_number === result_line.number - 1;
  if (!continuous) {
    const omission = clone_template("omission-template");
    result_code.append(omission);
  }
  result_code.append(line_of_code);
  return !continuous;
}

function instantiate_error_template(message: string): Element {
  const err = clone_template("error-template");
  err.textContent = message;
  return err;
}

function instantiate_results_template(): Results {
  const results_element = clone_template("results-template");
  const results =
    {
      element: results_element,
      items: results_element.querySelector(".results-items")!,
      footer: results_element.querySelector(".results-footer")!,
      status: results_element.querySelector(".results-status")!,
      backend_done: false,
      failed: false
    };
  results.element.id = "results";
  // The status of each package sticks just above the footer, whose height
  // changes, e.g. when the download button is added.
  new ResizeObserver(entries => {
    const height = entries[0].borderBoxSize[0].blockSize;
    (results_element as HTMLElement).style.setProperty("--results-footer-height", `${height}px`);
  }).observe(results.footer);
  return results;
}

function instantiate_download_template(q: string, chunks: Uint8Array<ArrayBuffer>[]): Element {
  const download = clone_template("download-template");
  // The size of the response, which the download is a little smaller than:
  // the same data, without the fields repeated on every line.
  const size = chunks.reduce((sum, chunk) => sum + chunk.byteLength, 0);
  download.querySelector(".results-download-size")!.textContent = "(" + format_size(size) + ")";
  download.querySelector("button")!.addEventListener("click", async () => {
    // Parsed again on demand rather than kept around after rendering.
    const response = await new Blob(chunks).text();
    const json = JSON.stringify(group_search_out(q, response));
    const url = URL.createObjectURL(new Blob([json], { type: "application/json" }));
    const a = document.createElement("a");
    a.href = url;
    a.download = "hackage-search.json";
    a.click();
    // Revoking in the same task can cancel the download in some browsers.
    setTimeout(() => URL.revokeObjectURL(url), 0);
  });
  return download;
}

// In decimal units, like the limits of the backend, e.g. "340 kB", "12.3 MB".
function format_size(bytes: number): string {
  return bytes < 1e6
    ? Math.max(1, Math.round(bytes / 1e3)) + " kB"
    : (bytes / 1e6).toFixed(1) + " MB";
}

// The backend sends the files of a package together, followed by the
// package summary, so a single pass groups them.
function group_search_out(q: string, response: string): SearchDownload {
  const download: SearchDownload = { query: q, matches: 0, truncated: null, packages: [] };
  let pkg: SearchDownloadPkg | null = null;
  for (const line of response.split("\n")) {
    if (line.length === 0) continue;
    const j = <SearchOut>JSON.parse(line);
    if (j.type === "file") {
      if (pkg === null || pkg.name !== j.package) {
        pkg = { name: j.package, matches: 0, truncated: null, files: [] };
        download.packages.push(pkg);
      }
      pkg.files.push({ path: j.path, lines: j.lines, truncated: j.truncated ?? null });
    }
    if (j.type === "package") {
      pkg!.matches = j.matches;
      pkg!.truncated = j.truncated ?? null;
    }
    if (j.type === "summary") {
      download.matches = j.matches;
      download.truncated = j.truncated ?? null;
    }
  }
  return download;
}

function instantiate_pkg_template(pkg_name: string): HTMLDetailsElement {
  const pkg = <HTMLDetailsElement>clone_template("package-template");
  pkg.querySelector("summary")!.textContent = pkg_name;
  // Only when the user toggles the package (a click, or Enter/Space on the
  // summary), not on Expand All. The toggle event comes after the click.
  pkg.querySelector("summary")!.addEventListener("click", () => {
    pkg.addEventListener("toggle", () => {
      if (pkg.open) {
        pkg.scrollIntoView({behavior: "smooth", block: "start"});
      }
      else {
        pkg.scrollIntoView({behavior: "auto", block: "center"});
      }
    }, { once: true });
  })
  return pkg;
}

function instantiate_result_template(header: string): Element {
  const result = clone_template("result-template");
  result.querySelector("h3")!.textContent = header;
  return result;
}

function instantiate_line_of_code_template(filepath: string, result_line: SearchOutLine): Element {
  const line_number_str = result_line.number.toString();
  const viewfile_href = viewfile_endpoint(filepath, line_number_str);
  const processed_line = process_line_parts(viewfile_href, result_line.parts);
  const line_of_code = clone_template("line-of-code-template");
  line_of_code.querySelector(".line")!.append(processed_line.element);
  const line_number_element = line_of_code.querySelector(".line-number")!;
  if (processed_line.is_match) {
    const fmt_line_number = document.createElement("a");
    fmt_line_number.href = viewfile_href;
    fmt_line_number.textContent = line_number_str;
    line_number_element.append(fmt_line_number);
  }
  else {
    line_number_element.textContent = line_number_str;
  }
  return line_of_code;
}

function clone_template(id: string): Element {
  const template = <HTMLTemplateElement>document.getElementById(id);
  const instance = <DocumentFragment>template.content.cloneNode(true);
  return instance.firstElementChild!;
}
