"use strict";

const utf8_decoder = new TextDecoder("utf-8");

type SearchOut =
  | {
      type: "file"
      package: string
      path: string
      lines: SearchOutLine[]
    }
  | {
      type: "package"
      package: string
      matches: number
    }
  | {
      type: "summary"
      matches: number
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
    summary: string | null // set once the backend has sent all of its file results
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
    packages: SearchDownloadPkg[]
  }

type SearchDownloadPkg =
  {
    name: string
    matches: number
    files: SearchDownloadFile[]
  }

type SearchDownloadFile =
  {
    path: string
    lines: SearchOutLine[]
  }

type PkgCount =
  {
    n: number
  }

type RenderJob =
  {
    pkg: PkgResult // the package whose contents the job renders
    run: () => void
  }

type RenderQueue =
  {
    jobs: (RenderJob | null)[]
    head: number
    closed: boolean
    wake: (() => void) | null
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

function rg_endpoint(q: string): string {
  return endpoint_path('rg') + encodeURIComponent(q);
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
  const pkg_count = { n: 0 }
  const is_live = () => document.body.contains(results.element);
  const render_queue: RenderQueue = { jobs: [], head: 0, closed: false, wake: null };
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
        summary: null
      };
    result_map[pkg_name] = pkg_result;
    // A click on the summary (or Enter/Space on it) means the user expanded
    // the package themselves, unlike Expand All, which sets `open` directly.
    pkg.querySelector("summary")!.addEventListener("click", () => {
      if (!pkg.open) prioritise_render_jobs(render_queue, pkg_result);
    });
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
    push_render_job(render_queue, { pkg: pkg, run: () => render_file(pkg, j.package, j.path, j.lines, results) });
  }
  if (j.type === "package") {
    const pkg = result_map[j.package];
    pkg.summary = pluralise(j.matches, "match", "matches") + " in " + j.package;
    update_pkg_status(pkg, results);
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
    results.status.textContent =
      "Search completed ("
        + summary_message(j.matches, pkg_count.n)
        + ")";
  }
}

function finish_backend(result_map: PkgResultMap, results: Results) {
  results.backend_done = true;
  for (const pkg_name in result_map) {
    update_pkg_status(result_map[pkg_name], results);
  }
}

function update_pkg_status(pkg: PkgResult, results: Results) {
  pkg.status.textContent =
    pkg.pending > 0 ? "Processing..." :     // more of it in the render queue
    pkg.summary !== null ? pkg.summary :
    !results.backend_done ? "Loading..." :  // the backend may send more of it
    "Interrupted";  // the search ended before the backend summarised this package
}

function render_file(pkg: PkgResult, pkg_name: string, path: string, lines: SearchOutLine[], results: Results) {
  const result = instantiate_result_template(path);
  const result_code = result.querySelector(".result-code")!;
  const filepath = pkg_name + '/' + path;
  let last_line_number = null;
  for (const result_line of lines) {
    append_line_of_code(filepath, result_line, result_code, last_line_number);
    last_line_number = result_line.number;
  }
  pkg.status.before(result);
  pkg.pending--;
  update_pkg_status(pkg, results);
}

function push_render_job(queue: RenderQueue, job: RenderJob) {
  queue.jobs.push(job);
  wake_render_queue(queue);
}

// Move the jobs of the package to the front of the queue, keeping the order
// of its files.
function prioritise_render_jobs(queue: RenderQueue, pkg: PkgResult) {
  if (pkg.pending === 0) return;
  const rest = <RenderJob[]>queue.jobs.slice(queue.head);
  queue.jobs = rest.filter(job => job.pkg === pkg).concat(rest.filter(job => job.pkg !== pkg));
  queue.head = 0;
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
  while (is_live()) {
    if (queue.head === queue.jobs.length) {
      if (queue.closed) return;
      await new Promise<void>(r => queue.wake = r);
      continue;
    }
    const job = queue.jobs[queue.head]!;
    queue.jobs[queue.head] = null; // let the parsed result be collected
    queue.head++;
    job.run();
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

function summary_message(matches: number, pkg_count: number): string {
  // e.g. "15 matches across 10 packages", "2 matches in 1 package"
  return (
    pluralise(matches, "match", "matches")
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
When the user expands a package, its contents move to the front of the queue.

*/

type Result =
  {
    element: Element
    last_line_number: number | null;
  }

function append_line_of_code(filepath: string, result_line: SearchOutLine, result_code: Element, last_line_number: number | null) {
  const line_of_code = instantiate_line_of_code_template(filepath, result_line);
  const continuous = last_line_number === null || last_line_number === result_line.number - 1;
  if (!continuous) {
    const omission = clone_template("omission-template");
    result_code.append(omission);
  }
  result_code.append(line_of_code);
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

// The backend sends the files of a package together, followed by the
// package summary, so a single pass groups them.
function group_search_out(q: string, response: string): SearchDownload {
  const download: SearchDownload = { query: q, matches: 0, packages: [] };
  let pkg: SearchDownloadPkg | null = null;
  for (const line of response.split("\n")) {
    if (line.length === 0) continue;
    const j = <SearchOut>JSON.parse(line);
    if (j.type === "file") {
      if (pkg === null || pkg.name !== j.package) {
        pkg = { name: j.package, matches: 0, files: [] };
        download.packages.push(pkg);
      }
      pkg.files.push({ path: j.path, lines: j.lines });
    }
    if (j.type === "package") {
      pkg!.matches = j.matches;
    }
    if (j.type === "summary") {
      download.matches = j.matches;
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
