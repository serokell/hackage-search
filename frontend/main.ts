"use strict";

const utf8_decoder = new TextDecoder("utf-8");

// That of the page without a search.
const page_title = document.title;

// A file, a package, or the whole search is truncated if it has more matches
// than it shows, because of a match limit, the widest that cut short any file
// in it. See Note [Match limits] in backend/core/src/lib.rs
type Limit = "file" | "package" | "search"

// The files a search goes through, as in ?files= on the page and the backend:
// only Haskell modules (.hs, .hs-boot, .lhs and .lhs-boot files), only
// .cabal files, or all text files. On the page, the default is left out.
// See Note [File filter] in backend/Search.hs
type FileFilter = "hs" | "cabal" | "all"
const file_filters: FileFilter[] = ["hs", "cabal", "all"];
const default_file_filter: FileFilter = "hs";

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
    files: FileFilter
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
  const search_field = document.getElementById("search-field")!;
  const parser = load_parser();
  render_cheatsheet(parser);
  const search_for = (q: string) => {
    set_search_q(q);
    run_search(q);
  };
  const button_clear = document.getElementById("button-clear")!;
  const editor = setup_pattern_editor(search_field, parser, () => search_for(editor.value()),
    value => { button_clear.hidden = value === ""; });
  setup_clear_button(button_clear, editor, search_for);
  setup_examples(q => {
    editor.focus();
    editor.set_value(q);
    search_for(q);
  });
  setup_file_filter(() => {
    set_example_hrefs();
    search_for(editor.value());
  });
  editor.focus();
  const search_q = get_search_q();
  if (search_q !== null) {
    editor.set_value(search_q);
    search_for(search_q);
  }
  // The package and file names in the results stick below the search bar,
  // whose height changes, e.g. with the boxes nested in the pattern, which
  // take more room the deeper they go.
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

// The X in the search bar, shown while there's a pattern (see the on_change of
// setup_pattern_editor), goes back to the page without a search, keeping the
// file filter. The pattern can be brought back with undo.
function setup_clear_button(button: HTMLElement, editor: PatternEditor, search_for: (q: string) => void) {
  button.addEventListener("click", () => {
    editor.focus();
    editor.clear();
    search_for("");
  });
}

function set_details_open (open_value: boolean) {
  const results = document.getElementById("results");
  if (results != null) {
    results.querySelectorAll("details").forEach(details => {
      details.open = open_value;
    })
  }
}

// The CSS classes of tokens and nodes, by kind. See `kind` in
// highlight/src/lib.rs
const TOKEN_CLASSES: Record<number, string> = {
  0: "re-literal", // LITERAL
  1: "re-escape", // ESCAPE
  2: "re-class-perl", // CLASS_PERL
  3: "re-class-unicode", // CLASS_UNICODE
  4: "re-class-bracket", // CLASS_BRACKET
  5: "re-class-range", // CLASS_RANGE
  6: "re-class-op", // CLASS_OP
  7: "re-group-punct", // GROUP
  8: "re-group-name", // GROUP_NAME
  9: "re-flags", // FLAGS
  10: "re-alternation", // ALTERNATION
  11: "re-quantifier", // REPETITION
  12: "re-anchor", // ANCHOR
  13: "re-dot", // DOT
  14: "re-comment", // COMMENT
  15: "re-escape-mark", // ESCAPE_MARK
};
const NODE_CLASSES: Record<number, string> = {
  0: "re-group", // NODE_GROUP
  1: "re-class", // NODE_CLASS
  2: "re-repetition", // NODE_REPETITION
};
// Those drawn as boxes, which nest.
const BOX_SELECTOR = ".re-group, .re-class";

// The exports of highlight/src/lib.rs, see its `wasm` module.
type ParserExports =
  {
    memory: WebAssembly.Memory
    input: (len: number) => number
    highlight: () => number
    output: () => number
  }

// Offsets are in UTF-16 code units, as strings are indexed.
type TextRange = { start: number, end: number }

// See `Token`, `Node` and `Highlighting` in highlight/src/lib.rs
type PatternToken = { start: number, end: number, kind: number }
type PatternNode = { start: number, end: number, kind: number, unclosed: boolean }
type PatternTree = { tokens: PatternToken[], nodes: PatternNode[] }
// Returns null if the parser fails, and the pattern is then shown as plain text.
type PatternParser = (pattern: string) => PatternTree | null

async function load_parser(): Promise<PatternParser> {
  // The responses of the server can be cached indefinitely (they have no
  // validators but a Last-Modified of 1970), so the module is loaded by the
  // revision of the page, to always match it.
  const rev = document.getElementById("rev")?.textContent ?? "";
  const response = await fetch(page_relative_path("regex-highlight.wasm") + "?rev=" + encodeURIComponent(rev));
  check_response_status(response);
  const { module, instance } = await WebAssembly.instantiate(await response.arrayBuffer());
  let wasm = <ParserExports><unknown>instance.exports;
  const encoder = new TextEncoder();
  const parse = (pattern: string): PatternTree => {
    const bytes = encoder.encode(pattern);
    // A call can grow the memory, which detaches the previous buffer, so
    // `memory.buffer` is only read after the calls that it depends on.
    const input = wasm.input(bytes.length);
    new Uint8Array(wasm.memory.buffer, input, bytes.length).set(bytes);
    const len = wasm.highlight();
    const output = wasm.output();
    // Read before the next call, which reuses the memory. The layout is
    // that of the `wasm` module.
    const out = new Uint32Array(wasm.memory.buffer, output, len);
    const tokens: PatternToken[] = [];
    const nodes: PatternNode[] = [];
    let i = 2;
    for (let k = 0; k < out[0]; k++, i += 3) {
      tokens.push({ start: out[i], end: out[i + 1], kind: out[i + 2] });
    }
    for (let k = 0; k < out[1]; k++, i += 4) {
      nodes.push({ start: out[i], end: out[i + 1], kind: out[i + 2], unclosed: out[i + 3] !== 0 });
    }
    return { tokens: tokens, nodes: nodes };
  };
  // A panic in the module traps, and leaves the instance unusable: the
  // pattern is shown as plain text, and the next one with a new instance.
  return pattern => {
    try {
      return parse(pattern);
    }
    catch (e) {
      console.warn("Pattern parser failed:", e);
      wasm = <ParserExports><unknown>new WebAssembly.Instance(module).exports;
      return null;
    }
  };
}

type PatternEditor =
  {
    value: () => string
    set_value: (value: string) => void
    clear: () => void // unlike set_value(""), can be undone
    focus: () => void
  }

type HistoryEntry = { value: string, selection: TextRange, input_type: string, time: number }

/* Note [Pattern editor]
------------------------

The search field is an element with contenteditable="plaintext-only" that
shows the structure of the pattern in it: groups and classes as boxes,
quantifiers as superscripts, and so on, from the syntax tree built by the
parser of the backend (see highlight/src/lib.rs).

The pattern is the text of the element, and nothing else is: so a position
in the pattern is a position in the text, and the browser does the editing.
After each change, the text is read back, parsed, and rendered anew, and the
selection restored by its offsets. See get_text_range and set_text_range.

Since the elements are replaced on every change, the browser's own undo
history doesn't work, and the editor keeps its own.

Until the parser is loaded, or if it fails to load, the pattern is shown as
plain text. In browsers without contenteditable="plaintext-only", where a
paste or a drop could bring formatting into the element, the search field is a
plain text input instead, see setup_plain_field.

*/

// on_change is called with the new value whenever it changes, by typing,
// undo, or set_value and clear.
function setup_pattern_editor(element: HTMLElement, load: Promise<PatternParser>, on_enter: () => void, on_change: (value: string) => void): PatternEditor {
  if (!supports_plaintext_only()) return setup_plain_field(element, on_enter, on_change);
  let parser: PatternParser | null = null;
  let value = "";
  const history = { entries: <HistoryEntry[]>[], index: -1 };

  const render = (selection: TextRange | null) => {
    on_change(value);
    render_pattern(element, value, parser === null ? null : parser(value));
    if (selection !== null && document.activeElement === element) {
      set_text_range(element, selection);
    }
    mark_active(element);
  };

  const record = (input_type: string, selection: TextRange) => {
    const time = Date.now();
    const top = history.entries[history.index];
    // E.g. a paste of only a line break, which is removed.
    if (top !== undefined && top.value === value) return;
    history.entries.length = history.index + 1;
    // Typing in a row, each character after the previous one, is undone at
    // once.
    const continues = top !== undefined
      && input_type === "insertText" && top.input_type === "insertText"
      && selection.start - (value.length - top.value.length) === top.selection.end
      && time - top.time < 1000;
    const entry = { value: value, selection: selection, input_type: input_type, time: time };
    if (continues) {
      history.entries[history.index] = entry;
    }
    else {
      history.entries.push(entry);
      history.index++;
    }
  };

  const restore = (index: number) => {
    if (index < 0 || index >= history.entries.length) return;
    history.index = index;
    const entry = history.entries[index];
    value = entry.value;
    render(entry.selection);
  };

  // The browser has changed the text: read it back.
  const commit = (input_type: string) => {
    const text = element.textContent ?? "";
    const selection = get_text_range(element) ?? { start: text.length, end: text.length };
    value = strip_line_breaks(text);
    const kept = {
      start: strip_line_breaks(text.substring(0, selection.start)).length,
      end: strip_line_breaks(text.substring(0, selection.end)).length
    };
    record(input_type, kept);
    render(kept);
  };

  element.addEventListener("beforeinput", event => {
    switch (event.inputType) {
      case "insertParagraph":
      case "insertLineBreak":
        // From virtual keyboards; Enter on a physical one is handled below.
        event.preventDefault();
        on_enter();
        break;
      case "historyUndo":
        event.preventDefault();
        restore(history.index - 1);
        break;
      case "historyRedo":
        event.preventDefault();
        restore(history.index + 1);
        break;
    }
  });
  element.addEventListener("input", event => {
    // Rendering during a composition would interrupt it.
    if (!(<InputEvent>event).isComposing) commit((<InputEvent>event).inputType);
  });
  element.addEventListener("compositionend", () => commit("insertCompositionText"));
  element.addEventListener("keydown", event => {
    const mod = event.ctrlKey || event.metaKey;
    const key = event.key.toLowerCase();
    if (event.key === "Enter" && !event.isComposing) {
      event.preventDefault();
      on_enter();
    }
    else if (mod && !event.altKey && key === "z") {
      event.preventDefault();
      restore(history.index + (event.shiftKey ? 1 : -1));
    }
    else if (mod && !event.altKey && key === "y") {
      event.preventDefault();
      restore(history.index + 1);
    }
  });
  document.addEventListener("selectionchange", () => mark_active(element));

  load.then(p => {
    parser = p;
    render(get_text_range(element));
  }).catch(e => console.warn("Pattern parser unavailable:", e));

  return {
    value: () => value,
    set_value: (new_value: string) => {
      value = strip_line_breaks(new_value);
      const end = { start: value.length, end: value.length };
      history.entries = [];
      history.index = -1;
      record("", end);
      render(end);
    },
    clear: () => {
      value = "";
      const start = { start: 0, end: 0 };
      record("deleteContent", start);
      render(start);
    },
    focus: () => element.focus()
  };
}

// The search is line by line, so line breaks, which can come from a paste or a
// drop, can't match. They are removed.
function strip_line_breaks(s: string): string {
  return s.replace(/[\r\n]/g, "");
}

function supports_plaintext_only(): boolean {
  const element = document.createElement("div");
  try {
    element.contentEditable = "plaintext-only";
  }
  catch (e) {
    return false; // an invalid value
  }
  return element.contentEditable === "plaintext-only";
}

// Replaces the element of the search field with a plain text input, without
// the structure of the pattern. See Note [Pattern editor]
function setup_plain_field(element: HTMLElement, on_enter: () => void, on_change: (value: string) => void): PatternEditor {
  const input = document.createElement("input");
  input.type = "text";
  input.id = element.id;
  for (const name of ["aria-label", "spellcheck", "autocapitalize", "autocorrect", "translate"]) {
    input.setAttribute(name, element.getAttribute(name) ?? "");
  }
  element.replaceWith(input);
  input.addEventListener("keydown", event => {
    if (event.key === "Enter" && !event.isComposing) on_enter();
  });
  input.addEventListener("input", () => on_change(input.value));
  return {
    value: () => input.value,
    set_value: (new_value: string) => { input.value = new_value; on_change(input.value); },
    // A change made by a script can't be undone in an input.
    clear: () => { input.value = ""; on_change(""); },
    focus: () => input.focus()
  };
}

// With the other parameters of the page, such as ?limits= and ?files=, so
// they are set again when those change.
function set_example_hrefs() {
  for (const link of Array.from(document.querySelectorAll<HTMLAnchorElement>(".examples a"))) {
    const url = new URL(window.location.href);
    url.searchParams.set("q", example_q(link));
    link.href = url.toString();
  }
}

function example_q(link: HTMLAnchorElement): string {
  return link.querySelector("code")!.textContent ?? "";
}

// The radio buttons that choose the files to search, as in ?files= on the
// page. A change searches again, as Enter does.
function setup_file_filter(on_change: () => void) {
  const current = get_file_filter();
  set_file_filter(current); // drops an unknown value from the URL
  for (const input of Array.from(document.querySelectorAll<HTMLInputElement>(".file-filter input"))) {
    input.checked = input.value === current;
    input.addEventListener("change", () => {
      if (!input.checked) return;
      set_file_filter(<FileFilter>input.value);
      on_change();
    });
  }
}

function get_file_filter(): FileFilter {
  const files = new URL(window.location.href).searchParams.get("files");
  return file_filters.find(f => f === files) ?? default_file_filter;
}

function set_file_filter(files: FileFilter) {
  const new_url = new URL(window.location.href);
  if (files === default_file_filter) {
    new_url.searchParams.delete("files");
  }
  else {
    new_url.searchParams.set("files", files);
  }
  history.replaceState(null, "", new_url.toString());
}

// Renders the patterns of the cheatsheet and of the examples as the search
// field renders patterns.
function render_cheatsheet(load: Promise<PatternParser>) {
  load.then(parser => {
    for (const example of Array.from(document.querySelectorAll<HTMLElement>(".cheatsheet code, .examples code"))) {
      const pattern = example.textContent ?? "";
      render_pattern(example, pattern, parser(pattern));
    }
  }).catch(() => {}); // reported by the search field
}

// The examples, shown without a search, are searched for when clicked. They
// are links too, e.g. to be opened in a new tab.
function setup_examples(search: (q: string) => void) {
  set_example_hrefs();
  for (const link of Array.from(document.querySelectorAll<HTMLAnchorElement>(".examples a"))) {
    const q = example_q(link);
    link.addEventListener("click", event => {
      if (event.button !== 0 || event.ctrlKey || event.metaKey || event.shiftKey || event.altKey) return;
      event.preventDefault();
      search(q);
    });
  }
}

// Renders the pattern as nested elements, from its tree if it was parsed, as
// plain text otherwise. All of the pattern is in text nodes, and nothing else
// is, see Note [Pattern editor].
function render_pattern(root: HTMLElement, pattern: string, tree: PatternTree | null) {
  if (tree === null) {
    root.replaceChildren(pattern);
    return;
  }
  const { tokens, nodes } = tree;
  const fragment = document.createDocumentFragment();
  const stack: { element: ParentNode, end: number }[] = [{ element: fragment, end: pattern.length }];
  const top = () => stack[stack.length - 1];
  let pos = 0;
  // Appends the text up to `end` to the innermost open node.
  const text = (end: number, cls: string | null) => {
    if (end <= pos) return;
    let parent: ParentNode = top().element;
    if (cls !== null) {
      const span = document.createElement("span");
      span.className = cls;
      parent.append(span);
      parent = span;
    }
    append_pattern_text(parent, pattern, pos, end);
    pos = end;
  };
  const close_until = (offset: number) => {
    while (stack.length > 1 && top().end <= offset) {
      text(top().end, null);
      stack.pop();
    }
  };
  // Tokens and nodes are sorted; a node comes before the tokens in it.
  let t = 0;
  let n = 0;
  while (t < tokens.length || n < nodes.length) {
    const node_next = n < nodes.length && (t >= tokens.length || nodes[n].start <= tokens[t].start);
    const start = node_next ? nodes[n].start : tokens[t].start;
    close_until(start);
    text(start, null);
    if (node_next) {
      const span = document.createElement("span");
      span.className = NODE_CLASSES[nodes[n].kind];
      if (nodes[n].unclosed) span.classList.add("re-unclosed");
      top().element.append(span);
      stack.push({ element: span, end: nodes[n].end });
      n++;
    }
    else {
      text(tokens[t].end, TOKEN_CLASSES[tokens[t].kind]);
      t++;
    }
  }
  close_until(pattern.length);
  text(pattern.length, null);
  root.replaceChildren(fragment);
  root.style.setProperty("--levels", nest_levels(root).toString());
}

// The backslash of an escape sequence is dimmed.
function append_pattern_text(parent: ParentNode, pattern: string, start: number, end: number) {
  if (pattern[start] === "\\" && end - start > 1) {
    const span = document.createElement("span");
    span.className = "re-backslash";
    span.textContent = "\\";
    parent.append(span);
    start++;
  }
  parent.append(pattern.substring(start, end));
}

// Sets --level of each box to the number of boxes nested in it, itself
// included, so that the outer ones are drawn larger, and returns the largest.
function nest_levels(element: Element): number {
  let inner = 0;
  for (const child of Array.from(element.children)) inner = Math.max(inner, nest_levels(child));
  if (!element.matches(BOX_SELECTOR)) return inner;
  (<HTMLElement>element).style.setProperty("--level", (inner + 1).toString());
  return inner + 1;
}

// Marks what the caret is in: the innermost box, whose parentheses or
// brackets match, and a quantifier, whose repetition shows what it repeats.
function mark_active(root: HTMLElement) {
  for (const element of Array.from(root.querySelectorAll(".re-active, .re-targeted"))) {
    element.classList.remove("re-active", "re-targeted");
  }
  const selection = document.getSelection();
  if (selection === null || selection.rangeCount === 0 || document.activeElement !== root) return;
  const node = selection.getRangeAt(0).startContainer;
  const element = node instanceof Element ? node : node.parentElement;
  const box = element?.closest(BOX_SELECTOR);
  if (box && root.contains(box)) box.classList.add("re-active");
  const quantifier = element?.closest(".re-quantifier");
  if (quantifier && root.contains(quantifier)) quantifier.parentElement!.classList.add("re-targeted");
}

// The selection as offsets into the text of the element.
function get_text_range(root: Node): TextRange | null {
  const selection = document.getSelection();
  if (selection === null || selection.rangeCount === 0) return null;
  const range = selection.getRangeAt(0);
  if (!root.contains(range.startContainer) || !root.contains(range.endContainer)) return null;
  return {
    start: text_offset(root, range.startContainer, range.startOffset),
    end: text_offset(root, range.endContainer, range.endOffset)
  };
}

function text_offset(root: Node, node: Node, offset: number): number {
  const range = document.createRange();
  range.selectNodeContents(root);
  range.setEnd(node, offset);
  return range.toString().length;
}

function set_text_range(root: Node, text_range: TextRange) {
  const [start_node, start_offset] = dom_position(root, text_range.start);
  const [end_node, end_offset] = dom_position(root, text_range.end);
  const range = document.createRange();
  range.setStart(start_node, start_offset);
  range.setEnd(end_node, end_offset);
  const selection = document.getSelection()!;
  selection.removeAllRanges();
  selection.addRange(range);
}

// An offset between two text nodes is at the end of the first or the start of
// the second; of the two, the one in fewer elements, so that the caret is
// outside of a box rather than inside it, after `(a)` for example.
function dom_position(root: Node, offset: number): [Node, number] {
  const walker = document.createTreeWalker(root, NodeFilter.SHOW_TEXT);
  let pos = 0;
  let node: Node | null;
  while ((node = walker.nextNode()) !== null) {
    const len = (<Text>node).length;
    if (pos + len < offset) {
      pos += len;
      continue;
    }
    if (pos + len === offset) {
      const next = walker.nextNode();
      if (next !== null && depth(root, next) < depth(root, node)) return [next, 0];
    }
    return [node, offset - pos];
  }
  return [root, root.childNodes.length];
}

function depth(root: Node, node: Node): number {
  let d = 0;
  for (let n: Node | null = node; n !== null && n !== root; n = n.parentNode) d++;
  return d;
}

// The empty pattern is no search: the page is as without ?q.
function is_no_search(q: string): boolean {
  return q === "";
}

function is_search(q: string): boolean {
  return !is_no_search(q);
}

// The results of the previous search are replaced, so the page goes back to
// its top, rather than to the same distance into different results.
function run_search(q: string) {
  window.scrollTo(0, 0);
  document.getElementById("examples")!.hidden = is_search(q);
  document.getElementById("cheatsheet")!.hidden = is_search(q);
  const old_results = document.getElementById("results")!;
  if (is_no_search(q)) {
    document.title = page_title;
    const empty = document.createElement("div");
    empty.id = "results";
    old_results.replaceWith(empty);
    return;
  }
  set_title(q);
  const result_map: PkgResultMap = {}
  const results = instantiate_results_template();
  old_results.parentNode!.replaceChild(results.element, old_results);
  const files = get_file_filter();
  const resource = rg_endpoint(q, files);
  fetch_and_process(q, files, resource, result_map, results).catch(
    error => {
      const err = instantiate_error_template(error.toString());
      results.items.append(err);
      results.status.textContent = "Search failed";
    });
}

function endpoint_path(endpoint: string): string {
  return page_relative_path(endpoint) + '/';
}

function page_relative_path(name: string): string {
  const current_path = window.location.pathname;
  const slash = current_path.substr(-1) == '/' ? '' : '/';
  return current_path + slash + name;
}

// ?limits=N,M on the page is passed on to the backend, which stops searching a
// file once it has more than N matches, and a package once it has more than M.
// See Note [Search limits] in backend/Search.hs
// The file filter is always passed, since the default of the backend differs
// from that of the page. See Note [File filter] in backend/Search.hs
function rg_endpoint(q: string, files: FileFilter): string {
  const params = new URLSearchParams({ files: files });
  const limits = new URL(window.location.href).searchParams.get("limits");
  if (limits !== null) params.set("limits", limits);
  return endpoint_path('rg') + encodeURIComponent(q) + "?" + params.toString();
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
  if (is_no_search(q)) {
    new_url.searchParams.delete("q");
  }
  else {
    new_url.searchParams.set("q", q);
  }
  history.replaceState(null, "", new_url.toString());
}

function set_title(q: string) {
  document.title = "Hackage Search: " + q;
}

async function fetch_and_process(q: string, files: FileFilter, resource: string, result_map: PkgResultMap, results: Results) {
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
    results.footer.append(instantiate_download_template(q, files, chunks));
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

function instantiate_download_template(q: string, files: FileFilter, chunks: Uint8Array<ArrayBuffer>[]): Element {
  const download = clone_template("download-template");
  // The size of the response, which the download is a little smaller than:
  // the same data, without the fields repeated on every line.
  const size = chunks.reduce((sum, chunk) => sum + chunk.byteLength, 0);
  download.querySelector(".results-download-size")!.textContent = "(" + format_size(size) + ")";
  download.querySelector("button")!.addEventListener("click", async () => {
    // Parsed again on demand rather than kept around after rendering.
    const response = await new Blob(chunks).text();
    const json = JSON.stringify(group_search_out(q, files, response));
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
function group_search_out(q: string, files: FileFilter, response: string): SearchDownload {
  const download: SearchDownload = { query: q, files: files, matches: 0, truncated: null, packages: [] };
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
