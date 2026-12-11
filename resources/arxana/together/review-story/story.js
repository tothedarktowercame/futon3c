import { authorColour, createClient, decorations, load, localChange } from "./binding.js";
import { text } from "./together.js";
import { allNoteExtents, NOTE_COLOURS, underlineRuns } from "./notes.js";

const original = "The pilot reduced wait times for everyone.";
const wording = "everyone";
const site = "Mira.draft";
const first = [...original.slice(0, original.indexOf(wording))].length + 1;
const review = { id: "review", start: [site, first], end: [site, first + wording.length - 1], colour: "green" };
const opening = load(createClient({ site: "You.copy", author: "You" }), {
  rev: 0, runs: [{ id: [site, 1], text: original, attrs: { author: "Mira" } }],
});
const narrowed = "Of the 18 people who completed follow-up, 12 reported shorter waits.";
const caveat = " We don’t know whether the other six saw an improvement.";
const change = (state, value, caret = value.length) => localChange(state, text(state.doc), value, caret).state;
const revised = change({ ...opening, site: "Mira.revision", author: "Mira" }, narrowed);
const qualified = change({ ...revised, site: "Sam.review", author: "Sam" }, narrowed + caveat);

const stages = [
  { title: "The draft", state: opening },
  { title: "The draft and its source", state: opening, source: true },
  { title: "The revised draft", state: qualified, source: true },
];
const byId = (id) => document.getElementById(id);
function el(tag, content, className) {
  const node = document.createElement(tag);
  if (content != null) node.textContent = content;
  if (className) node.className = className;
  return node;
}

function spans(state, resolved) {
  return underlineRuns(decorations(state), resolved).map(({ author, text, underline }) => {
    const span = el("span", text);
    span.dataset.author = author;
    span.style.color = authorColour(author);
    if (underline) {
      span.dataset.anchor = "review";
      span.style.textDecoration = `underline 2px ${underline}`;
    }
    return span;
  });
}

function paintAuthors(node, state) {
  node.replaceChildren(...[...new Set(decorations(state).map(({ author }) => author))].map((author) => {
    const label = el("span", author, "legend-item");
    label.style.color = authorColour(author);
    return label;
  }));
}

function paintNote(notePanel, resolved) {
  const extent = resolved[0]?.extent;
  const status = extent?.live
    ? `Attached to “${extent.text}”${extent.deleted ? ` · ${extent.deleted} original characters deleted` : ""}`
    : `Original wording deleted: “${wording}”. This note is not attached to the replacement.`;
  const current = notePanel.querySelector(".note-status");
  if (current.textContent !== status) current.textContent = status;
  notePanel.dataset.anchorState = extent?.live ? "attached" : "deleted";
}

function noteCard(live = false) {
  const node = el("aside", null, "margin");
  const status = el("p", null, "note-status muted");
  if (live) status.setAttribute("role", "status");
  node.append(el("h3", "Sam’s review note"), el("p", "Does the source actually say ‘everyone’?"), status);
  return node;
}

function sourceCard() {
  const node = el("aside", null, "source");
  const quote = el("blockquote");
  quote.append(el("mark", "Of the 18 people who completed follow-up, 12 reported shorter waits. Six people did not complete follow-up."));
  node.append(el("h3", "Pilot follow-up"), el("p", "Sample report · revision 2 · Results, paragraph 3", "muted"), quote,
    el("p", "Sam linked these two sentences: one gives the result, the other says whose outcomes are missing."));
  return node;
}

function renderScene(node, index) {
  const stage = stages[index];
  const { resolved } = allNoteExtents(stage.state.doc, [review]);
  const draft = el("p", null, "draft");
  draft.append(...spans(stage.state, resolved));
  const authors = el("p", null, "legend");
  paintAuthors(authors, stage.state);
  const margin = noteCard();
  paintNote(margin, resolved);
  node.dataset.scene = index;
  node.replaceChildren(el("p", "Draft / Review", "eyebrow"), el("h3", stage.title), draft, authors, margin);
  if (stage.source) node.append(sourceCard());
}

const beats = [...document.querySelectorAll("[data-beat]")];
for (const [index, beat] of beats.entries()) {
  const inline = beat.querySelector(".inline-scene");
  inline.classList.add("scene");
  renderScene(inline, index);
}

const sticky = byId("scene");
let active = -1;
let frame = 0;
// codereading:begin explanation
/**
 * Choose the last story beat whose top has reached the trigger line in the viewport.
 * Before any beat reaches the line, keep the opening illustration.
 */
// codereading:end explanation
// codereading:begin picker
function sceneIndex(tops, viewportHeight) {
  const trigger = viewportHeight * 0.48;
  let index = 0;
  for (const [i, top] of tops.entries()) {
    if (top <= trigger) index = i;
  }
  return index;
}
// codereading:end picker

// codereading:begin caller
function updateScene() {
  frame = 0;
  const index = sceneIndex(beats.map((beat) => beat.getBoundingClientRect().top), window.innerHeight);
  if (index !== active) {
    renderScene(sticky, index);
    active = index;
    sticky.scrollTop = 0;
  }
}
// codereading:end caller
function scheduleScene() {
  if (!frame) frame = requestAnimationFrame(updateScene);
}
window.addEventListener("scroll", scheduleScene, { passive: true });
window.addEventListener("resize", scheduleScene);
updateScene();

const editor = byId("editor");
const layer = byId("edit-layer");
const margin = noteCard(true);
byId("edit-note").append(margin);
let edit = opening;
let composing = false;
function syncScroll() {
  layer.scrollTop = editor.scrollTop;
  layer.scrollLeft = editor.scrollLeft;
}
function paintEditor() {
  const { resolved } = allNoteExtents(edit.doc, [review]);
  layer.replaceChildren(...spans(edit, resolved));
  if (!editor.value || editor.value.endsWith("\n")) layer.append("\u200b");
  paintNote(margin, resolved);
  paintAuthors(byId("edit-authors"), edit);
  syncScroll();
}
function editInput() {
  if (editor.value === text(edit.doc)) return;
  edit = change(edit, editor.value, editor.selectionEnd);
  byId("reset-status").textContent = "";
  paintEditor();
}
function reset() {
  edit = opening;
  editor.value = original;
  editor.setSelectionRange(0, 0);
  editor.scrollTop = 0;
  paintEditor();
}
editor.addEventListener("scroll", syncScroll);
editor.addEventListener("compositionstart", () => { composing = true; });
editor.addEventListener("compositionend", () => { composing = false; editInput(); });
editor.addEventListener("input", (event) => { if (!composing && !event.isComposing) editInput(); });
byId("reset").addEventListener("click", () => {
  reset();
  byId("reset-status").textContent = " Original draft restored.";
  editor.focus();
});
reset();
byId("try").hidden = false;
