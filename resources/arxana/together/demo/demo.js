import { authorColour, createClient, decorations, load, localChange } from "./binding.js";
import { text, utf16OffsetToIndex } from "./together.js";
import { allNoteExtents, notesAtIndex, NOTE_COLOURS, underlineRuns } from "./notes.js";

// Fictional sample written for public use. No data is read from the hub.
const seed = { rev: 0, runs: [
  { id: ["Mira.sample", 1], attrs: { author: "Mira" },
    text: "What are we trying?\nA weekly repair table where neighbours can bring one thing they would otherwise throw away.\n\n",
    note: { id: "first-session", author: "Sam", text: "Keep the first session small. One shared table is enough to learn whether people want to come back." } },
  { id: ["Sam.sample", 1], attrs: { author: "Sam" },
    text: "Who should be involved?\nAsk library staff, volunteer repairers, and people who have never tried repairing anything.\n\n",
    note: { id: "new-visitors", author: "Mira", text: "Invite someone who has never used the library workshops. They may notice barriers regulars no longer see." } },
  { id: ["Mira.second", 1], attrs: { author: "Mira" },
    text: "What would we test?\nStart with one Saturday. Ask visitors what made it easy or hard to take part.\n",
    note: { id: "unsuccessful-repairs", author: "Sam", text: "Ask the same question of people whose repairs didn't work. A successful repair isn't the only useful outcome." } },
] };
const fresh = () => load(createClient({ site: "You.demo", author: "You" }), seed);
const byId = (id) => document.getElementById(id);
const copy = byId("copy");
const layer = byId("edit-view");
const status = byId("status");
let state = fresh();
let composing = false;

const editorNotes = seed.runs.filter(({ note }) => note).map(({ id, text, note }) => {
  const heading = text.split("\n", 1)[0];
  return { ...note, heading, start: id, end: [id[0], id[1] + [...heading].length - 1],
    colour: note.author === "Sam" ? "blue" : "purple" };
});
const cards = new Map(editorNotes.map((note) => {
  const card = makeNote(note, NOTE_COLOURS[note.colour], "article");
  const hint = document.createElement("p");
  hint.className = "muted";
  hint.hidden = true;
  hint.textContent = "The annotated text was deleted.";
  card.prepend(Object.assign(document.createElement("p"), { textContent: note.heading }));
  card.append(hint);
  byId("edit-notes").append(card);
  return [note.id, { card, hint }];
}));
let resolved = [];

function highlightNote() {
  const caret = utf16OffsetToIndex(copy.value, copy.selectionStart);
  const current = new Set(notesAtIndex(resolved, caret).map(({ id }) => id));
  for (const [id, { card }] of cards) card.classList.toggle("is-current", current.has(id));
}

function paintEditor() {
  ({ resolved } = allNoteExtents(state.doc, editorNotes));
  const attached = new Set(resolved.filter(({ extent }) => extent.live > 0).map(({ id }) => id));
  for (const [id, { hint }] of cards) hint.hidden = attached.has(id);
  const runs = underlineRuns(decorations(state), resolved);
  layer.replaceChildren(...runs.map(({ author, text, underline }) => {
    const span = document.createElement("span");
    span.dataset.author = author;
    span.style.color = authorColour(author);
    if (underline) span.style.textDecoration = `underline 2px ${underline}`;
    span.textContent = text;
    return span;
  }));
  if (copy.value.endsWith("\n") || copy.value === "") layer.append("\u200b");
  paintLegend(byId("edit-legend"), runs.map(({ author }) => author));
  highlightNote();
}

function paintLegend(legend, authors) {
  legend.replaceChildren(...Array.from(new Set(authors), (author) => {
    const label = document.createElement("span");
    label.className = "legend-item";
    label.style.color = authorColour(author);
    label.textContent = author;
    return label;
  }));
}

function scroll() {
  layer.scrollTop = copy.scrollTop;
  layer.scrollLeft = copy.scrollLeft;
}

function update() {
  const previous = text(state.doc);
  if (copy.value === previous) return;
  state = localChange(state, previous, copy.value, copy.selectionEnd).state;
  paintEditor();
  scroll();
  status.textContent = "";
}

function reset() {
  state = fresh();
  copy.value = text(state.doc);
  copy.setSelectionRange(0, 0);
  copy.scrollTop = 0;
  paintEditor();
  scroll();
}

function makeNote(note, colour, tag) {
  const element = document.createElement(tag);
  element.className = "margin-note";
  element.dataset.noteId = note.id;
  element.style.borderColor = colour;
  const label = document.createElement("strong");
  label.textContent = `${note.author}’s note`;
  label.style.color = colour;
  const comment = document.createElement("p");
  comment.textContent = note.text;
  element.append(label, comment);
  return element;
}

// Notes are separate from the document text in both reader and editor.
function paintReader() {
  const view = byId("read-view");
  paintLegend(byId("read-legend"), seed.runs.map(({ attrs }) => attrs.author));
  view.replaceChildren(...seed.runs.map(({ attrs: { author }, text, note }) => {
    const row = document.createElement("div");
    row.className = "reader-row";
    const passage = document.createElement("p");
    passage.className = "sample-passage";
    passage.style.color = authorColour(author);
    if (!note) {
      passage.textContent = text;
      row.append(passage);
      return row;
    }
    const id = `note-${note.id}`;
    const headingEnd = text.indexOf("\n");
    const link = document.createElement("a");
    link.className = "note-anchor";
    link.href = `#${id}`;
    link.textContent = text.slice(0, headingEnd);
    link.setAttribute("aria-describedby", `${id}-label`);
    passage.append(link, text.slice(headingEnd).trimEnd());
    const aside = makeNote(note, authorColour(note.author), "aside");
    aside.id = id;
    aside.tabIndex = -1;
    aside.setAttribute("aria-labelledby", `${id}-label`);
    aside.querySelector("strong").id = `${id}-label`;
    row.append(passage, aside);
    return row;
  }));
}

paintReader();
const start = byId("try-copy");
start.hidden = false;
start.addEventListener("click", () => {
  const scratch = byId("scratch");
  if (scratch.hidden) {
    scratch.hidden = false;
    reset();
  }
  copy.focus();
});
copy.addEventListener("scroll", scroll);
copy.addEventListener("selectionchange", highlightNote);
copy.addEventListener("compositionstart", () => { composing = true; });
copy.addEventListener("compositionend", () => { composing = false; update(); });
copy.addEventListener("input", (event) => { if (!composing && !event.isComposing) update(); });
byId("reset").addEventListener("click", () => {
  reset();
  status.textContent = "Copy reset.";
  copy.focus();
});
