import { authorColour, createClient, decorations, load, localChange } from "./binding.js";
import { text } from "./together.js";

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

function paint(state, view, legend, editable = false) {
  const runs = decorations(state);
  view.replaceChildren(...runs.map(({ author, text }) => {
    const span = document.createElement("span");
    span.dataset.author = author;
    span.style.color = authorColour(author);
    span.textContent = text;
    return span;
  }));
  if (editable && (copy.value.endsWith("\n") || copy.value === "")) view.append("\u200b");
  paintLegend(legend, runs.map(({ author }) => author));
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
  paint(state, layer, byId("edit-legend"), true);
  scroll();
  status.textContent = "";
}

function reset() {
  state = fresh();
  copy.value = text(state.doc);
  copy.setSelectionRange(0, 0);
  copy.scrollTop = 0;
  paint(state, layer, byId("edit-legend"), true);
  scroll();
}

// Notes belong to the reader. The model loads each run's text and character
// attributes but not its separate editorial note.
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
    const aside = document.createElement("aside");
    aside.className = "margin-note";
    aside.id = id;
    aside.tabIndex = -1;
    aside.setAttribute("aria-labelledby", `${id}-label`);
    aside.style.borderColor = authorColour(note.author);
    const label = document.createElement("strong");
    label.id = `${id}-label`;
    label.textContent = `${note.author}’s note`;
    label.style.color = authorColour(note.author);
    const comment = document.createElement("p");
    comment.textContent = note.text;
    aside.append(label, comment);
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
copy.addEventListener("compositionstart", () => { composing = true; });
copy.addEventListener("compositionend", () => { composing = false; update(); });
copy.addEventListener("input", (event) => { if (!composing && !event.isComposing) update(); });
byId("reset").addEventListener("click", () => {
  reset();
  status.textContent = "Copy reset.";
  copy.focus();
});
