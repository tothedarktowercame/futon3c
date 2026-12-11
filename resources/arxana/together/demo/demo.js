import { authorColour, createClient, decorations, load, localChange } from "./binding.js";
import { text } from "./together.js";

// Fictional sample written for public use. No data is read from the hub.
const seed = { rev: 0, runs: [
  { id: ["Mira.sample", 1], text: "What are we trying?\nA weekly repair table where neighbours can bring one thing they would otherwise throw away.\n\n" },
  { id: ["Sam.sample", 1], text: "Who should be involved?\nAsk library staff, volunteer repairers, and people who have never tried repairing anything.\n\n" },
  { id: ["Mira.second", 1], text: "What would we test?\nStart with one Saturday. Ask visitors what made it easy or hard to take part.\n" },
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
  legend.replaceChildren(...Array.from(new Set(runs.map(({ author }) => author)), (author) => {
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

paint(state, byId("read-view"), byId("read-legend"));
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
