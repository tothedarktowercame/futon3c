import graph from "./reading-source.js";
import { reading, sharedAddresses, passage } from "./reading.mjs";

const section = document.getElementById("ask");
const context = section.querySelector(".reading-context");
const heading = context.querySelector("h3");
const titles = { explanation: "The doc comment", picker: "The scene picker", caller: "The scroll handler" };
const questions = new Map();
const nodes = new Map();

function el(tag, text, className) {
  const node = document.createElement(tag);
  if (text != null) node.textContent = text;
  if (className) node.className = className;
  return node;
}

function openContext(id, address) {
  const excerpt = passage(graph, id, 5);
  heading.textContent = `story.js · line ${excerpt.line}`;
  context.querySelector(".span-address").textContent = address;
  context.querySelector("pre").replaceChildren(excerpt.before, el("mark", excerpt.text), excerpt.after);
  context.hidden = false;
  heading.focus();
  heading.scrollIntoView({ block: "nearest" });
}

function render(card, result) {
  const output = card.querySelector(".reading-result");
  const rendered = result.spans.map(({ id, address }) => {
    const excerpt = passage(graph, id);
    const title = el("h4", titles[id]);
    const location = el("p", `story.js:${excerpt.line} · ${graph.revision.slice(0, 12)}`, "muted");
    const shared = el("span", "Shared source span", "shared-span");
    shared.hidden = true;
    location.append(" ", shared);
    const pre = el("pre");
    pre.append(el("code", excerpt.text));
    pre.tabIndex = 0;
    const button = el("button", `Show in source: ${titles[id]}`);
    button.type = "button";
    button.addEventListener("click", () => openContext(id, address));
    const details = el("details");
    details.append(el("summary", "Span address"), el("code", address, "span-address"));
    const block = el("div", null, "reading-span");
    block.append(title, location, pre, button, details);
    return { address, shared, block };
  });
  const overlay = el("details");
  const list = el("ul");
  for (const { id, type, from, to } of result.links) {
    const row = el("li", `${titles[from]} → ${type} → ${titles[to]} `);
    row.append(el("code", `(${id})`));
    list.append(row);
  }
  overlay.append(el("summary", `Overlay links (${result.links.length})`), list);
  output.replaceChildren(...rendered.map(({ block }) => block), overlay);
  card.querySelector(".reading-status").textContent = `${rendered.length} spans assembled.`;
  return rendered;
}

for (const card of section.querySelectorAll("[data-question]")) {
  const question = card.dataset.question;
  const button = card.querySelector("button");
  button.disabled = false;
  button.addEventListener("click", () => {
    const result = reading(graph, question);
    questions.set(question, result);
    nodes.set(question, render(card, result));
    if (questions.size === 2) {
      const shared = sharedAddresses(questions.get("explain"), questions.get("uses"));
      for (const views of nodes.values()) {
        for (const view of views) view.shared.hidden = !shared.has(view.address);
      }
      section.querySelector(".reading-comparison").textContent = `${shared.size} source span shared by address.`;
    }
  });
}
