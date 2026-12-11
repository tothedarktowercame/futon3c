import assert from "node:assert/strict";
import { execFileSync, spawnSync } from "node:child_process";
import { createHash } from "node:crypto";
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { test } from "node:test";
import { fileURLToPath } from "node:url";
import { passage, reading, sharedAddresses } from "../../resources/arxana/together/review-story/reading.mjs";

const atRepo = (path) => fileURLToPath(new URL(`../../${path}`, import.meta.url));

test("build exports the exact installed story; two typed queries return ordered spans and links", async (t) => {
  const scratch = mkdtempSync(join(tmpdir(), "review-reading-"));
  t.after(() => rmSync(scratch, { recursive: true, force: true }));
  const output = join(scratch, "site");
  execFileSync("bash", [atRepo("scripts/build-arxana-review-story.sh"), output]);
  const installed = join(output, "story.js");
  const bytes = readFileSync(installed);
  const generated = readFileSync(join(output, "reading-source.js"));
  const { default: graph } = await import(`data:text/javascript;base64,${generated.toString("base64")}`);
  assert.equal(graph.source, bytes.toString("utf8"));
  assert.equal(graph.revision, createHash("sha256").update(bytes).digest("hex"));
  graph.edges.push({ type: "calls", from: "irrelevant", to: "explanation" });
  const explanation = reading(graph, "explain");
  const usage = reading(graph, "uses");
  assert.deepEqual(explanation.spans.map(({ id }) => id), ["explanation", "picker"]);
  assert.deepEqual(usage.spans.map(({ id }) => id), ["picker", "caller"]);
  assert.deepEqual(explanation.links.map(({ type }) => type), ["documents"]);
  assert.deepEqual(usage.links.map(({ type }) => type), ["calls"]);
  assert.deepEqual([...sharedAddresses(explanation, usage)], [usage.spans[0].address]);
  assert.match(passage(graph, "caller").text, /const index = sceneIndex\(/);
  const picker = passage(graph, "picker", 2);
  assert.match(picker.text, /^function sceneIndex\(/);
  assert.match(picker.before, /codereading:begin picker\n$/);
  assert.match(picker.after, /^\/\/ codereading:end picker/);
  assert.throws(() => reading(graph, "all-edges"), RangeError);

  writeFileSync(installed, `${graph.source}\n// codereading:begin picker\n`);
  const duplicate = spawnSync("python3", [atRepo("scripts/build-arxana-review-reading.py"), output], { encoding: "utf8" });
  assert.notEqual(duplicate.status, 0);
  assert.match(duplicate.stderr, /exactly one nonempty picker region/);
});

test("equal words at two code-point ranges are not the same passage", () => {
  const graph = { path: "story.js", revision: "test", source: "😀 word word", spans: { picker: [2, 6], caller: [7, 11] }, edges: [{ type: "calls", from: "caller", to: "picker" }] };
  assert.equal(passage(graph, "picker").text, "word");
  assert.equal(passage(graph, "caller").text, "word");
  const { spans } = reading(graph, "uses");
  assert.equal(sharedAddresses({ spans: [spans[0]] }, { spans: [spans[1]] }).size, 0);
});
