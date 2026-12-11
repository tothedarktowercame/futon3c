// The only public queries are one hop from the scene picker over the released graph.
const questions = new Map([["explain", "documents"], ["uses", "calls"]]);

export function reading(graph, question) {
  const type = questions.get(question);
  if (!type) throw new RangeError("Unknown reading question");
  const links = graph.edges.filter((edge) => edge.type === type && edge.to === "picker");
  const neighbors = links.map((edge) => edge.from);
  const order = question === "explain" ? [...neighbors, "picker"] : ["picker", ...neighbors];
  return { spans: [...new Set(order)].map((id) => ({ id, address: address(graph, id) })), links };
}

export function address(graph, id) {
  const [start, end] = graph.spans[id];
  return `${graph.path}@sha256:${graph.revision}#cp=${start}:${end}`;
}

export function sharedAddresses(left, right) {
  const addresses = new Set(right.spans.map(({ address }) => address));
  return new Set(left.spans.map(({ address }) => address).filter((value) => addresses.has(value)));
}

export function passage(graph, id, context = 0) {
  const chars = Array.from(graph.source);
  const [start, end] = graph.spans[id];
  const before = chars.slice(0, start).join("").split("\n");
  const after = chars.slice(end).join("").split("\n");
  return {
    text: chars.slice(start, end).join(""),
    line: before.length,
    before: before.slice(-1 - context).join("\n"),
    after: after.slice(0, context).join("\n"),
  };
}
