'use strict';
// The page's navigation guarantees, judged with ramo over what walk.js saw in a browser.
// Joe, 2026-11-30: "make the page-native guarantees enforced by ramo ... 'not too many cards on
// the page at one time' ... 'I can find my way back, up, or down'".
//
// Every relation below finds VIOLATIONS: a guarantee holds when its relation has no answer.
// The facts are finite and ground (the views and clicks walk.js recorded), run() is exhaustive,
// and nothing is negated except closed goals over those facts (groundNot), as in
// ../arxana-design-catalogue-ramo. This program does not open the page: a guarantee is only as
// good as the walk, and an empty walk is itself a violation.
const { Rel, run, eq, conde, succeedo, failo } = require('ramo');

const MAX_CARDS = 1;       // cards shown at one time
const SCREEN = 768;        // a laptop screen, in px, at the walk's viewport

const membero = (value, values) => conde(...values.map(v => eq(value, v)));
const groundNot = (...goals) => (run(1)(q => [...goals, eq(q, true)]).length ? failo : succeedo);
const same = (a, b) => eq(JSON.stringify(a), JSON.stringify(b));  // lists compared as written
const when = cond => (cond ? succeedo : failo);

// The way up from a card, as a relation: up(card, parent). Its closure is taken to a fixed point
// (below) so a cycle of Up links cannot make the search run forever.
const upo = (child, parent, facts) => conde(...facts.model.cards.map(c => [eq(child, c.id), eq(parent, c.up)]));

function ancestors(id, facts) {
  const seen = [];
  let frontier = [id];
  while (frontier.length) {
    const next = [];
    for (const x of frontier) {
      for (const p of run()(q => upo(x, q, facts))) {
        if (!seen.includes(p)) { seen.push(p); next.push(p); }
      }
    }
    frontier = next;
  }
  return seen;
}

function reachedDown(facts) {
  // Everything a reader reaches from the three tab tops by links that are shown.
  const shownLinks = Object.fromEntries(facts.views.map(v => [v.view, v.links]));
  const stepo = (from, to) => conde(...Object.entries(shownLinks).map(([v, links]) => [eq(from, v), membero(to, links.length ? links : [null])]));
  const seen = [...facts.model.sections];
  let frontier = [...seen];
  while (frontier.length) {
    const next = [];
    for (const x of frontier) {
      for (const y of run()(q => stepo(x, q))) {
        if (y !== null && !seen.includes(y)) { seen.push(y); next.push(y); }
      }
    }
    frontier = next;
  }
  return seen;
}

const GUARANTEES = {
  'the walk saw the page': Rel((q, f) => conde(
    [when(!f.model.cards.length || f.views.length < f.model.cards.length), eq(q, { reason: 'the walk recorded fewer views than cards' })],
    [when(!f.clicks.length), eq(q, { reason: 'the walk clicked nothing' })],
    ...f.errors.map(e => [eq(q, { reason: 'script error on the page', error: e })]))),

  [`at most ${MAX_CARDS} card is shown at a time`]: Rel((q, f) => conde(...f.views.map(v =>
    [when(v.cards.length > MAX_CARDS), eq(q, { view: v.view, shown: v.cards.length })]))),

  'what a link points at is what is shown': Rel((q, f) => conde(...f.views.flatMap(v => [
    [when(v.view !== '' && v.targetShown !== true), eq(q, { view: v.view, reason: 'its target is not shown' })],
    [when(f.model.cards.some(c => c.id === v.view) && !(v.cards.length === 1 && v.cards[0] === v.view)),
      eq(q, { view: v.view, reason: 'a card other than the one pointed at is shown', shown: v.cards })]]))),

  'one tab is shown, and it is the tab the target is in': Rel((q, f) => conde(...f.views.map(v => {
    const want = v.view === '' ? 'p-futon' : f.model.sections.includes(v.view) ? v.view : f.model.tabOf[v.view];
    return [groundNot(same(v.sections, [want]), same(v.tabs, [want])), eq(q, { view: v.view, want, sections: v.sections, tabs: v.tabs })];
  }))),

  'up: every card shows a link to its parent, and going up always ends at a tab': Rel((q, f) => conde(...f.model.cards.flatMap(c => {
    const view = f.views.find(v => v.view === c.id) || { links: [] };
    const up = ancestors(c.id, f);
    return [
      [groundNot(membero(c.up, view.links.length ? view.links : [null])), eq(q, { card: c.id, reason: 'its Up link is not shown' })],
      [groundNot(membero(c.tab, up.length ? up : [null])), eq(q, { card: c.id, reason: 'going up does not reach its tab', reached: up })]];
  }))),

  'down: every card shows links to what is inside it, and every card is reached from a tab by shown links': Rel((q, f) => {
    const reached = reachedDown(f);
    return conde(...f.model.cards.flatMap(c => {
      const view = f.views.find(v => v.view === c.id) || { links: [] };
      return [
        ...c.down.map(d => [groundNot(membero(d, view.links.length ? view.links : [null])), eq(q, { card: c.id, reason: 'a link down is not shown', to: d })]),
        [groundNot(membero(c.id, reached)), eq(q, { card: c.id, reason: 'no chain of shown links reaches it from a tab' })]];
    }));
  }),

  'clicking Up or a link down lands on what it names': Rel((q, f) => conde(...f.clicks.map(c =>
    [groundNot(eq(c.clicked, true), eq(c.landed, c.href), eq(c.targetShown, true)), eq(q, { from: c.from, kind: c.kind, href: c.href, landed: c.landed })]))),

  'back: the browser\'s back button returns to the card you came from': Rel((q, f) => conde(...f.clicks.map(c =>
    [groundNot(eq(c.backTo, c.from), same(c.backCards, [c.from])), eq(q, { from: c.from, href: c.href, back: c.backTo })]))),
};

// Measured and reported, not yet a guarantee: cards taller than one laptop screen.
function tall(facts) {
  return facts.views.filter(v => v.height !== null && v.height > SCREEN).map(v => ({ card: v.view, height: v.height }));
}

function judge(facts) {
  const checks = Object.entries(GUARANTEES).map(([name, rel]) => {
    const violations = [...new Set(run()(q => rel(q, facts)).map(v => JSON.stringify(v)))].map(v => JSON.parse(v));
    return { guarantee: name, ok: violations.length === 0, violations: violations.slice(0, 5), count: violations.length };
  });
  return { ok: checks.every(c => c.ok), checks, taller_than_a_screen: tall(facts), screen: SCREEN,
           views: facts.views.length, clicks: facts.clicks.length, walked_epoch: facts.walked_epoch,
           build: facts.model.build, max_cards: MAX_CARDS };
}

module.exports = { judge, GUARANTEES, MAX_CARDS };
if (require.main === module) {
  const facts = JSON.parse(require('node:fs').readFileSync(process.argv[2] || 0, 'utf8'));
  const out = judge(facts);
  for (const c of out.checks) console.error(`${c.ok ? 'ok  ' : 'FAIL'} ${c.guarantee}${c.ok ? '' : ': ' + JSON.stringify(c.violations[0]) + (c.count > 1 ? ` (+${c.count - 1} more)` : '')}`);
  process.stdout.write(JSON.stringify(out, null, 1));
  process.exit(out.ok ? 0 : 1);
}
