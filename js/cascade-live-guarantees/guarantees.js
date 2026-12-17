'use strict';
// The page's navigation guarantees, judged with ramo over what walk.js saw in a browser.
// Joe, 2026-11-30: "make the page-native guarantees enforced by ramo ... 'not too many cards on
// the page at one time' ... 'I can find my way back, up, or down'".
//
// Every relation below finds VIOLATIONS: a guarantee holds when its relation has no answer.
// The facts are finite and ground (the views and clicks walk.js recorded), run() is exhaustive,
// and nothing is negated except closed goals over those facts (groundNot), as in
// ../arxana-design-catalogue-ramo. This program does not open the page: a guarantee is only as
// good as the walk, and a walk that missed a card or a link target is itself a violation.
//
// What ramo does here, stated plainly (claude-14's review, 2026-11-30): ramo enumerates the
// violations of each guarantee and unifies the simple facts (a link is among those shown, a click
// landed where its link points). The tests on numbers and whole lists (when, same) and the two
// closures (ancestors, reachedDown, each a loop of ramo queries to a fixed point) are JavaScript.
// So "judged with ramo" means: stated as relations whose answers are violations, with each
// relation given its bad case in test.js. It does not mean the whole judgment is relational.
const { Rel, run, eq, conde, succeedo, failo } = require('ramo');

const MAX_CARDS = 1;       // cards shown at one time
const SCREEN = 768;        // a laptop screen, in px, at the walk's viewport
const READER_FIELDS = ['question', 'significance', 'completion', 'current', 'source'];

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
    [when(!f.model.cards.length), eq(q, { reason: 'the walk found no cards' })],
    [when(!f.clicks.length), eq(q, { reason: 'the walk clicked nothing' })],
    ...[...f.model.sections, ...f.model.targets, ...f.model.cards.map(c => c.id)].map(id =>
      [groundNot(membero(id, f.views.map(v => v.view))), eq(q, { reason: 'the walk has no view of something the page links to', id })]),
    ...f.model.cards.flatMap(c => [['up', 1], ['down', c.down.length]].map(([kind, n]) =>
      [when(f.clicks.filter(k => k.from === c.id && k.kind === kind).length < n), eq(q, { reason: 'the walk did not click every link', card: c.id, kind })])),
    [when(f.clicks.filter(k => k.kind === 'tab').length < f.model.sections.length), eq(q, { reason: 'the walk did not click every tab link' })],
    ...f.errors.map(e => [eq(q, { reason: 'script error on the page', error: e })]))),

  [`at most ${MAX_CARDS} card is shown at a time`]: Rel((q, f) => conde(...f.views.map(v =>
    [when(v.cards.length > MAX_CARDS), eq(q, { view: v.view, shown: v.cards.length })]))),

  'what a link points at is what is shown': Rel((q, f) => conde(...f.views.flatMap(v => [
    [when(v.view !== '' && v.targetShown !== true), eq(q, { view: v.view, reason: 'its target is not shown' })],
    [when(v.targetOpen === false), eq(q, { view: v.view, reason: 'its target is a fold-out that stayed shut' })],
    [when(f.model.cards.some(c => c.id === v.view) && !(v.cards.length === 1 && v.cards[0] === v.view)),
      eq(q, { view: v.view, reason: 'a card other than the one pointed at is shown', shown: v.cards })]]))),

  'every spatial address alias shows its addressed card': Rel((q, f) => conde(
    ...((f.addressAliases || []).length ? (f.addressAliases || []).map(a =>
      [groundNot(eq(a.targetShown, true), same(a.cards, [a.card])),
       eq(q, { alias: a.alias, card: a.card, shown: a.cards })]) :
      [[eq(q, { reason: 'the page exposes no spatial address aliases' })]]))),

  'the registry map follows its B and K room hierarchy': Rel((q, f) => {
    const root = (f.registryMap || {})['cascade-registry'] || {};
    const k7 = (f.registryMap || {})['F2.13'] || {};
    const bad = !((root.rooms || []).includes('cascade-registry-benefits')) ||
      !((root.rooms || []).includes('cascade-registry-capabilities')) ||
      !((root.rooms || []).includes('registry-room-capability-k7')) ||
      !(root.visibleCells < root.totalCells) || !(root.visibleCells <= 30) ||
      !((k7.rooms || []).includes('registry-room-capability-k7')) || !(k7.visibleCells > root.visibleCells);
    return conde([when(bad), eq(q, { root, k7 })]);
  }),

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

  'clicking a link lands on what it names': Rel((q, f) => conde(...f.clicks.map(c =>
    [groundNot(eq(c.clicked, true), eq(c.landed, c.href), eq(c.targetShown, true)), eq(q, { from: c.from, kind: c.kind, href: c.href, landed: c.landed })]))),

  'back: the browser\'s back button returns to where you came from': Rel((q, f) => conde(...f.clicks.map(c =>
    [groundNot(eq(c.backTo, c.from), same(c.backCards, f.model.cards.some(x => x.id === c.from) ? [c.from] : [])), eq(q, { from: c.from, href: c.href, back: c.backTo })]))),

  'each Hazel room states the inference a reader can make': Rel((q, f) => conde(...f.model.cards
    .filter(c => c.kind === 'hazel-room').flatMap(c => [
      ...READER_FIELDS.map(field => [when(!(c.reader && c.reader[field] && c.reader[field].trim())),
        eq(q, { card: c.id, reason: `missing ${field}` })]),
      [when(/\.hz$/i.test(c.title)), eq(q, { card: c.id, reason: 'the filename is still the reader-facing title' })],
      [when(!/^(Not complete:|Named completion results? (?:is|are) true|No named completion result could be evaluated statically)/.test((c.reader || {}).current || '')),
        eq(q, { card: c.id, reason: 'the current reading does not state what the evidence permits' })],
      [when((c.looseGaps || []).length > 0), eq(q, { card: c.id, reason: 'an untyped gap remains', gaps: c.looseGaps || [] })],
      ...(c.holes || []).flatMap((h, i) => ['want', 'have', 'discharge'].map(field =>
        [when(!(h[field] || '').trim()), eq(q, { card: c.id, hole: i, reason: `missing ${field}` })]))
    ]))),

  'each Hazel room leaves enough screen for reading': Rel((q, f) => conde(...f.model.cards
    .filter(c => c.kind === 'hazel-room').map(c => {
      const v = f.views.find(x => x.view === c.id), l = v && v.layout;
      const m = (f.mobileViews || []).find(x => x.view === c.id), ml = m && m.layout;
      const bad = !l || l.horizontalOverflow > 0 || l.cardWidth < l.viewportWidth * 0.58 || l.mapWidth > l.viewportWidth * 0.28 ||
                  !ml || ml.horizontalOverflow > 0 || ml.mapWidth !== 0 || ml.cardWidth > ml.viewportWidth;
      return [when(bad), eq(q, { card: c.id, desktop: l || null, mobile: ml || null })];
    }))),

  'the collaboration demo preserves filters, causal order, join, counts and standing': Rel((q, f) => {
    const d=f.collaborationDemo||{}, s=d.stories||{}, bad=[];
    if(!d.present) bad.push('demo missing');
    for(const [name,n] of [['dallas',5],['santa',8],['both',13]]) {
      const x=s[name]; if(!x){bad.push(name+' filter missing');continue;}
      if(x.initial.visible.length) bad.push(name+' does not start empty');
      if(x.steps.length!==n || x.steps.some((v,i)=>v.visible.length!==i+1)) bad.push(name+' step order/count broken');
    }
    if(s.both && !s.both.steps[s.both.steps.length-1].join) bad.push('both join hidden');
    const last=s.both&&s.both.steps[s.both.steps.length-1];
    if(!last || JSON.stringify(last.sourceCounts)!==JSON.stringify(['4','1','6','2'])) bad.push('source counts changed');
    if(!last || last.prospective.length!==3 || last.prospective.some(x=>!x.includes('prospective — not accomplished'))) bad.push('prospective standing lost');
    return conde(...(bad.length?bad:['']).map(x=>[when(Boolean(x)),eq(q,{reason:x})]));
  }),

  'the fitted double square keeps theory, data, reading and action visible': Rel((q, f) => {
    const d=f.cascadeFit||{}, expected=['THEORY','REALITY-DATA','READING','FITTED RESULT','IF','HOWEVER','BECAUSE','THEN'];
    const bad=!d.present||!d.visible||d.transformations!==8||d.rows!==8||d.theoryCount<2||d.events<1||
      JSON.stringify(d.corners)!==JSON.stringify(expected)||d.fitBottom>d.actTop+10||d.horizontalOverflow>0;
    return conde([when(bad),eq(q,{doubleSquare:d})]);
  }),

  'the pattern overview is a small linked cascade rather than one enlarged pattern': Rel((q, f) => {
    const d=f.cascadeOverview||{};
    const bad=!d.present||!d.visible||d.nodes!==7||d.edges!==10||new Set(d.relations||[]).size<7||
      (d.fits||[]).filter(x=>x.standing==='unmapped'&&x.target===null).length!==1||
      (d.fits||[]).some(x=>x.standing!=='unmapped'&&(!x.target||x.target==='#'))||d.pageOverflow>0;
    return conde([when(bad),eq(q,{cascadeOverview:d})]);
  }),

  'declared pattern fits highlight existing interface elements': Rel((q, f) => {
    const fits=f.cascadeUiFits||[], mapped=fits.filter(x=>x.standing!=='unmapped'), unmapped=fits.filter(x=>x.standing==='unmapped');
    const bad=fits.length!==7||unmapped.length!==1||unmapped[0].target!==null||
      mapped.some(x=>!x.exists||!x.visible||x.outline<3);
    return conde([when(bad),eq(q,{cascadeUiFits:fits})]);
  }),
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
  const long = facts.views.filter(v => v.cards.length === 0 && v.pageHeight > SCREEN).map(v => ({ view: v.view || 'the opening view', height: v.pageHeight }));
  return { ok: checks.every(c => c.ok), checks, taller_than_a_screen: tall(facts), views_taller_than_a_screen: long, screen: SCREEN,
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
