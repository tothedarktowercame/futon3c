'use strict';
// Each guarantee is given the bad case it is named for and must refuse it; the untouched facts
// must pass. The facts are a small hand-made page (two tabs, three cards), so the tests need no
// browser. A guarantee that passes its own bad case is checking nothing.
const test = require('node:test');
const assert = require('node:assert');
const { judge } = require('./guarantees.js');

function good() {
  const view = (v, cards, tab, links, top) => ({ view: v, cards, sections: [tab], tabs: [tab], tops: top ? [tab] : [],
    targetShown: v === '' ? null : true, targetOpen: null, pageHeight: 500, links, height: cards.length ? 300 : null,
    layout: cards.length ? {cardWidth:850,mapWidth:300,viewportWidth:1366,horizontalOverflow:0} : null });
  return {
    walked_epoch: 1, errors: [],
    addressAliases: [{alias:'F2.13',card:'leaf',targetShown:true,cards:['leaf']}],
    registryMap: {
      'cascade-registry': {rooms:['cascade-registry-benefits','cascade-registry-capabilities','registry-room-capability-k7'],visibleCells:12,totalCells:456},
      'F2.13': {rooms:['cascade-registry-benefits','cascade-registry-capabilities','registry-room-capability-k7'],visibleCells:31,totalCells:456}},
    collaborationDemo: {present:true, stories:{
      dallas:{initial:{visible:[]},steps:Array.from({length:5},(_,i)=>({visible:Array(i+1).fill('d'),join:false,sourceCounts:['4','1','6','2'],prospective:[]}))},
      santa:{initial:{visible:[]},steps:Array.from({length:8},(_,i)=>({visible:Array(i+1).fill('s'),join:false,sourceCounts:['4','1','6','2'],prospective:[]}))},
      both:{initial:{visible:[]},steps:Array.from({length:13},(_,i)=>({visible:Array(i+1).fill('b'),join:i===12,sourceCounts:['4','1','6','2'],prospective:i===12?['prospective — not accomplished','prospective — not accomplished','prospective — not accomplished']:[]}))}}},
    cascadeFit:{present:true,visible:true,theoryCount:7,transformations:8,events:456,rows:8,
      corners:['THEORY','REALITY-DATA','READING','FITTED RESULT','IF','HOWEVER','BECAUSE','THEN'],fitBottom:400,actTop:395,horizontalOverflow:0},
    cascadeOverview:{present:true,visible:true,nodes:7,edges:10,
      fits:[{standing:'direct',target:'#map'},{standing:'direct',target:'#map-key'},{standing:'tentative',target:'#cascade-demo-admission'},{standing:'unmapped',target:null},{standing:'direct',target:'#page-promises'},{standing:'direct',target:'#step-SELECT'},{standing:'partial',target:'#pbloom-collaboration-exhibit'}],
      relations:['establishes-circulation-through','bounds-autonomy-through','keeps-gaps-visible-through','supplies-review-record','records-hold-and-resume','supplies-current-record','requires-source-backed-verdict','supplies-current-gaps','constrains-causal-claims','is-partially-interpreted-by'],
      internalOverflow:0,pageOverflow:0},
    cascadeUiFits:[{standing:'direct',target:'#map',exists:true,visible:true,outline:4},{standing:'direct',target:'#map-key',exists:true,visible:true,outline:4},{standing:'tentative',target:'#cascade-demo-admission',exists:true,visible:true,outline:4},{standing:'unmapped',target:null,visible:null,outline:null},{standing:'direct',target:'#page-promises',exists:true,visible:true,outline:4},{standing:'direct',target:'#step-SELECT',exists:true,visible:true,outline:4},{standing:'partial',target:'#pbloom-collaboration-exhibit',exists:true,visible:true,outline:4}],
    model: { build: '1', sections: ['p-a', 'p-b'], targets: ['root', 'leaf', 'other', 'p-a', 'p-b'], tabOf: { root: 'p-a', leaf: 'p-a', other: 'p-b' },
      cards: [{ id: 'root', tab: 'p-a', up: 'p-a', down: ['leaf'], kind:'', title:'Root', reader:{} },
              { id: 'leaf', tab: 'p-a', up: 'root', down: [], kind:'hazel-room', title:'Cascade scoring',
                reader:{question:'Does it?',significance:'It selects work.',completion:'All predicates are true.',current:'Not complete: record is still false.',source:'wm-cascade.hz'},
                holes:[{want:'Checked status.',have:'Tracked source.',discharge:'Append passing record.'}],looseGaps:[] },
              { id: 'other', tab: 'p-b', up: 'p-b', down: [], kind:'', title:'Other', reader:{} }] },
    views: [view('', [], 'p-futon', ['root'], true), view('p-a', [], 'p-a', ['root'], true), view('p-b', [], 'p-b', ['other'], true),
            view('root', ['root'], 'p-a', ['p-a', 'leaf'], false), view('leaf', ['leaf'], 'p-a', ['root'], false),
            view('other', ['other'], 'p-b', ['p-b'], false)],
    mobileViews: [{view:'leaf',layout:{cardWidth:352,mapWidth:0,viewportWidth:390,horizontalOverflow:0}}],
    clicks: [['leaf', 'up', 'root'], ['root', 'up', 'p-a'], ['other', 'up', 'p-b'], ['root', 'down', 'leaf'], ['root', 'tab', 'p-a'], ['root', 'tab', 'p-b']]
      .map(([from, kind, href]) => ({ from, kind, href, clicked: true, landed: href, targetShown: true, backTo: from, backCards: [from] })),
  };
}
const failing = facts => judge(facts).checks.filter(c => !c.ok).map(c => c.guarantee);
const edit = fn => { const f = good(); fn(f); return f; };
const view = (f, v) => f.views.find(x => x.view === v);

test('the untouched facts pass every guarantee', () => {
  // the default view is FUTON's on the real page; here the first tab stands in for it
  const f = edit(f => { f.model.sections = ['p-futon', 'p-b']; for (const v of f.views) { if (v.sections[0] === 'p-a') { v.sections = ['p-futon']; v.tabs = ['p-futon']; } if (v.view === 'p-a') v.view = 'p-futon'; v.links = v.links.map(l => l === 'p-a' ? 'p-futon' : l); }
    for (const c of f.model.cards) { if (c.tab === 'p-a') c.tab = 'p-futon'; if (c.up === 'p-a') c.up = 'p-futon'; }
    f.model.targets = f.model.targets.map(t => t === 'p-a' ? 'p-futon' : t); for (const k of f.clicks) for (const key of ['from', 'href', 'landed', 'backTo']) if (k[key] === 'p-a') k[key] = 'p-futon'; f.model.tabOf = { root: 'p-futon', leaf: 'p-futon', other: 'p-b' }; });
  assert.deepStrictEqual(failing(f), []);
});

const BAD = [
  ['an empty walk', f => { f.views = []; f.clicks = []; }, 'the walk saw the page'],
  ['a script error on the page', f => { f.errors.push('ReferenceError'); }, 'the walk saw the page'],
  ['two cards shown at once', f => { view(f, 'leaf').cards = ['leaf', 'root']; }, 'at most 1 card is shown at a time'],
  ['a link whose target stays hidden', f => { view(f, 'leaf').targetShown = false; }, 'what a link points at is what is shown'],
  ['a link that shows a different card', f => { view(f, 'leaf').cards = ['root']; }, 'what a link points at is what is shown'],
  ['a spatial address alias that shows the wrong card', f => { f.addressAliases[0].cards = ['root']; }, 'every spatial address alias shows its addressed card'],
  ['a registry map that flattens every event into one room', f => { f.registryMap['cascade-registry'].visibleCells = 456; }, 'the registry map follows its B and K room hierarchy'],
  ['a card shown under the wrong tab', f => { view(f, 'other').tabs = ['p-a']; }, 'one tab is shown, and it is the tab the target is in'],
  ['two tabs shown at once', f => { view(f, 'other').sections = ['p-a', 'p-b']; }, 'one tab is shown, and it is the tab the target is in'],
  ['a card whose Up link is hidden', f => { view(f, 'leaf').links = []; }, 'up: every card shows a link to its parent, and going up always ends at a tab'],
  ['Up links that go round in a circle', f => { f.model.cards[0].up = 'leaf'; view(f, 'root').links = ['leaf']; }, 'up: every card shows a link to its parent, and going up always ends at a tab'],
  ['going up ends on another tab', f => { f.model.cards[0].up = 'p-b'; view(f, 'root').links = ['p-b', 'leaf']; }, 'up: every card shows a link to its parent, and going up always ends at a tab'],
  ['a link down that is not shown', f => { view(f, 'root').links = ['p-a']; }, 'down: every card shows links to what is inside it, and every card is reached from a tab by shown links'],
  ['a card nothing shown leads to', f => { view(f, 'p-b').links = []; view(f, '').links = ['root']; }, 'down: every card shows links to what is inside it, and every card is reached from a tab by shown links'],
  ['a click that lands somewhere else', f => { f.clicks[0].landed = 'other'; }, 'clicking a link lands on what it names'],
  ['a link that cannot be clicked', f => { f.clicks[0].clicked = false; }, 'clicking a link lands on what it names'],
  ['back that does not return', f => { f.clicks[0].backTo = 'root'; }, "back: the browser's back button returns to where you came from"],
  ['a card the walk never viewed', f => { f.views = f.views.filter(v => v.view !== 'leaf'); }, 'the walk saw the page'],
  ['a link down the walk never clicked', f => { f.clicks = f.clicks.filter(k => k.kind !== 'down'); }, 'the walk saw the page'],
  ['a tab link the walk never clicked', f => { f.clicks = f.clicks.filter(k => k.href !== 'p-b' || k.kind !== 'tab'); }, 'the walk saw the page'],
  ['a fold-out that stays shut when linked to', f => { view(f, 'leaf').targetOpen = false; }, 'what a link points at is what is shown'],
  ['a Hazel room without a completion criterion', f => { f.model.cards[1].reader.completion=''; }, 'each Hazel room states the inference a reader can make'],
  ['a Hazel room with a vague current reading', f => { f.model.cards[1].reader.current='The source exists.'; }, 'each Hazel room states the inference a reader can make'],
  ['a Hazel room presented as a filename', f => { f.model.cards[1].title='wm-cascade.hz'; }, 'each Hazel room states the inference a reader can make'],
  ['a Hazel room with an untyped gap', f => { f.model.cards[1].looseGaps=['[gap: unclear]']; }, 'each Hazel room states the inference a reader can make'],
  ['a Hazel room hole without a discharge condition', f => { f.model.cards[1].holes[0].discharge=''; }, 'each Hazel room states the inference a reader can make'],
  ['a Hazel room crowded by the map', f => { view(f, 'leaf').layout.mapWidth=500; }, 'each Hazel room leaves enough screen for reading'],
  ['a Hazel room with horizontal overflow', f => { view(f, 'leaf').layout.horizontalOverflow=10; }, 'each Hazel room leaves enough screen for reading'],
  ['a Hazel room overflowing on a phone', f => { f.mobileViews[0].layout.horizontalOverflow=111; }, 'each Hazel room leaves enough screen for reading'],
  ['a collaboration story filter that leaks an edge', f => { f.collaborationDemo.stories.dallas.initial.visible=['santa:1']; }, 'the collaboration demo preserves filters, causal order, join, counts and standing'],
  ['collaboration steps revealed out of order', f => { f.collaborationDemo.stories.dallas.steps[2].visible=[]; }, 'the collaboration demo preserves filters, causal order, join, counts and standing'],
  ['the Both join stays hidden', f => { f.collaborationDemo.stories.both.steps[12].join=false; }, 'the collaboration demo preserves filters, causal order, join, counts and standing'],
  ['collaboration source counts drift', f => { f.collaborationDemo.stories.both.steps[12].sourceCounts=['9','0','9','0']; }, 'the collaboration demo preserves filters, causal order, join, counts and standing'],
  ['prospective edges look accomplished', f => { f.collaborationDemo.stories.both.steps[12].prospective[0]='accomplished'; }, 'the collaboration demo preserves filters, causal order, join, counts and standing'],
  ['a fitted double square whose front obscures the rear', f => { f.cascadeFit.actTop=300; }, 'the fitted double square keeps theory, data, reading and action visible'],
  ['a fitted double square missing a declared transformation', f => { f.cascadeFit.transformations=7; }, 'the fitted double square keeps theory, data, reading and action visible'],
  ['a pattern overview reduced to one enlarged node', f => { f.cascadeOverview.nodes=1; }, 'the pattern overview is a small linked cascade rather than one enlarged pattern'],
  ['an untyped pattern overview relation', f => { f.cascadeOverview.relations=Array(10).fill('related'); }, 'the pattern overview is a small linked cascade rather than one enlarged pattern'],
  ['a declared pattern fit whose target does not highlight', f => { f.cascadeUiFits[0].outline=0; }, 'declared pattern fits highlight existing interface elements'],
  ['an unmapped pattern quietly linked somewhere convenient', f => { f.cascadeUiFits[3].target='#gap-index'; }, 'declared pattern fits highlight existing interface elements'],
];
for (const [what, damage, guarantee] of BAD) {
  test(`refused: ${what}`, () => assert.ok(failing(edit(damage)).includes(guarantee), `${guarantee} passed a page with ${what}`));
}
