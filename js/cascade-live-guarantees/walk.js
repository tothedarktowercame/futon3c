'use strict';
// Walk the page in a real browser and write down what a reader would see. No judging here:
// guarantees.js decides from these facts. Usage: node walk.js <url-or-file> > facts.json
const { chromium } = require('playwright-core');
const path = require('node:path');

const SEE = () => {
  const shown = el => el.getClientRects().length > 0;
  const ids = sel => [...document.querySelectorAll(sel)].filter(shown).map(el => el.id);
  const hash = decodeURIComponent(location.hash.slice(1));
  const target = hash ? document.getElementById(hash) : null;
  const card = [...document.querySelectorAll('article.card')].filter(shown);
  const map = document.getElementById('map');
  const box = card.length === 1 ? card[0].getBoundingClientRect() : null;
  return {
    view: hash,
    cards: card.map(el => el.id),
    sections: ids('main section'),
    tabs: [...document.querySelectorAll('nav a')].filter(a => Number(getComputedStyle(a).fontWeight) >= 600).map(a => a.getAttribute('href').slice(1)),
    tops: [...document.querySelectorAll('section .top')].filter(shown).map(el => el.parentElement.id),
    targetShown: target ? shown(target) : null,
    // a <details> has a box even when shut (its summary), so being shown is not being open
    targetOpen: target && target.tagName === 'DETAILS' ? target.open : null,
    pageHeight: document.scrollingElement.scrollHeight,
    links: [...new Set([...document.querySelectorAll('main section a[href^="#"]')].filter(shown).map(a => a.getAttribute('href').slice(1)))],
    height: card.length === 1 ? Math.round(card[0].getBoundingClientRect().height) : null,
    layout: box ? { cardWidth: Math.round(box.width), mapWidth: map && shown(map) ? Math.round(map.getBoundingClientRect().width) : 0,
                    viewportWidth: innerWidth, horizontalOverflow: document.scrollingElement.scrollWidth - innerWidth } : null,
  };
};

async function walk(url) {
  const browser = await chromium.launch();
  try {
    const page = await browser.newPage({ viewport: { width: 1366, height: 768 } });
    const errors = [];
    page.on('pageerror', e => errors.push(String(e)));
    await page.goto(url);
    const model = await page.evaluate(() => ({
      cards: [...document.querySelectorAll('article.card')].map(a => ({
        id: a.id, tab: a.closest('section').id,
        kind: a.querySelector('.tag')?.textContent.trim() || '',
        title: a.querySelector('h3')?.childNodes[0]?.textContent.trim() || '',
        reader: Object.fromEntries([...a.querySelectorAll('[data-reader-field]')].map(x =>
          [x.dataset.readerField, x.querySelector('dd')?.textContent.trim() || ''])),
        holes: [...a.querySelectorAll('[data-typed-hole]')].map(h => Object.fromEntries(
          [...h.querySelectorAll('[data-hole-field]')].map(x => [x.dataset.holeField, x.querySelector('dd')?.textContent.trim() || '']))),
        looseGaps: [...a.querySelectorAll(':scope > .gapmark')].map(x => x.textContent.trim()),
        up: (a.querySelector('a.up') || { getAttribute: () => '#' }).getAttribute('href').slice(1),
        down: [...a.querySelectorAll('.contains a')].map(x => x.getAttribute('href').slice(1)),
      })),
      sections: [...document.querySelectorAll('main section')].map(s => s.id),
      addressAliases: [...document.querySelectorAll('.address-alias[id]')].map(a => ({
        alias: a.id, card: a.closest('article.card')?.id || null
      })),
      build: (document.getElementById('page-promises') || { getAttribute: () => null }).getAttribute('data-build'),
      targets: [...new Set([...document.querySelectorAll('main section a[href^="#"]')].map(a => a.getAttribute('href').slice(1)))],
      tabOf: Object.fromEntries([...document.querySelectorAll('main section [id]')].map(el => [el.id, el.closest('section').id])),
    }));
    const go = async v => { await page.evaluate(h => { location.hash = h; }, v); await page.waitForTimeout(15); };
    const views = [await page.evaluate(SEE)];
    for (const v of [...new Set([...model.sections, ...model.targets, ...model.cards.map(c => c.id)])]) {
      await go(v);
      views.push(await page.evaluate(SEE));
    }
    const addressAliases = [];
    for (const alias of model.addressAliases) {
      await go(alias.alias);
      const seen = await page.evaluate(SEE);
      addressAliases.push({ ...alias, targetShown: seen.targetShown, cards: seen.cards });
    }
    const registryMap = {};
    for (const target of ['cascade-registry', 'F2.13']) {
      await go(target);
      registryMap[target] = await page.evaluate(() => {
        const shown = el => el.getClientRects().length > 0;
        const map = document.getElementById('map');
        const branches = [...map.querySelectorAll('.registry-branch')];
        const branchCells = branches.flatMap(r => [...r.querySelectorAll(':scope > .mcells > .mc')]);
        return {
          rooms: branches.filter(shown).map(r => r.querySelector('.mr')?.getAttribute('href')?.slice(1)),
          visibleCells: branchCells.filter(shown).length,
          totalCells: branchCells.length,
        };
      });
    }
    // Real clicks, each followed by the browser's back button: every card's Up link and every
    // link down; and the three tab links, from the opening view.
    const clicks = [];
    const press = async (from, kind, link) => {
      const href = (await link.getAttribute('href')).slice(1);
      let clicked = true;
      try { await link.click({ timeout: 2000 }); } catch (e) { clicked = false; }
      await page.waitForTimeout(15);
      const after = await page.evaluate(SEE);
      await page.goBack(); await page.waitForTimeout(15);
      const back = await page.evaluate(SEE);
      clicks.push({ from, kind, href, clicked, landed: after.view, targetShown: after.targetShown,
                    backTo: back.view, backCards: back.cards });
    };
    for (const c of model.cards) {
      for (const [kind, sel] of [['up', 'a.up'], ['down', '.contains a']]) {
        await go(c.id);
        const links = page.locator(`article[id="${c.id}"] ${sel}`);
        for (let k = 0; k < await links.count(); k++) { await go(c.id); await press(c.id, kind, links.nth(k)); }
      }
    }
    // The tab links are clicked from a card, so that each click changes the address (a click on
    // the tab already shown adds nothing to the browser's history, and back would then go further).
    const start = model.cards[0].id;
    const tabs = page.locator('nav a');
    for (let k = 0; k < await tabs.count(); k++) { await go(start); await press(start, 'tab', tabs.nth(k)); }
    // Exercise the reciprocal-capacity demo as a reader: filters start empty, Step preserves
    // source order, Both eventually exposes the checked join, and labels retain edge standing.
    await go('pbloom-collaboration-exhibit');
    const collaborationDemo = await page.evaluate(async () => {
      const root = document.getElementById('capacity-herd'); if (!root) return { present:false };
      const snap = () => ({
        visible:[...root.querySelectorAll('.herd-edge')].filter(e => e.getClientRects().length > 0).map(e => `${e.dataset.story}:${e.dataset.step}:${e.dataset.status}`),
        join:!document.getElementById('herd-join').hidden,
        summary:root.querySelector('.herd-summary').textContent,
        sourceCounts:[root.dataset.dallasRealised,root.dataset.dallasProspective,root.dataset.santaRealised,root.dataset.santaProspective],
        prospective:[...root.querySelectorAll('.herd-edge.prospective')].map(e => e.textContent)
      });
      const out={present:true, stories:{}};
      for (const story of ['dallas','santa','both']) {
        root.querySelector(`[data-herd-story="${story}"]`).click(); out.stories[story]={initial:snap(),steps:[]};
        const n=story==='dallas'?5:story==='santa'?8:13;
        for(let i=0;i<n;i++){ document.getElementById('herd-step').click(); out.stories[story].steps.push(snap()); }
      }
      return out;
    });
    await go('');
    const cascadeFit = await page.evaluate(() => {
      const root=document.getElementById('cascade-pattern-fit');
      if(!root) return {present:false};
      const shown=el=>el.getClientRects().length>0, fit=root.querySelector('.fit-square'), act=root.querySelector('.act-square');
      const fb=fit.getBoundingClientRect(), ab=act.getBoundingClientRect();
      return {present:true,visible:shown(root),theoryCount:Number(root.dataset.theoryCount),
        transformations:Number(root.dataset.transformationCount),events:Number(root.dataset.registryEvents),
        rows:root.querySelectorAll('.fit-rows li').length,
        corners:[...root.querySelectorAll('.square-corners b')].map(x=>x.textContent.trim()),
        fitBottom:Math.round(fb.bottom),actTop:Math.round(ab.top),
        horizontalOverflow:document.scrollingElement.scrollWidth-innerWidth};
    });
    const cascadeOverview = await page.evaluate(() => {
      const root=document.getElementById('cascade-pattern-overview');
      if(!root) return {present:false};
      const shown=el=>el.getClientRects().length>0;
      return {present:true,visible:shown(root),nodes:root.querySelectorAll('.cascade-node').length,
        edges:root.querySelectorAll('.cascade-edge').length,
        fits:[...root.querySelectorAll('.cascade-node')].map(x=>({pattern:x.dataset.patternId,
          target:x.getAttribute('href'),relation:x.dataset.uiRelation,standing:x.dataset.uiStanding})),
        relations:[...root.querySelectorAll('.cascade-edge')].map(x=>x.dataset.relation),
        internalOverflow:root.querySelector('.cascade-overview-plot').scrollWidth-root.querySelector('.cascade-overview-plot').clientWidth,
        pageOverflow:document.scrollingElement.scrollWidth-innerWidth};
    });
    const cascadeUiFits=[];
    for(const fit of cascadeOverview.fits||[]){
      if(!fit.target){cascadeUiFits.push({...fit,visible:null,outline:null});continue;}
      await go(fit.target.slice(1));
      cascadeUiFits.push({...fit,...await page.evaluate(id=>{const el=document.getElementById(id),s=el&&getComputedStyle(el);
        return {exists:!!el,visible:!!(el&&el.getClientRects().length),outline:s?parseFloat(s.outlineWidth)||0:0};},fit.target.slice(1))});
    }
    await go('cascade-live');
    // Narrow-screen legibility is a separate layout contract: the map must leave and evidence
    // identifiers must wrap rather than making the whole document scroll sideways.
    await page.setViewportSize({ width: 390, height: 844 });
    const mobileViews = [];
    for (const c of model.cards.filter(c => c.kind === 'hazel-room')) {
      await go(c.id);
      mobileViews.push(await page.evaluate(SEE));
    }
    return { url: path.basename(url), walked_epoch: Math.floor(Date.now() / 1000), viewport: [1366, 768],
             model, views, mobileViews, clicks, errors, collaborationDemo, cascadeFit, cascadeOverview, cascadeUiFits, addressAliases, registryMap };
  } finally { await browser.close(); }
}

module.exports = { walk };
if (require.main === module) {
  const arg = process.argv[2];
  walk(/^[a-z]+:/.test(arg) ? arg : 'file://' + path.resolve(arg))
    .then(f => process.stdout.write(JSON.stringify(f)))
    .catch(e => { console.error(e); process.exit(2); });
}
