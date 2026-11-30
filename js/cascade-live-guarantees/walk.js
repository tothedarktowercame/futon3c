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
  return {
    view: hash,
    cards: card.map(el => el.id),
    sections: ids('main section'),
    tabs: [...document.querySelectorAll('nav a')].filter(a => Number(getComputedStyle(a).fontWeight) >= 600).map(a => a.getAttribute('href').slice(1)),
    tops: [...document.querySelectorAll('section .top')].filter(shown).map(el => el.parentElement.id),
    targetShown: target ? shown(target) : null,
    links: [...new Set([...document.querySelectorAll('main section a[href^="#"]')].filter(shown).map(a => a.getAttribute('href').slice(1)))],
    height: card.length === 1 ? Math.round(card[0].getBoundingClientRect().height) : null,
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
        up: (a.querySelector('a.up') || { getAttribute: () => '#' }).getAttribute('href').slice(1),
        down: [...a.querySelectorAll('.contains a')].map(x => x.getAttribute('href').slice(1)),
      })),
      sections: [...document.querySelectorAll('main section')].map(s => s.id),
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
    // Real clicks: every card's Up link and first link down; then the browser's back button.
    const clicks = [];
    for (const c of model.cards) {
      for (const [kind, sel] of [['up', 'a.up'], ['down', '.contains a']]) {
        await go(c.id);
        const link = page.locator(`article[id="${c.id}"] ${sel}`).first();
        if (!(await link.count())) continue;
        const href = (await link.getAttribute('href')).slice(1);
        let clicked = true;
        try { await link.click({ timeout: 2000 }); } catch (e) { clicked = false; }
        await page.waitForTimeout(15);
        const after = await page.evaluate(SEE);
        await page.goBack(); await page.waitForTimeout(15);
        const back = await page.evaluate(SEE);
        clicks.push({ from: c.id, kind, href, clicked, landed: after.view, targetShown: after.targetShown,
                      backTo: back.view, backCards: back.cards });
      }
    }
    return { url: path.basename(url), walked_epoch: Math.floor(Date.now() / 1000), viewport: [1366, 768],
             model, views, clicks, errors };
  } finally { await browser.close(); }
}

module.exports = { walk };
if (require.main === module) {
  const arg = process.argv[2];
  walk(/^[a-z]+:/.test(arg) ? arg : 'file://' + path.resolve(arg))
    .then(f => process.stdout.write(JSON.stringify(f)))
    .catch(e => { console.error(e); process.exit(2); });
}
