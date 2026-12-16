'use strict';
const { chromium } = require('playwright-core');
const path = require('node:path');

async function main(file) {
  const url = /^[a-z]+:/.test(file) ? file : 'file://' + path.resolve(file);
  const browser = await chromium.launch();
  try {
    const plain = await browser.newPage({ javaScriptEnabled: false });
    await plain.goto(url);
    const staticState = await plain.evaluate(() => ({
      edges: document.querySelectorAll('.herd-edge').length,
      visible: [...document.querySelectorAll('.herd-edge')].filter(e => !e.hidden).length,
      prospective: document.querySelectorAll('.herd-edge.prospective').length,
      labelled: [...document.querySelectorAll('.herd-edge.prospective')].every(e => e.textContent.includes('prospective — not accomplished'))
    }));
    if (JSON.stringify(staticState) !== JSON.stringify({edges:12,visible:12,prospective:3,labelled:true}))
      throw new Error('all-hidden or incomplete no-JS state: ' + JSON.stringify(staticState));
    const page = await browser.newPage(); await page.goto(url);
    const result = await page.evaluate(() => {
      const root=document.getElementById('capacity-herd'), shown=()=>[...root.querySelectorAll('.herd-edge')].filter(e=>!e.hidden);
      const out={initial:shown().length};
      root.querySelector('[data-herd-story="dallas"]').click(); out.dallas0=shown().length;
      for(let i=0;i<5;i++) document.getElementById('herd-step').click(); out.dallas5=shown().length;
      root.querySelector('[data-herd-story="santa"]').click(); for(let i=0;i<7;i++) document.getElementById('herd-step').click(); out.santa7=shown().length;
      root.querySelector('[data-herd-story="both"]').click(); for(let i=0;i<12;i++) document.getElementById('herd-step').click();
      out.both12=shown().length; out.join=!document.getElementById('herd-join').hidden;
      return out;
    });
    if (JSON.stringify(result)!==JSON.stringify({initial:12,dallas0:0,dallas5:5,santa7:7,both12:12,join:true}))
      throw new Error('enhanced interaction failed: '+JSON.stringify(result));
    console.log(JSON.stringify({ok:true,static:staticState,enhanced:result}));
  } finally { await browser.close(); }
}
main(process.argv[2]).catch(e=>{console.error(e.message);process.exit(1)});
