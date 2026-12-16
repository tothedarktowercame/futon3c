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
      visible: [...document.querySelectorAll('.herd-edge')].filter(e => e.getClientRects().length > 0).length,
      prospective: document.querySelectorAll('.herd-edge.prospective').length,
      labelled: [...document.querySelectorAll('.herd-edge.prospective')].every(e => e.textContent.includes('prospective — not accomplished'))
    }));
    if (JSON.stringify(staticState) !== JSON.stringify({edges:12,visible:12,prospective:3,labelled:true}))
      throw new Error('all-hidden or incomplete no-JS state: ' + JSON.stringify(staticState));
    const page = await browser.newPage(); await page.goto(url);
    const result = await page.evaluate(async () => {
      const root=document.getElementById('capacity-herd');
      const shown=()=>[...root.querySelectorAll('.herd-edge')].filter(e=>e.getClientRects().length>0).length;
      const joinShown=()=>document.getElementById('herd-join').getClientRects().length>0;
      const play=async(story,n)=>{
        root.querySelector(`[data-herd-story="${story}"]`).click();
        const seq=[shown()], joins=[joinShown()]; document.getElementById('herd-play').click();
        const end=Date.now()+n*600+1000;
        while(Date.now()<end && seq[seq.length-1]<n){await new Promise(r=>setTimeout(r,40));const v=shown();if(v!==seq[seq.length-1]){seq.push(v);joins.push(joinShown());}}
        return {seq,joins};
      };
      return {initial:shown(),dallas:await play('dallas',5),santa:await play('santa',7),both:await play('both',12)};
    });
    const range=n=>Array.from({length:n+1},(_,i)=>i);
    const good = result.initial===12 && JSON.stringify(result.dallas.seq)===JSON.stringify(range(5)) &&
      JSON.stringify(result.santa.seq)===JSON.stringify(range(7)) && JSON.stringify(result.both.seq)===JSON.stringify(range(12)) &&
      result.both.joins.slice(0,-1).every(x=>!x) && result.both.joins[result.both.joins.length-1]===true;
    if (!good)
      throw new Error('enhanced interaction failed: '+JSON.stringify(result));
    console.log(JSON.stringify({ok:true,static:staticState,enhanced:result}));
  } finally { await browser.close(); }
}
main(process.argv[2]).catch(e=>{console.error(e.message);process.exit(1)});
