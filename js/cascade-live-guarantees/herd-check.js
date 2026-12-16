'use strict';
const { chromium } = require('playwright-core');
const path = require('node:path');
async function main(file) {
  const url=/^[a-z]+:/.test(file)?file:'file://'+path.resolve(file), browser=await chromium.launch();
  try {
    const inspect=async js=>{const p=await browser.newPage({javaScriptEnabled:js});await p.goto(url);return p.evaluate(()=>{
      const shown=e=>e.getClientRects().length>0, edges=[...document.querySelectorAll('.causal')];
      return {svg:shown(document.querySelector('.capacity-figure')),edges:edges.filter(shown).length,
        realised:document.querySelectorAll('.causal.realised').length,prospective:document.querySelectorAll('.causal.prospective').length,
        panels:document.querySelectorAll('.panel').length,continuity:shown(document.querySelector('.continuity')),triad:shown(document.querySelector('.remote-triad')),pairings:document.querySelectorAll('.pairing').length,convergence:shown(document.querySelector('.convergence')),
        labels:[...document.querySelectorAll('.event-label')].filter(shown).length,reportedEffect:shown(document.querySelector('.reported-effect')),effectBoundary:document.querySelector('.effect-label').textContent.includes('Joe report; confirmation pending'),
        boundary:document.body.textContent.includes('no width or colour represents benefit magnitude or probability')};});};
    const plain=await inspect(false), enhanced=await inspect(true);
    const expected={svg:true,edges:12,realised:9,prospective:3,panels:2,continuity:true,triad:true,pairings:3,convergence:true,labels:14,reportedEffect:true,effectBoundary:true,boundary:true};
    if(JSON.stringify(plain)!==JSON.stringify(expected))throw new Error('incomplete no-JS figure: '+JSON.stringify(plain));
    if(JSON.stringify(enhanced)!==JSON.stringify(expected))throw new Error('JS changed primary interpretation: '+JSON.stringify(enhanced));
    const p=await browser.newPage({viewport:{width:1440,height:900}});await p.goto(url);await p.screenshot({path:'/tmp/capacity-herd-review-1440.png',fullPage:true});
    const narrow=await browser.newPage({viewport:{width:700,height:768}});await narrow.goto(url);
    const legibility=await narrow.evaluate(()=>{const body=parseFloat(getComputedStyle(document.body).fontSize),label=parseFloat(getComputedStyle(document.querySelector('.event-label')).fontSize),note=parseFloat(getComputedStyle(document.querySelector('.panel-note')).fontSize),box=document.querySelector('.figure-scroll'),aff=document.querySelector('.scroll-affordance');return{body,label,note,ratio:label/body,scrollWidth:box.scrollWidth,clientWidth:box.clientWidth,overflows:box.scrollWidth>box.clientWidth,affordance:aff.getClientRects().length>0};});
    if(!(legibility.label>=12&&legibility.note>=12&&legibility.ratio>=0.75&&legibility.overflows&&legibility.affordance))throw new Error('narrow figure is complete but illegible: '+JSON.stringify(legibility));
    await narrow.screenshot({path:'/tmp/capacity-herd-review-narrow.png',fullPage:true});
    await p.click('#trace-paths');
    const trace=await p.evaluate(()=>({pressed:document.getElementById('trace-paths').getAttribute('aria-pressed'),tracing:document.querySelector('.capacity-figure').classList.contains('tracing'),edges:[...document.querySelectorAll('.causal')].filter(e=>e.getClientRects().length>0).length}));
    if(JSON.stringify(trace)!==JSON.stringify({pressed:'true',tracing:true,edges:12}))throw new Error('optional trace damaged figure: '+JSON.stringify(trace));
    console.log(JSON.stringify({ok:true,noJS:plain,JS:enhanced,narrowLegibility:legibility,trace,screenshots:['/tmp/capacity-herd-review-1440.png','/tmp/capacity-herd-review-narrow.png']}));
  } finally {await browser.close();}
}
main(process.argv[2]).catch(e=>{console.error(e.message);process.exit(1)});
