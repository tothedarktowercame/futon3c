'use strict';
const { chromium } = require('playwright-core');
const path = require('node:path');
async function main(file) {
  const url=/^[a-z]+:/.test(file)?file:'file://'+path.resolve(file), browser=await chromium.launch();
  try {
    const inspect=async js=>{const p=await browser.newPage({javaScriptEnabled:js});await p.goto(url);return p.evaluate(()=>{
      const shown=e=>e.getClientRects().length>0, edges=[...document.querySelectorAll('.causal')];
      const paid=[...document.querySelectorAll('.causal')].find(e=>e.querySelector('title')&&e.querySelector('title').textContent.includes('paid joint work'));
      return {svg:shown(document.querySelector('.capacity-figure')),edges:edges.filter(shown).length,
        realised:document.querySelectorAll('.causal.realised').length,prospective:document.querySelectorAll('.causal.prospective').length,
        panels:document.querySelectorAll('.panel').length,continuity:shown(document.querySelector('.continuity')),triad:shown(document.querySelector('.remote-triad')),pairings:document.querySelectorAll('.pairing').length,convergence:shown(document.querySelector('.convergence')),
        labels:[...document.querySelectorAll('.event-label')].filter(shown).length,reportedEffect:shown(document.querySelector('.reported-effect')),effectBoundary:document.querySelector('.effect-label').textContent.includes('confirmed in live call with Joe'),
        boundary:document.body.textContent.includes('no width or colour represents benefit magnitude or probability'),
        question:document.body.textContent.includes('How can we decide which available task is most likely to create benefit — and for whom?'),
        steps:document.querySelectorAll('.narrative-step[tabindex="0"]').length,apolloBranch:shown(document.querySelector('.apollo-branch')),
        apolloBoundary:document.body.textContent.includes('Apollo pairing, adoption, consent, the fee arrangement, quantified benefit, and results are prospective and not accomplished'),
        paidProspective:!!paid&&paid.classList.contains('prospective')&&paid.querySelector('title').textContent.includes('prospective — not accomplished'),
        murchBoundary:document.body.textContent.includes('Murch’s self-assessment is that working together pushed his ability up by 5 percent')&&!document.body.textContent.includes('reported by Joe · not independently measured'),
        motivation:document.body.textContent.includes('possibility of paid joint work helped motivate setting up the Santa Fe visit')&&shown(document.querySelector('.visit-motivation')),
        nextBoundary:document.body.textContent.includes('benefit ranking are not operational here')};});};
    const plain=await inspect(false), enhanced=await inspect(true);
    const expected={svg:true,edges:12,realised:9,prospective:3,panels:2,continuity:true,triad:true,pairings:3,convergence:true,labels:14,reportedEffect:true,effectBoundary:true,boundary:true,question:true,steps:4,apolloBranch:true,apolloBoundary:true,paidProspective:true,murchBoundary:true,motivation:true,nextBoundary:true};
    if(JSON.stringify(plain)!==JSON.stringify(expected))throw new Error('incomplete no-JS figure: '+JSON.stringify(plain));
    if(JSON.stringify(enhanced)!==JSON.stringify(expected))throw new Error('JS changed primary interpretation: '+JSON.stringify(enhanced));
    const p=await browser.newPage({viewport:{width:1920,height:1080}});await p.goto(url);
    const geometry=await p.evaluate(()=>{
      const rect=e=>{const r=e.getBoundingClientRect();return{x:r.x,y:r.y,width:r.width,height:r.height,bottom:r.bottom}},layout=document.querySelector('.essay-layout'),narrative=document.querySelector('.narrative'),figure=document.querySelector('.figure-column'),steps=[...document.querySelectorAll('.narrative-step')];
      const sr=steps.map(rect),nr=rect(narrative),fr=rect(figure),lr=rect(layout),sum=sr.reduce((n,r)=>n+r.height,0),gaps=sr.slice(1).map((r,i)=>r.y-sr[i].bottom);
      const selectors=['.lane-label','.panel-note','.event-label','.effect-label','.murch-label','.motivation-label','.continuity text','.convergence text','.apollo-label'];
      const fonts=Object.fromEntries(selectors.map(s=>[s,parseFloat(getComputedStyle(document.querySelector(s)).fontSize)]));
      const scroller=document.querySelector('.figure-scroll');
      const svg=document.querySelector('.capacity-figure'),svgRect=rect(svg),viewBox=svg.viewBox.baseVal;
      const clipped=[...svg.querySelectorAll('text')].filter(e=>{const b=e.getBBox();return b.x<0||b.y<0||b.x+b.width>viewBox.width||b.y+b.height>viewBox.height;}).map(e=>e.textContent.trim());
      const important=[...svg.querySelectorAll('.santa .panel-note,.santa .event-label,.motivation-label,.murch-label')].map(e=>({text:e.textContent.trim(),box:e.getBoundingClientRect()}));
      const overlaps=[];for(let i=0;i<important.length;i++)for(let j=i+1;j<important.length;j++){const a=important[i],b=important[j],pad=3;if(a.box.left<b.box.right+pad&&a.box.right+pad>b.box.left&&a.box.top<b.box.bottom+pad&&a.box.bottom+pad>b.box.top)overlaps.push([a.text,b.text]);}
      const motivation=svg.querySelector('.motivation-label'),working=[...svg.querySelectorAll('.santa .event-label')].find(e=>e.textContent.includes('working relationship')),route=svg.querySelector('.visit-motivation');
      const mb=motivation.getBBox(),wb=working.getBBox(),boxHit=(a,b)=>a.x<b.x+b.width&&a.x+a.width>b.x&&a.y<b.y+b.height&&a.y+a.height>b.y;
      const routeCrossesWorking=Array.from({length:101},(_,i)=>route.getPointAtLength(route.getTotalLength()*i/100)).some(p=>p.x>=wb.x&&p.x<=wb.x+wb.width&&p.y>=wb.y&&p.y<=wb.y+wb.height);
      const lineRectHit=(line,b)=>{const x1=+line.getAttribute('x1'),y1=+line.getAttribute('y1'),x2=+line.getAttribute('x2'),y2=+line.getAttribute('y2');return Array.from({length:101},(_,i)=>({x:x1+(x2-x1)*i/100,y:y1+(y2-y1)*i/100})).some(p=>p.x>=b.x&&p.x<=b.x+b.width&&p.y>=b.y&&p.y<=b.y+b.height);};
      const motivationTextCrossed=[...svg.querySelectorAll('.santa .causal')].some(line=>lineRectHit(line,mb));
      const namedGeometry={textOverlap:boxHit(mb,wb),routeCrossesWorking,motivationTextCrossed,motivationBox:{x:mb.x,y:mb.y,width:mb.width,height:mb.height},workingBox:{x:wb.x,y:wb.y,width:wb.width,height:wb.height}};
      return{viewport:innerWidth,layout:lr,narrative:nr,figure:fr,svg:svgRect,steps:sr,figureColumns:document.querySelectorAll('.figure-column').length,sticky:getComputedStyle(figure).position,maxGap:Math.max(...gaps),blankRatio:(nr.height-sum)/nr.height,sharedGrid:steps.every(s=>s.parentElement===narrative)&&figure.parentElement===layout&&narrative.parentElement===layout,fonts,figureScrollWidth:scroller.scrollWidth,figureClientWidth:scroller.clientWidth,horizontalOverflow:scroller.scrollWidth-scroller.clientWidth,withinViewport:svgRect.x>=0&&svgRect.x+svgRect.width<=innerWidth,clipped,overlaps,namedGeometry};
    });
    if(!(geometry.figureColumns===1&&geometry.sticky==='static'&&geometry.sharedGrid&&geometry.maxGap<=30&&geometry.blankRatio<0.2&&Object.values(geometry.fonts).every(n=>n>=16)&&geometry.horizontalOverflow===0&&geometry.withinViewport&&geometry.clipped.length===0&&geometry.overlaps.length===0&&!geometry.namedGeometry.textOverlap&&!geometry.namedGeometry.routeCrossesWorking&&!geometry.namedGeometry.motivationTextCrossed))throw new Error('TV full-width geometry, 16px typography, named-route intersection, overlap, or clipping gate failed: '+JSON.stringify(geometry));
    await p.screenshot({path:'/tmp/capacity-herd-review-1920.png',fullPage:true});
    const narrow=await browser.newPage({viewport:{width:700,height:768}});await narrow.goto(url);
    const legibility=await narrow.evaluate(()=>{const body=parseFloat(getComputedStyle(document.body).fontSize),label=parseFloat(getComputedStyle(document.querySelector('.event-label')).fontSize),note=parseFloat(getComputedStyle(document.querySelector('.panel-note')).fontSize),box=document.querySelector('.figure-scroll'),aff=document.querySelector('.scroll-affordance');return{body,label,note,ratio:label/body,scrollWidth:box.scrollWidth,clientWidth:box.clientWidth,overflows:box.scrollWidth>box.clientWidth,affordance:aff.getClientRects().length>0};});
    if(!(legibility.label===16&&legibility.note===16&&legibility.ratio===1&&legibility.overflows&&legibility.affordance))throw new Error('narrow figure is complete but illegible: '+JSON.stringify(legibility));
    await narrow.screenshot({path:'/tmp/capacity-herd-review-narrow.png',fullPage:true});
    const states=[];
    for(const [kind,n] of [['focus',1],['click',2]]){
      const step=p.locator('.narrative-step[data-essay-step="'+n+'"]');
      if(kind==='focus')await step.focus();else await step.click();
      await p.waitForTimeout(350);
      states.push(await p.evaluate(kind=>({kind,active:document.body.dataset.essayStep,
        realised:getComputedStyle(document.querySelector('.causal.realised')).opacity,
        prospective:getComputedStyle(document.querySelector('.causal.prospective')).opacity,
        continuity:getComputedStyle(document.querySelector('.continuity')).opacity}),kind));
    }
    const scrollPage=await browser.newPage({viewport:{width:1000,height:500}});await scrollPage.goto(url);
    await scrollPage.locator('.narrative-step[data-essay-step="3"]').evaluate(e=>e.scrollIntoView({block:'center'}));
    await scrollPage.waitForTimeout(500);
    states.push(await scrollPage.evaluate(()=>({kind:'scroll',active:document.body.dataset.essayStep,
      realised:getComputedStyle(document.querySelector('.causal.realised')).opacity,
      prospective:getComputedStyle(document.querySelector('.causal.prospective')).opacity,
      continuity:getComputedStyle(document.querySelector('.continuity')).opacity})));
    await scrollPage.close();
    if(states[0].active!=='1'||states[1].active!=='2'||states[2].active!=='3')throw new Error('essay focus/click/scroll states failed: '+JSON.stringify(states));
    if(!(Number(states[0].realised)>Number(states[0].prospective)&&Number(states[1].continuity)>Number(states[1].realised)&&Number(states[2].prospective)>Number(states[2].realised)))throw new Error('essay states do not visibly distinguish the existing SVG: '+JSON.stringify(states));
    await p.locator('.narrative-step[data-essay-step="4"]').focus();await p.waitForTimeout(350);
    const apolloState=await p.evaluate(()=>({active:document.body.dataset.essayStep,apollo:getComputedStyle(document.querySelector('.apollo-branch')).opacity,realised:getComputedStyle(document.querySelector('.causal.realised')).opacity,status:document.getElementById('trace-status').textContent}));
    if(apolloState.active!=='4'||apolloState.apollo!=='1'||Number(apolloState.realised)>=1||!apolloState.status.includes('Step 4 of 4'))throw new Error('Apollo step did not select its checked branch: '+JSON.stringify(apolloState));
    const causalStanding=await p.evaluate(()=>{const paid=[...document.querySelectorAll('.causal')].find(e=>e.querySelector('title').textContent.includes('paid joint work')),old=paid.cloneNode(true);old.classList.remove('prospective');old.classList.add('realised');old.querySelector('title').textContent=old.querySelector('title').textContent.replace('prospective — not accomplished','realised/reported');const accepts=e=>e.classList.contains('prospective')&&e.querySelector('title').textContent.includes('prospective — not accomplished');return{correctedAccepted:accepts(paid),oldRealisedCounterfactualRejected:!accepts(old),attestation:getComputedStyle(document.querySelector('.murch-attestation')).display!=='none'};});
    if(!causalStanding.correctedAccepted||!causalStanding.oldRealisedCounterfactualRejected||!causalStanding.attestation)throw new Error('paid-work causal standing regressed: '+JSON.stringify(causalStanding));
    await p.click('#trace-reset');
    const trace=[];
    await p.click('#trace-paths');
    const sample=async label=>trace.push(await p.evaluate(label=>({label,active:document.body.dataset.essayStep||null,pressed:document.getElementById('trace-paths').getAttribute('aria-pressed'),button:document.getElementById('trace-paths').textContent,status:document.getElementById('trace-status').textContent,realised:getComputedStyle(document.querySelector('.causal.realised')).opacity,prospective:getComputedStyle(document.querySelector('.causal.prospective')).opacity,continuity:getComputedStyle(document.querySelector('.continuity')).opacity,apollo:getComputedStyle(document.querySelector('.apollo-branch')).opacity,tracing:document.querySelector('.capacity-figure').classList.contains('tracing')}),label));
    await p.waitForTimeout(350);await sample('step-1');
    await p.waitForTimeout(1200);await sample('step-2');
    await p.waitForTimeout(1400);await sample('step-3');
    await p.waitForTimeout(1400);await sample('step-4');
    await p.waitForTimeout(1400);await sample('complete');
    await p.click('#trace-reset');await sample('reset');
    await p.click('#trace-paths');await p.waitForTimeout(100);await sample('replay-step-1');
    if(trace.map(x=>x.active).join(',')!=='1,2,3,4,4,,1'||trace.some(x=>x.tracing)||trace[4].button!=='Replay guided trace'||trace[5].button!=='Play guided trace'||!trace[4].status.includes('complete'))throw new Error('guided trace sequence failed: '+JSON.stringify(trace));
    if(!(Number(trace[0].realised)>Number(trace[0].prospective)&&Number(trace[1].continuity)>Number(trace[1].realised)&&Number(trace[2].prospective)>Number(trace[2].realised)&&Number(trace[3].apollo)>.8&&trace[5].realised==='1'&&trace[5].prospective==='1'&&trace[5].apollo==='1'))throw new Error('guided trace did not produce visible staged states and full reset: '+JSON.stringify(trace));
    const reduced=await browser.newPage({viewport:{width:1000,height:800}});await reduced.emulateMedia({reducedMotion:'reduce'});await reduced.goto(url);await reduced.click('#trace-paths');await reduced.waitForTimeout(100);
    const reducedState=await reduced.evaluate(()=>({active:document.body.dataset.essayStep,status:document.getElementById('trace-status').textContent,transition:getComputedStyle(document.querySelector('.causal.realised')).transitionDuration,visible:document.querySelectorAll('.causal').length}));
    if(reducedState.active!=='1'||!reducedState.status.includes('Step 1 of 4')||reducedState.transition!=='0s'||reducedState.visible!==12)throw new Error('reduced-motion trace failed: '+JSON.stringify(reducedState));
    await reduced.close();
    console.log(JSON.stringify({ok:true,noJS:plain,JS:enhanced,tvGeometry:geometry,narrowLegibility:legibility,states,apolloState,causalStanding,trace,reducedMotion:reducedState,screenshots:['/tmp/capacity-herd-review-1920.png','/tmp/capacity-herd-review-narrow.png']}));
  } finally {await browser.close();}
}
main(process.argv[2]).catch(e=>{console.error(e.message);process.exit(1)});
