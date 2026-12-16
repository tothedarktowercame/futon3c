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
        labels:[...document.querySelectorAll('.event-label')].filter(shown).length,reportedEffect:shown(document.querySelector('.reported-effect')),effectBoundary:document.querySelector('.effect-label').textContent.includes('more effective complex-proof refactoring with Python'),
        boundary:document.body.textContent.includes('no width or colour represents benefit magnitude or probability'),
        question:document.body.textContent.includes('How can we decide which available task is most likely to create benefit — and for whom?'),
        steps:document.querySelectorAll('.narrative-step[tabindex="0"]').length,apolloBranch:shown(document.querySelector('.apollo-branch')),
        apolloBoundary:document.body.textContent.includes('existing Apollo Commons practice')&&document.body.textContent.includes('not independently verified here')&&!document.body.textContent.includes('newcomer tours ↔ reduced fees · not implemented'),
        paidProspective:!!paid&&paid.classList.contains('prospective')&&paid.querySelector('title').textContent.includes('prospective — not accomplished'),
        murchBoundary:document.body.textContent.includes('Murch’s self-assessment is that working together pushed his ability up by 5 percent')&&!document.body.textContent.includes('reported by Joe · not independently measured'),
        motivation:document.body.textContent.includes('possibility of paid joint work helped motivate setting up the Santa Fe visit')&&shown(document.querySelector('.motivation-label')),
        nextBoundary:document.body.textContent.includes('Closest recorded alignment — not a benefit ranking')&&document.body.textContent.includes('No recorded requester cohort')};});};
    const plain=await inspect(false), enhanced=await inspect(true);
    const expected={svg:true,edges:13,realised:10,prospective:3,panels:2,continuity:true,triad:true,pairings:3,convergence:true,labels:15,reportedEffect:true,effectBoundary:true,boundary:true,question:true,steps:4,apolloBranch:true,apolloBoundary:true,paidProspective:true,murchBoundary:true,motivation:true,nextBoundary:true};
    if(JSON.stringify(plain)!==JSON.stringify(expected))throw new Error('incomplete no-JS figure: '+JSON.stringify(plain));
    if(JSON.stringify(enhanced)!==JSON.stringify(expected))throw new Error('JS changed primary interpretation: '+JSON.stringify(enhanced));
    const p=await browser.newPage({viewport:{width:1920,height:1080}});await p.goto(url);
    const geometry=await p.evaluate(()=>{
      const rect=e=>{const r=e.getBoundingClientRect();return{x:r.x,y:r.y,width:r.width,height:r.height,bottom:r.bottom}},layout=document.querySelector('.essay-layout'),narrative=document.querySelector('.narrative'),figure=document.querySelector('.figure-column'),steps=[...document.querySelectorAll('.narrative-step')];
      const sr=steps.map(rect),nr=rect(narrative),fr=rect(figure),lr=rect(layout),sum=sr.reduce((n,r)=>n+r.height,0),gaps=sr.slice(1).map((r,i)=>r.y-sr[i].bottom);
      const selectors=['.lane-label','.panel-note','.event-label','.effect-label','.motivation-label','.network-label','.convergence-label','.apollo-label'];
      const fonts=Object.fromEntries(selectors.map(s=>[s,parseFloat(getComputedStyle(document.querySelector(s)).fontSize)]));
      const scroller=document.querySelector('.figure-scroll');
      const svg=document.querySelector('.capacity-figure'),svgRect=rect(svg),viewBox=svg.viewBox.baseVal;
      const clipped=[...svg.querySelectorAll('text')].filter(e=>{const b=e.getBBox();return b.x<0||b.y<0||b.x+b.width>viewBox.width||b.y+b.height>viewBox.height;}).map(e=>e.textContent.trim());
      const important=[...svg.querySelectorAll('[data-label-for]')].map(e=>({text:e.textContent.trim(),box:e.getBoundingClientRect()}));
      const overlaps=[];for(let i=0;i<important.length;i++)for(let j=i+1;j<important.length;j++){const a=important[i],b=important[j],pad=3;if(a.box.left<b.box.right+pad&&a.box.right+pad>b.box.left&&a.box.top<b.box.bottom+pad&&a.box.bottom+pad>b.box.top)overlaps.push([a.text,b.text]);}
      const motivation=svg.querySelector('.motivation-label'),working=[...svg.querySelectorAll('.santa .event-label')].find(e=>e.textContent.includes('working relationship'));
      const mb=motivation.getBBox(),wb=working.getBBox(),boxHit=(a,b)=>a.x<b.x+b.width&&a.x+a.width>b.x&&a.y<b.y+b.height&&a.y+a.height>b.y;
      const lineRectHit=(line,b)=>{const x1=+line.getAttribute('x1'),y1=+line.getAttribute('y1'),x2=+line.getAttribute('x2'),y2=+line.getAttribute('y2');return Array.from({length:101},(_,i)=>({x:x1+(x2-x1)*i/100,y:y1+(y2-y1)*i/100})).some(p=>p.x>=b.x&&p.x<=b.x+b.width&&p.y>=b.y&&p.y<=b.y+b.height);};
      const motivationTextCrossed=[...svg.querySelectorAll('.santa .causal')].some(line=>lineRectHit(line,mb));
      const namedGeometry={textOverlap:boxHit(mb,wb),motivationTextCrossed,motivationBox:{x:mb.x,y:mb.y,width:mb.width,height:mb.height},workingBox:{x:wb.x,y:wb.y,width:wb.width,height:wb.height}};
      const ns=[...svg.querySelectorAll('.semantic-node')],es=[...svg.querySelectorAll('.semantic-edge')],ids=ns.map(n=>n.dataset.nodeId),idSet=new Set(ids),degree=Object.fromEntries(ids.map(id=>[id,0]));
      const duplicateIds=ids.filter((id,i)=>ids.indexOf(id)!==i),badRefs=[],badEndpoints=[],badStanding=[],badArrows=[],badEdgeMetadata=[],backwardTemporalEdges=[];
      const center=n=>({x:+n.getAttribute('cx'),y:+n.getAttribute('cy')}),dist=(a,b)=>Math.hypot(a.x-b.x,a.y-b.y);
      for(const e of es){const s=e.dataset.source,t=e.dataset.target,axis=e.dataset.axis,role=e.dataset.edgeRole;if(!axis||!role)badEdgeMetadata.push([s,t,axis,role]);if(!idSet.has(s)||!idSet.has(t)){badRefs.push([s,t]);continue;}degree[s]++;degree[t]++;const start=e.getPointAtLength(0),end=e.getPointAtLength(e.getTotalLength()),sc=center(svg.querySelector('[data-node-id="'+s+'"]')),tc=center(svg.querySelector('[data-node-id="'+t+'"]'));if(dist(start,sc)>1||dist(end,tc)>1)badEndpoints.push([s,t,dist(start,sc),dist(end,tc)]);if(axis==='time'&&tc.x-sc.x<40)backwardTemporalEdges.push([s,t,sc.x,tc.x,role]);const prospective=e.classList.contains('prospective'),realised=e.classList.contains('realised'),dashed=getComputedStyle(e).strokeDasharray!=='none';if(prospective===realised||prospective!==dashed)badStanding.push([s,t,prospective,realised,dashed]);if(!e.hasAttribute('marker-end'))badArrows.push([s,t]);}
      const badPairingMetadata=[...svg.querySelectorAll('.pairing')].filter(e=>e.dataset.axis!=='relation'||e.dataset.edgeRole!=='pairing').length;
      const labelCounts=Object.fromEntries(ids.map(id=>[id,svg.querySelectorAll('[data-label-for="'+id+'"]').length])),orphans=ids.filter(id=>degree[id]===0),badLabels=ids.filter(id=>labelCounts[id]!==1),untypedCircles=[...svg.querySelectorAll('circle:not(.semantic-node)')].length;
      const clearance=4,labelEdgeCrossings=[];
      const crossing=(label,e)=>{const b=label.getBBox(),n=Math.max(400,Math.ceil(e.getTotalLength()*3));return Array.from({length:n+1},(_,i)=>e.getPointAtLength(e.getTotalLength()*i/n)).some(p=>p.x>=b.x-clearance&&p.x<=b.x+b.width+clearance&&p.y>=b.y-clearance&&p.y<=b.y+b.height+clearance);};
      for(const label of svg.querySelectorAll('text'))for(const e of es)if(crossing(label,e))labelEdgeCrossings.push([label.dataset.labelFor||label.textContent.trim(),e.dataset.source,e.dataset.target]);
      const nsURI='http://www.w3.org/2000/svg',oldRemoteLabel=svg.querySelector('[data-label-for="remote-ai-conversation"]').cloneNode(true);oldRemoteLabel.setAttribute('x','1100');oldRemoteLabel.setAttribute('y','318');svg.append(oldRemoteLabel);
      const oldPaths=['M 1020 280 L 1100 330','M 1100 255 L 1100 330','M 1180 280 L 1100 330','M 1092 130 C 900 180,900 300,1100 330','M 1100 330 C 980 385,760 430,465 510'].map(d=>{const e=document.createElementNS(nsURI,'path');e.setAttribute('d',d);svg.append(e);return e;});
      const oldCentralRemoteCrossingCount=oldPaths.filter(e=>crossing(oldRemoteLabel,e)).length;oldRemoteLabel.remove();oldPaths.forEach(e=>e.remove());
      const oldCentralRemoteCrossingRejected=oldCentralRemoteCrossingCount>=4;
      const laterNode=svg.querySelector('[data-node-id="santa-later-community-benefits"]'),laterLabel=svg.querySelector('[data-label-for="santa-later-community-benefits"]'),lb=laterLabel.getBBox(),lc={x:lb.x+lb.width/2,y:lb.y+lb.height/2},laterLabelDistance=dist(center(laterNode),lc);
      const murch=es.find(e=>e.dataset.target==='santa-murch-self-assessed-ability-plus-5-percent'),broken=murch.cloneNode(true);broken.removeAttribute('data-source');broken.setAttribute('d','M 760 525 Q 850 620 940 620');
      const robEdge=es.find(e=>e.dataset.target==='dallas-rob-refactoring'),robSource=center(svg.querySelector('[data-node-id="'+robEdge.dataset.source+'"]')),robTarget=center(svg.querySelector('[data-node-id="'+robEdge.dataset.target+'"]'));
      const oldRobBackwardPlantRejected=500-robSource.x<40;
      const graph={nodes:ns.length,edges:es.length,duplicateIds,badRefs,badEndpoints,badStanding,badArrows,badEdgeMetadata,backwardTemporalEdges,badPairingMetadata,robDirection:{source:robEdge.dataset.source,target:robEdge.dataset.target,sourceX:robSource.x,targetX:robTarget.x,margin:robTarget.x-robSource.x},oldRobBackwardPlantRejected,orphans,badLabels,untypedCircles,labelEdgeCrossings,laterLabelDistance,oldCentralRemoteCrossingCount,oldCentralRemoteCrossingRejected,oldBrokenMurchRejected:!broken.dataset.source||broken.dataset.target!=='santa-murch-self-assessed-ability-plus-5-percent'};
      return{viewport:innerWidth,layout:lr,narrative:nr,figure:fr,svg:svgRect,steps:sr,figureColumns:document.querySelectorAll('.figure-column').length,sticky:getComputedStyle(figure).position,maxGap:Math.max(...gaps),blankRatio:(nr.height-sum)/nr.height,sharedGrid:steps.every(s=>s.parentElement===narrative)&&figure.parentElement===layout&&narrative.parentElement===layout,fonts,figureScrollWidth:scroller.scrollWidth,figureClientWidth:scroller.clientWidth,horizontalOverflow:scroller.scrollWidth-scroller.clientWidth,withinViewport:svgRect.x>=0&&svgRect.x+svgRect.width<=innerWidth,clipped,overlaps,namedGeometry,graph};
    });
    if(!(geometry.figureColumns===1&&geometry.sticky==='static'&&geometry.sharedGrid&&geometry.maxGap<=30&&geometry.blankRatio<0.2&&Object.values(geometry.fonts).every(n=>n>=16)&&geometry.horizontalOverflow===0&&geometry.withinViewport&&geometry.clipped.length===0&&geometry.overlaps.length===0&&!geometry.namedGeometry.textOverlap&&!geometry.namedGeometry.motivationTextCrossed&&geometry.graph.duplicateIds.length===0&&geometry.graph.badRefs.length===0&&geometry.graph.badEndpoints.length===0&&geometry.graph.badStanding.length===0&&geometry.graph.badArrows.length===0&&geometry.graph.badEdgeMetadata.length===0&&geometry.graph.backwardTemporalEdges.length===0&&geometry.graph.badPairingMetadata===0&&geometry.graph.robDirection.margin>=40&&geometry.graph.oldRobBackwardPlantRejected&&geometry.graph.orphans.length===0&&geometry.graph.badLabels.length===0&&geometry.graph.untypedCircles===0&&geometry.graph.labelEdgeCrossings.length===0&&geometry.graph.laterLabelDistance<=55&&geometry.graph.oldCentralRemoteCrossingRejected&&geometry.graph.oldBrokenMurchRejected))throw new Error('TV or graph-integrity gate failed: '+JSON.stringify(geometry));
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
    const causalStanding=await p.evaluate(()=>{const paid=[...document.querySelectorAll('.causal')].find(e=>e.querySelector('title').textContent.includes('paid joint work')),old=paid.cloneNode(true);old.classList.remove('prospective');old.classList.add('realised');old.querySelector('title').textContent=old.querySelector('title').textContent.replace('prospective — not accomplished','realised/reported');const accepts=e=>e.classList.contains('prospective')&&e.querySelector('title').textContent.includes('prospective — not accomplished');return{correctedAccepted:accepts(paid),oldRealisedCounterfactualRejected:!accepts(old),attestation:getComputedStyle(document.querySelector('[data-node-id="santa-murch-self-assessed-ability-plus-5-percent"]')).display!=='none'};});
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
    if(reducedState.active!=='1'||!reducedState.status.includes('Step 1 of 4')||reducedState.transition!=='0s'||reducedState.visible!==13)throw new Error('reduced-motion trace failed: '+JSON.stringify(reducedState));
    await reduced.close();
    const catalogue=await p.evaluate(()=>{const select=document.getElementById('catalogue-select'),data=JSON.parse(document.getElementById('catalogue-data').textContent),model=window.capacityCatalogueModel,initial=[...document.querySelectorAll('.alignment-card')].map(e=>e.dataset.itemId),initialText=document.getElementById('catalogue-cards').textContent,pin=document.querySelector('.catalogue-pin').textContent,defaultRow=data.items.find(x=>x['item/id']==='E-daily-loop-burn-in'),directPath=model.pathText(defaultRow,'B08'),initialScore=model.adjacent(data,'E-daily-loop-burn-in')[0].combined_hops;const changed=[...select.options].map(x=>x.value).find(id=>id!=='E-daily-loop-burn-in'&&model.adjacent(data,id).length>=3);select.value=changed;select.dispatchEvent(new Event('change'));const changedCards=[...document.querySelectorAll('.alignment-card')].map(e=>e.dataset.itemId);const oneHop=structuredClone(data),mut=oneHop.items.find(x=>x['item/id']==='E-daily-loop-burn-in');mut.result='through-one-hop';mut['path/edges']=[{via:'enlarges',target:'capability:K10',to:'capability:B08'}];const oneHopPath=model.pathText(mut,'B08'),oneHopScore=model.adjacent(oneHop,'E-daily-loop-burn-in')[0].combined_hops;const removed=structuredClone(data);removed.items.find(x=>x['item/id']==='E-daily-loop-burn-in').benefits=[];const removedCount=model.adjacent(removed,'E-daily-loop-burn-in').length;return{defaultSelection:defaultRow&&'E-daily-loop-burn-in',initial,initialText,pin,changed,changedCards,directPath,initialScore,oneHopPath,oneHopScore,removedCount,source:data.relation_path,sha:data.relation_sha256,status:data.status,asOf:data.as_of_ms,prohibited:document.getElementById('benefit-catalogue').textContent.includes('people like you')};});
    if(!(catalogue.defaultSelection==='E-daily-loop-burn-in'&&catalogue.initial.length>=3&&catalogue.initial.length<=5&&catalogue.initialText.includes('serves the same recorded benefit')&&catalogue.initialText.includes('B08')&&catalogue.changedCards.length>=3&&catalogue.changedCards.length<=5&&catalogue.changedCards.join(',')!==catalogue.initial.join(',')&&catalogue.pin.includes(catalogue.source)&&catalogue.pin.includes(catalogue.sha)&&catalogue.pin.includes(String(catalogue.asOf))&&catalogue.directPath.includes('directly builds B08')&&catalogue.oneHopPath.includes('builds K10; K10 enlarges B08')&&catalogue.initialScore===2&&catalogue.oneHopScore===3&&catalogue.removedCount===0&&!catalogue.prohibited))throw new Error('catalogue contract failed: '+JSON.stringify(catalogue));
    console.log(JSON.stringify({ok:true,noJS:plain,JS:enhanced,tvGeometry:geometry,narrowLegibility:legibility,states,apolloState,causalStanding,trace,reducedMotion:reducedState,catalogue,screenshots:['/tmp/capacity-herd-review-1920.png','/tmp/capacity-herd-review-narrow.png']}));
  } finally {await browser.close();}
}
main(process.argv[2]).catch(e=>{console.error(e.message);process.exit(1)});
