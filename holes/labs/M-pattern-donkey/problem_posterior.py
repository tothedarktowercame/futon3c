import json,glob,os,re,math,collections,sys
LIB=os.path.expanduser('~/code/futon3/library/')
why=collections.defaultdict(set)
for f in glob.glob(LIB+'**/*.flexiarg',recursive=True):
    pid=f[len(LIB):-9]
    for l in open(f,encoding='utf-8',errors='ignore'):
        if l.startswith('@why'):
            for t in re.findall(r'[^\s\[\],]+/[^\s\[\],]+',l): why[pid].add(t)
def problems(pid,depth=2):
    out={}; frontier={pid:1.0}
    for d in range(depth):
        nxt={}
        for p,w in frontier.items():
            for t in why.get(p,()):
                if t.startswith('problems/'): out[t]=max(out.get(t,0),w)
                else: nxt[t]=max(nxt.get(t,0),w*0.5)
        frontier=nxt
    return out
H=sorted({os.path.basename(f)[:-9] for f in glob.glob(LIB+'problems/*.flexiarg')})
H=['problems/'+h for h in H]+['(none of the library problems)']
sess=sys.argv[1]
D=os.path.expanduser('~/.emacs-graph/session-turn-analysis/')
recs=[]
for f in glob.glob(D+'turn-*.json'):
    if f.count('.json')>1: continue
    try: d=json.load(open(f))
    except: continue
    if d.get('session_id','').startswith(sess) and d.get('origin','operator')=='operator': recs.append(d)
recs.sort(key=lambda d:d['created_at'])
logp={h:0.0 for h in H}
def post():
    m=max(logp.values()); z=sum(math.exp(v-m) for v in logp.values())
    return {h:math.exp(v-m)/z for h,v in logp.items()}
print('hypotheses:',len(H),'turns:',len(recs))
linked=unlinked=0
for i,d in enumerate(recs,1):
    ev=[]
    for p in (d.get('pattern_verdicts') or {}).get('patterns',[]):
        w={'occurrence':1.0,'partial':0.5}.get(p.get('status'))
        if w: ev.append((p['pattern'].lstrip('~'),w))
    u=d.get('pattern_use') or {}
    if u.get('source')=='line':
        ev.append((u['pattern'],{'applied':1.0,'adapted':0.7,'rejected':-1.0,'obvious':0.0}[u['outcome']]))
    hit=[]
    for pid,w in ev:
        ps=problems(pid)
        if ps: linked+=1
        else: unlinked+=1
        for h,s in ps.items():
            if h in logp: logp[h]+=w*s*math.log(3.0); hit.append((pid.split('/')[-1][:28],h.split('/')[-1][:40],round(w*s,2)))
    P=post(); top=sorted(P.items(),key=lambda x:-x[1])[:2]
    ent=-sum(p*math.log(p) for p in P.values() if p>0)/math.log(len(H))
    print('%2d ev=%d  H=%.2f  top: %s %.2f | %s %.2f'%(i,len(ev),ent,top[0][0].split('/')[-1][:44],top[0][1],top[1][0].split('/')[-1][:30],top[1][1]))
print('evidence items with a path to a problem:',linked,'without:',unlinked)
