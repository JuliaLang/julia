import os; sys_path = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..")
import sys,json,struct
sys.path.insert(0, sys_path); import analyze as A
q=lambda v,p:A.quantile(sorted(v),p)
P=print
P('run        N float  n | kind      n |    a: con ms |  b1: first stage ms (packets) | b2: rest ms (packets) | a+b ms p10/p50/p90 | (a+b)/N | mark+stop')
for n in sys.argv[1:]:
  for s in '123':
    d=f'raw/envelope-{n}-s{s}/'; m=json.load(open(d+'trial.json')); rel=arm=None; c=None; R=[]
    for t,k,i,a,b in sorted(struct.iter_unpack('<QIIQQ',open(d+'trace.bin','rb').read())):
        if k==A.ARM:
            arm=t
            if c: c['mark']=t-rel; c['st']=0
        elif k==A.RELEASE and arm:
            if c: c['stop']=t-arm; R.append(c)
            c=dict(a=0,b1=0,b2=0,p1=0,p2=0,nall=[],st=None) if b else None; rel=t; arm=None
        elif c and k==A.ALL_PARKED and arm: c['nall'].append(t); c['st']+=1
        elif c and k==A.PARK:
            if not arm: c['a']+=a
            # PARK of the last worker comes just before its ALL_PARKED, so it belongs to the stage that ends there
            # skip the schedule/stop packets: stage 1 runs from ARM until the first ALL_PARKED after >= 1 park
            elif c['st']==0: c['b1']+=a; c['p1']+=b
            else: c['b2']+=a; c['p2']+=b
    if not R: continue
    lo=min(c['stop'] for c in R)
    for kind,f in(('short',lambda c:c['stop']<=2*lo),('long',lambda c:c['stop']>2*lo)):
        S=[c for c in R if f(c)]
        if not S: continue
        g=lambda f:q([f(c)for c in S],.5)
        t=[(c['a']+c['b1']+c['b2'])/1e6 for c in S]
        P(f"{n}-s{s} {m['gcthreads']:5} {m['float_mb']:5} {len(R):3} | {kind:5} {len(S):4} | {g(lambda c:c['a'])/1e6:9.1f} | {g(lambda c:c['b1'])/1e6:9.1f} ({g(lambda c:c['p1']):3.0f}) | {g(lambda c:c['b2'])/1e6:8.1f} ({g(lambda c:c['p2']):3.0f}) | {q(t,.1):5.0f}/{q(t,.5):5.0f}/{q(t,.9):5.0f} | {q(t,.5)/m['gcthreads']:6.1f} | {g(lambda c:c['mark']+c['stop'])/1e6:6.1f}")
