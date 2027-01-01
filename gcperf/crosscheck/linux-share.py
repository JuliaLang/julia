# Per cycle: room when marking starts, time held, cycle period and marking work.   usage: linux-share.py RUN_DIR...
import sys,json,glob,struct,os; sys.path.insert(0,os.path.join(os.path.dirname(os.path.abspath(__file__)),'..'))
import analyze as A
q=lambda v,p:A.quantile(sorted(v),p)
def cyc(d):
    goal=None;rel=arm=None;c=None;out=[];starts=[]
    for t,k,i,a,b in sorted(struct.iter_unpack('<QIIQQ',open(d+'/trace.bin','rb').read())):
        if k==A.POLICY: goal=b
        elif k==A.ARM:
            arm=t;occ=b
            if c: c['mark']=(t-rel)/1e6
            else: starts.append(t); ini=t
        elif k==A.RELEASE and arm:
            if c:
                c['stop']=(t-arm)/1e6; 
                if c['rq'] is not None: c['held']=(t-rel)/1e6-c['rq']+c['ini']; out.append(c)
            c=dict(room=(goal-occ)/2**20 if goal else None,rq=None,ini=(t-arm)/1e6,w=0,start=starts[-1],woke={}) if b else None; rel=t;arm=None
        elif c is not None:
            if k==A.REQUEST and c['rq'] is None:c['rq']=(t-rel)/1e6
            elif k==A.PARK:c['w']+=a/1e6
            elif k==A.UNPARK and not arm:c['woke'].setdefault(i,(t-rel)/1e6)
    for x,y in zip(out,out[1:]): x['period']=(y['start']-x['start'])/1e6
    return out
if __name__=='__main__':
    g={}
    for d in sys.argv[1:]:
        m=json.load(open(d+'/trial.json')); g.setdefault((m['arm'],m['gcthreads'],m['float_mb']),[]).append(cyc(d))
    for k,rs in sorted(g.items()):
        cs=[c for r in rs for c in r]; pc=[c for c in cs if 'period' in c]
        share=lambda r:100*sum(c['held'] for c in r if 'period' in c)/max(1e-9,sum(c['period'] for c in r if 'period' in c))
        sh=sorted(share(r) for r in rs if any('period' in c for c in r))
        m=lambda f,S=cs:q([f(c) for c in S],.5) if S else float('nan')
        full=[c for c in cs if c['room'] is not None and c['room']<1]; space=[c for c in cs if c['room'] is not None and c['room']>=1]
        print(k,'runs',len(rs),'cycles',len(cs),'| held share %% run med/min/max %.0f/%.0f/%.0f'%(sh[len(sh)//2],sh[0],sh[-1]),'| held %.0f period %.0f work %.0f stop %.1f'%(m(lambda c:c['held']),m(lambda c:c['period'],pc),m(lambda c:c['w']),m(lambda c:c['stop'])),'| room<1: n=%d req %.3f ms  >=1: n=%d room %.0f req %.2f ms'%(len(full),m(lambda c:c['rq'],full),len(space),m(lambda c:c['room'],space),m(lambda c:c['rq'],space)))
