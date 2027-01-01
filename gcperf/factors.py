import sys,glob,json; sys.path.insert(0,'.'); import build_site as B, analyze as A
from statistics import median as med
from multiprocessing import Pool
MIB=2**20
def one(d):
    j=json.load(open(d+'/trial.json'))
    if j['arm'] not in B.ARMS or j['seed']!=1: return
    try: t=B.load(d)
    except Exception as e: return
    if not t or not t['_c'] or not t.get('alloc_mb'): return
    m=t['_m']; *_,w=A.parse_trace(d+'/trace.bin',m['t1']); lo,hi=m['t0'],m['t1']
    busy=act=0
    for v in w['spans'].values():
        for a,b,ns,_ in v:
            if b<=lo or a>=hi: continue
            f=(min(b,hi)-max(a,lo))/max(1,b-a); busy+=ns*f; act+=(b-a)*f
    cyc=[c for c in t['_c'] if lo<=c['end']<=hi]; n=len(cyc); gb=t['alloc_mb']/1024
    el=(hi-lo); gcw=sum(min(hi,c['end'])-max(lo,c['t']) for c in cyc)
    room=(t['float_mb'] or 0)
    k=j['opts']
    return (d[4:],t['arm'],f"trig={t['trigger']} thr={t['gcthreads']} room={room} live={k.get('live')} {k.get('shape','')} surv={k.get('survive')}",
      dict(GCms_per_GB=round(busy/1e6/gb), per_GB=round(n/gb,1), ideal=round(1024/room,1) if room else None, x=round(n/gb*room/1024,1), ms_per_cycle=round(busy/1e6/n,1), overhead=round(act/max(busy,1),2), par=round(busy/max(gcw,1),2), blocked=round(100*t['blocked_share'])if 'blocked_share' in t else None, cyc=n))
if __name__=='__main__':
    ds=[d for s in ('trigger','envelope','tracing') for d in sorted(glob.glob(f'raw/{s}-*-s1'))]
    with Pool(5) as p:
        for r in p.imap(one,ds):
            if r: print(*r[:3],*(f'{a}={b}' for a,b in r[3].items()))
