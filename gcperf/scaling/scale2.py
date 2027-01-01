import subprocess,os,sys,re,time,array
os.makedirs('dump',exist_ok=True)
from itertools import accumulate
def pct(f):
  x=array.array('d'); x.frombytes(open(f,'rb').read()); n=len(x)//2; d=sorted(x[n:]); T=sum(d)  # OS wait removed
  q=lambda p:d[min(n-1,int(p*n))]
  def arr(p):  # delay of a request arriving at a random moment: find x with sum(max(d-x,0))=(1-p)T
    lo,hi=0,d[-1]
    for _ in range(40):
      m=(lo+hi)/2; s=0
      for v in reversed(d):
        if v<=m: break
        s+=v-m
      lo,hi=(m,hi) if s>(1-p)*T else (lo,m)
    return hi
  return f'ops/s={n/T*1e3:.0f} op p50={q(.5):.3f} p99={q(.99):.3f} p99.9={q(.999):.3f} max={d[-1]:.1f} | random arrival p50={arr(.5):.3f} p90={arr(.9):.2f} p99={arr(.99):.2f} p99.9={arr(.999):.2f} | stalls>1ms: {sum(v>1 for v in d)}, share of time {sum(v for v in d if v>1)/T:.1%}'
S=os.getcwd(); G=os.path.expanduser('~/repos/julia'); P=['numactl','--physcpubind=1-4,7','--membind=0']
J=lambda a:([f'{G}/gcperf-{a}/usr/bin/julia','--startup-file=no','--gcthreads=4','attr2.jl'],{})
C={'go':(['./goattr'],{'ATTR':'1'}),'v8':(['node/bin/node','--trace-gc','--max-old-space-size=120000','attr2.mjs'],{}),'stock':J('stock'),'sticky':J('sticky'),'cimmix':J('cimmix')}
for gib,trees,secs,reps in ((16,350400,30,1),(32,700800,40,1)):
  for rep in range(reps):
    for n,(c,e) in C.items():
      a=[str(trees),'200']+(['0'] if n=='go' else [])+[str(secs)]
      mi=open('/sys/devices/system/node/node0/meminfo').read(); g=lambda k:int(re.search(re.escape(k)+r':\s+(\d+)',mi)[1])/2**20
      free=g('MemFree')+g('Active(file)')+g('Inactive(file)')
      if free<gib*4+30: print(f'{gib}GiB {n} SKIPPED, {free:.0f} GiB free'); continue
      t=time.time(); p=subprocess.Popen(P+c+a,env={**os.environ,**e,'DUMP':f'{S}/dump/{gib}-{n}-{rep}.bin'},stdout=subprocess.PIPE,stderr=subprocess.STDOUT,text=True,start_new_session=True)
      import threading; k=threading.Timer(420,lambda:os.killpg(p.pid,9)); k.start(); o=p.stdout.read(); _,st,ru=os.wait4(p.pid,0); k.cancel()
      if n=='v8':
        m=o.split('MEASURE')[-1]; mc=[float(x) for x in re.findall(r'Mark-Compact.*?MB, (?:pooled: [\d.]+ MB, )?([\d.]+) /',m)]; sc=[float(x) for x in re.findall(r'Scavenge.*?MB, (?:pooled: [\d.]+ MB, )?([\d.]+) /',m)]
        o=f"full {len(mc)} longest {max(mc,default=0)} ms, young {len(sc)} longest {max(sc,default=0)} ms  "+m.strip().split('\n')[-1]
      print(f"{gib}GiB {n} rep{rep+1} exit={st} wall={time.time()-t:.0f}s peak_rss={ru.ru_maxrss/2**20:.1f}GiB  "+' '.join(o.strip().split('\n')[-5:])[:420],flush=True)
      try: print('    ',pct(f'{S}/dump/{gib}-{n}-{rep}.bin'),flush=True)
      except Exception as x: print('     no data',repr(x),flush=True)
