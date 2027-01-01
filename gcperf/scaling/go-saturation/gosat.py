# One run at a time on 4 cores (shared machine).
import subprocess,json,re,os,bisect,time,sys
def idle(n=5):  # quietest physical cores on node 0, judged with their hyperthread
    def rd(): return {int(l.split()[0][3:]):[int(x) for x in l.split()[1:9]] for l in open('/proc/stat') if re.match(r'cpu\d',l)}
    a=rd(); time.sleep(4); b=rd()
    use=lambda c:1-(b[c][3]+b[c][4]-a[c][3]-a[c][4])/max(1,sum(b[c])-sum(a[c]))
    return sorted((round(use(c)+use(c+64),2),c) for c in range(32))[:n]
def one(cpus,trees,nb,kind,gogc,secs=8):
    sock=f'/tmp/gosat-{os.getpid()}.sock'; os.path.exists(sock) and os.unlink(sock)
    env={**os.environ,'NET':sock,'NOTRACE':'1','TRACE':'/dev/null'}
    # Requests arrive over a socket from another process. A sleeping goroutine is woken much later while marking runs.
    sender=subprocess.Popen(['taskset','-c',str(cpus[4]),'./gosatbin','send'],env={**env,'GOMAXPROCS':'1'})
    p=subprocess.run(['nice','numactl','--physcpubind='+','.join(map(str,cpus[:4])),'--membind=0','./gosatbin',str(trees),str(nb),kind,str(secs)],capture_output=True,text=True,timeout=90,env={**env,'GOMAXPROCS':'4','GOGC':str(gogc),'GODEBUG':'gctrace=1'})
    sender.wait(); os.path.exists(sock) and os.unlink(sock)
    rs=json.loads(next(l for l in p.stderr.split('\n') if l.startswith('[['))); prev=0; o=json.loads(p.stdout); o['hold']=0
    for d,s,e in rs: o['hold']=max(o['hold'],s-max(d,prev),e-s); prev=e
    lo,hi=o['start'],o['start']+o['el']; iv=[]; stw=[]
    for m in re.finditer(r'gc \d+ @([\d.]+)s \d+%: ([\d.]+)\+([\d.]+)\+([\d.]+) ms clock.*',p.stderr):
        t=float(m[1]); a,b,c=map(float,m.groups()[1:])
        if lo<=t<=hi: iv.append((t+a/1e3,min(hi,t+(a+b)/1e3))); stw.append(max(a,c))
    o['mark']=sum(b-a for a,b in iv)/o['el']; o['stw']=max(stw,default=0)
    r=[[0,0],[0,0]]; st=[a for a,_ in iv]; B=[(x['T'],x['N']) for x in o.pop('bins') or []]
    for (t,n),(u,k) in zip(B,B[1:]):
        if t<lo or u>hi: continue
        i=bisect.bisect_right(st,t)-1; inn=i>=0 and u<=iv[i][1]; out=(i<0 or t>=iv[i][1]) and (i+1>=len(iv) or u<=iv[i+1][0])
        if inn or out: r[inn][0]+=k-n; r[inn][1]+=u-t
    o['r_out'],o['r_in']=[a/b if b>.05 else None for a,b in r]; return o
if __name__=='__main__':
    T=21920  # 1 GiB in Julia, about 0.7 GiB in Go
    cfg=[(3,'compute',100),(3,'alloc',100),(3,'alloc',400),(3,'alloc',25),(3,'alloc',10)]
    reps=int(sys.argv[1]); s=idle(); print('cores',s,flush=True); cs=[c for _,c in s]
    for rep in range(reps):
        for c in cfg:
            try: o=one(cs,T,*c)
            except Exception as x: print(c,rep,'FAILED',repr(x)[:200],flush=True); continue
            f=lambda v:'-' if v is None else f'{v:.0f}'
            print(f"bg={c[0]} {c[1]:7} GOGC={c[2]:<3} rep{rep} ops/s={o['ops_s']:.0f} marking={f(o['r_in'])} not={f(o['r_out'])} | cores user={o['user']:.2f} dedic={o['dedicated']:.2f} assist={o['assist']:.3f} idlemark={o['idle_mark']:.2f} idle={o['idle']:.2f} | gcs={o['gcs']} mark={o['mark']*100:.0f}% stw={o['stw']:.2f} | req p50={o['p50']:.2f} p99={o['p99']:.2f} p999={o['p999']:.1f} max={o['max']:.1f} svc50={o['svc50']:.2f} svc99={o['svc99']:.2f} | MB={o['sys_mb']}",flush=True)
