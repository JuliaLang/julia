"""Runs the float-256 setting on a build with mac-packets.patch and prints each marking packet.   usage: mac-packets.py TREE_PREFIX OUT_DIR"""
import sys,os,struct,collections,statistics as st
sys.path.insert(0,os.path.join(os.path.dirname(os.path.abspath(__file__)),".."))
import run_sweeps as S, run_mmu as R
R.TREES,OUT=sys.argv[1:3]
base=next(t for t in S.suites()["envelope"] if t["arm"]=="cimmix" and t["float_mb"]==256)
ORI={0:"roots",1:"satb",2:"overflow"}
for k,s in((0,1),(1,1),(0,2),(1,2)):
    n=f"k{k}-s{s}"; r=S.run_once(dict(base,suite="envelope",seed=s,id=n,gcthreads=2,opts=dict(base["opts"],keep=k)),f"{OUT}/{n}")
    E=sorted(struct.iter_unpack("<QIIQQ",open(f"{OUT}/{n}/trace.bin","rb").read()),key=lambda e:e[0])
    ph="idle";c=None;out=[];last={}
    for t,kd,tid,a,b in E:
        if kd==1:
            if ph=="conc": ph="final"; c["arm"]=t
            else: ph="other"
        elif kd==7:
            if ph=="final": c["stop"]=(t-c["arm"])/1e6; out.append(c)
            ph="conc" if b else "idle"; c=dict(rel=t,p=[],req=None) if b else None
        elif kd==14 and ph=="conc" and c["req"] is None: c["req"]=t
        elif kd==21: last[tid]=(t,a,b,ph,c)
        elif kd==22 and tid in last:
            t1,d,b1,ph1,c1=last.pop(tid)
            if c1 and ph1 in("conc","final"): c1["p"].append((ph1,ORI[b1>>56],(t1-d-c1["rel"])/1e6,d/1e6,b1&0xffffffffff,(b1>>40)&0xffff,a))
    L=[c for c in out if c["stop"]>20];Q=[c for c in out if c["stop"]<=20]
    print("==",n,r["rejected"] or "ok","long",len(L),"short",len(Q))
    for nm,G in(("long",L),("short",Q)):
        if not G: continue
        agg=collections.Counter()
        for c in G:
            for p in c["p"]: agg[p[0],p[1]]+=p[3]/len(G); agg[p[0],p[1],"n"]+=1/len(G)
        print(nm,{" ".join(k):(round(v,1),round(agg[k+("n",)],1)) for k,v in agg.items() if len(k)==2},"(ms, packets per cycle)")
        c=G[len(G)//2]; print("  example: request %.3f arm %.1f stop %.1f"%((c["req"]-c["rel"])/1e6,(c["arm"]-c["rel"])/1e6,c["stop"]))
        for p in sorted(c["p"],key=lambda p:p[2]):
            if p[3]>.05 or p[5]: print("    %-5s %-8s start %7.2f dur %6.2f initial %6d spilled %d newly marked %d"%p)
