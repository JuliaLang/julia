# service suite's 1,200 MB/s setting with the default heap policy: 2 and 4 GC threads on 4 cores, one run at a time
import os, sys
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..")); sys.path.insert(0, ".")
import run as R
for seed in range(1, 5):
    for g in ((2, 4) if seed % 2 else (4, 2)):
        helper, *cpus = R.quietest(R.cpu_list("32-63"), 5)
        t = dict(arm="cimmix", rate=300, gcthreads=g, suite="service", seed=seed, id=f"service-d1200-g{g}-s{seed}", opts=dict(mode="service", live=128, demand="0:1200", seconds=3))
        r = R.run_once(t, f"{sys.argv[1]}/{t['id']}", cpus, helper); print(t["id"], r["failure"] or "ok", "foreign=%.3f sibling=%.3f" % (r["foreign"], r["sibling"]), flush=True)
