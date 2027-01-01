package main

import ("encoding/json"; "encoding/binary"; "fmt"; "math"; "os"; "runtime"; "runtime/debug"; "runtime/metrics"; "sort"; "strconv"; "strings"; "syscall"; "time")

type Node struct { a, b *Node; x, y int }

func build(d, x int) *Node { if d == 0 { return nil }; return &Node{build(d-1, 2*x), build(d-1, 2*x+1), x, 0} }
func total(n *Node) int { if n == nil { return 0 }; return n.x + total(n.a) + total(n.b) }

var slots []*Node
var rng uint64 = 0x9e3779b97f4a7c15
var survive, sum int

func rnd(n int) int { s := rng; s ^= s << 13; s ^= s >> 7; s ^= s << 17; rng = s; return int((s >> 1) % uint64(n)) }
func setup(trees, s int) { v := make([]*Node, trees); for i := range v { v[i] = build(10, i+1) }; slots = v; survive = s }
func op() { t := build(10, sum&0xff); sum ^= total(t); if rnd(1000) < survive { slots[rnd(len(slots))] = t } }

func cpu() float64 { var r syscall.Rusage; syscall.Getrusage(0, &r); f := func(t syscall.Timeval) float64 { return float64(t.Sec) + float64(t.Usec)/1e6 }; return f(r.Utime) + f(r.Stime) }
func read(name string) metrics.Value { s := []metrics.Sample{{Name: name}}; metrics.Read(s); return s[0].Value }

func run(rate, secs int) ([]float64, float64) {
	d := make([]float64, 0, 5000000); t0 := time.Now(); fin := t0.Add(time.Duration(secs) * time.Second); last := t0
	ms := func(x time.Duration) float64 { return float64(x.Nanoseconds()) / 1e6 }
	if rate == 0 { for last.Before(fin) { op(); t := time.Now(); d = append(d, ms(t.Sub(last))); last = t }
	} else { gap := time.Second / time.Duration(rate); for due := t0; due.Before(fin); due = due.Add(gap) { for time.Now().Before(due) {}; op(); d = append(d, ms(time.Since(due))) } }
	return d, time.Since(t0).Seconds()
}

var sfd int
func sched() (int64, int64) { if sfd < 0 { return 0, 0 }; var b [96]byte; n, _ := syscall.Pread(sfd, b[:], 0); var v [2]int64; k := 0; for _, c := range b[:n] { if c == ' ' { k++; if k == 2 { break }; continue }; v[k] = v[k]*10 + int64(c-'0') }; return v[0], v[1] }

func main() {
	runtime.LockOSThread(); sfd, _ = syscall.Open("/proc/thread-self/schedstat", 0, 0)
	if os.Getenv("ATTR") != "" {
		arg := func(i int) int { v, _ := strconv.Atoi(os.Args[i]); return v }
		setup(arg(1), arg(2)); for i := 0; i < 8000; i++ { op() }
		type S struct{ d, cpu, wait, sleep float64 }; slow := make([]S, 0, 100000); all := make([]float64, 6000000); on := make([]float64, 6000000); for i := range all { all[i] = 1; on[i] = 1 }; all = all[:0]; on = on[:0]; idle := os.Getenv("IDLE") != ""; runtime.GC()
		p0 := read("/sched/pauses/total/gc:seconds").Float64Histogram(); c0 := append([]uint64{}, p0.Counts...)
		t0 := time.Now(); r0, w0 := sched(); last := t0
		for time.Since(t0) < time.Duration(arg(4))*time.Second { if idle { for x := time.Now(); time.Since(x) < 25*time.Microsecond; {} } else { op() }; r1, w1 := sched(); t := time.Now(); d := float64(t.Sub(last).Nanoseconds())/1e6; c, w := float64(r1-r0)/1e6, float64(w1-w0)/1e6; all = append(all, d); on = append(on, d-w); if d > 1 { slow = append(slow, S{d, c, w, d - c - w}) }; r0, w0, last = r1, w1, t }
		p1 := read("/sched/pauses/total/gc:seconds").Float64Histogram(); np, mx := uint64(0), 0.0; for i := range p1.Counts { if x := p1.Counts[i] - c0[i]; x > 0 { np += x; mx = p1.Buckets[i+1] * 1e3 } }
		if f := os.Getenv("DUMP"); f != "" { fmt.Println("gcs", np/2); h, _ := os.Create(f); binary.Write(h, binary.LittleEndian, all); binary.Write(h, binary.LittleEndian, on); h.Close() }
		sort.Slice(slow, func(i, j int) bool { return slow[i].d > slow[j].d }); sort.Float64s(all); sort.Float64s(on)
		fmt.Printf("ops %d  over1ms %d  max %.2f  max without OS wait %.2f  STW pauses %d, longest <= %.3f ms\n", len(all), len(slow), all[len(all)-1], on[len(on)-1], np, mx)
		for i := 0; i < 5 && i < len(slow); i++ { fmt.Printf("   op %.2f ms = running %.2f + waiting for a core %.2f + asleep %.2f\n", slow[i].d, slow[i].cpu, slow[i].wait, slow[i].sleep) }
		return
	}
	arg := func(i int) int { v, _ := strconv.Atoi(os.Args[i]); return v }
	setup(arg(1), arg(2)); for i := 0; i < 8000; i++ { op() }
	var g0, g1 debug.GCStats; debug.ReadGCStats(&g0); a0 := read("/cpu/classes/gc/mark/assist:cpu-seconds").Float64(); w0 := read("/cpu/classes/gc/total:cpu-seconds").Float64(); c0 := cpu()
	d, el := run(arg(3), arg(4)); c := cpu() - c0
	debug.ReadGCStats(&g1); runtime.GC(); a1 := read("/cpu/classes/gc/mark/assist:cpu-seconds").Float64(); w1 := read("/cpu/classes/gc/total:cpu-seconds").Float64()
	n := len(d); sort.Float64s(d); q := func(p float64) float64 { return d[int(math.Min(float64(n-1), p*float64(n)))] }
	late := 0; for _, x := range d { if x > 16.7 { late++ } }
	st, _ := os.ReadFile("/proc/self/status"); rss := 0; for _, l := range strings.Split(string(st), "\n") { if strings.HasPrefix(l, "VmHWM:") { fmt.Sscanf(l, "VmHWM: %d", &rss) } }
	maxp := 0.0; k := int(g1.NumGC - g0.NumGC); for i := 0; i < k && i < len(g1.Pause); i++ { maxp = math.Max(maxp, float64(g1.Pause[i].Nanoseconds())/1e6) }
	json.NewEncoder(os.Stdout).Encode(map[string]any{"ops_s": int(float64(n) / el), "p50": q(.5), "p99": q(.99), "p999": q(.999), "max": d[n-1], "late16": float64(late) / float64(n), "cpu": c / el, "peak_rss_mb": rss / 1024, "gcs": k, "max_stw_ms": maxp, "assist_cpu_s": a1 - a0, "gc_cpu_s": w1 - w0})
}
