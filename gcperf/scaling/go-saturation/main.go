// gosat <trees> <background goroutines> <alloc|compute> <seconds>: requests at 300/s next to saturating background work.
package main

import ("encoding/json"; "math/rand"; "os"; "runtime"; "runtime/metrics"; "runtime/trace"; "fmt"; "net"; "encoding/binary"; "syscall"; "sort"; "strconv"; "sync"; "sync/atomic"; "time")

var t00 = time.Now()

type Node struct { a, b *Node; x, y int }

func build(d, x int) *Node { if d == 0 { return nil }; return &Node{build(d-1, 2*x), build(d-1, 2*x+1), x, 0} }
func total(n *Node) int { if n == nil { return 0 }; return n.x + total(n.a) + total(n.b) }

type Worker struct { slots []*Node; r *rand.Rand; sum int; ops atomic.Int64; gap atomic.Int64; _ [64]byte }
func (w *Worker) alloc() { t := build(10, w.sum&0xff); w.sum ^= total(t); if w.r.Intn(1000) < 200 { w.slots[w.r.Intn(len(w.slots))] = t } }
func (w *Worker) compute() { for i := 0; i < 4; i++ { w.sum ^= total(w.slots[0]) } } // about as long as alloc, no garbage

var names = []string{"/cpu/classes/gc/mark/assist:cpu-seconds", "/cpu/classes/gc/mark/dedicated:cpu-seconds", "/cpu/classes/gc/mark/idle:cpu-seconds", "/cpu/classes/gc/pause:cpu-seconds", "/cpu/classes/idle:cpu-seconds", "/cpu/classes/total:cpu-seconds", "/cpu/classes/user:cpu-seconds"}
func cpu() []float64 { s := make([]metrics.Sample, len(names)); for i := range s { s[i].Name = names[i] }; metrics.Read(s); o := make([]float64, len(s)); for i := range s { o[i] = s[i].Value.Float64() }; return o }

func main() {
	if os.Args[1] == "send" { send(); return }
	arg := func(i int) int { v, _ := strconv.Atoi(os.Args[i]); return v }
	trees, nb, secs := arg(1), arg(2), arg(4); alloc := os.Args[3] == "alloc"
	ws := make([]*Worker, nb+1)
	for i := range ws { n := trees / (nb + 1); w := &Worker{slots: make([]*Node, n), r: rand.New(rand.NewSource(int64(i + 1)))}; for j := range w.slots { w.slots[j] = build(10, j) }; ws[i] = w }
	var stop atomic.Bool; var wg sync.WaitGroup
	for _, w := range ws[1:] { wg.Add(1); go func(w *Worker) { defer wg.Done(); last := time.Now(); for !stop.Load() { if alloc { w.alloc() } else { w.compute() }; w.ops.Add(1); now := time.Now(); if g := int64(now.Sub(last)); g > w.gap.Load() { w.gap.Store(g) }; last = now } }(w) }
	time.Sleep(3 * time.Second) // let the pacer settle
	sum := func() (n int64) { for _, w := range ws[1:] { n += w.ops.Load() }; return }
	type B struct{ T float64; N int64 }
	bins := make([]B, 0, secs*600)
	if nb > 0 { go func() { for !stop.Load() { bins = append(bins, B{time.Since(t00).Seconds(), sum()}); time.Sleep(2 * time.Millisecond) } }() }
	runtime.GC(); c0 := cpu(); var m0, m1 runtime.MemStats; runtime.ReadMemStats(&m0); n0 := sum()
	tf, _ := os.Create(os.Getenv("TRACE")); if os.Getenv("NOTRACE") == "" { trace.Start(tf) }; fmt.Fprintln(os.Stderr, "FG", goid())
	type R struct{ due, s, e float64 }; rs := make([]R, 0, 4000)
	var conn net.Conn; if a := os.Getenv("NET"); a != "" { l, err := net.Listen("unix", a); if err != nil { panic(err) }; conn, _ = l.Accept(); var b [1]byte; b[0] = byte(secs); conn.Write(b[:]) }
	t0 := time.Now(); wall := t0.UnixNano(); fg := ws[0]; for _, w := range ws { w.gap.Store(0) }; r := rand.New(rand.NewSource(99)); due := t0; lat := make([]float64, 0, secs*400); svc := make([]float64, 0, secs*400)
	for { due = due.Add(time.Duration(r.ExpFloat64() * float64(time.Second) / 300)); if due.Sub(t0) > time.Duration(secs)*time.Second { break }
		if conn != nil { var b [8]byte; if _, err := conn.Read(b[:]); err != nil { break }; due = t0.Add(time.Duration(int64(binary.LittleEndian.Uint64(b[:])) - wall)) } else if d := time.Until(due); d > 0 { time.Sleep(d) }
		s := time.Now(); for i := 0; i < 10; i++ { fg.alloc() }
		e := time.Now(); rs = append(rs, R{float64(due.Sub(t0).Nanoseconds())/1e6, float64(s.Sub(t0).Nanoseconds())/1e6, float64(e.Sub(t0).Nanoseconds())/1e6}); lat = append(lat, float64(e.Sub(due).Nanoseconds())/1e6); svc = append(svc, float64(e.Sub(s).Nanoseconds())/1e6) }
	if os.Getenv("NOTRACE") == "" { trace.Stop() }; tf.Close(); json.NewEncoder(os.Stderr).Encode(func() (v [][3]float64) { for _, x := range rs { v = append(v, [3]float64{x.due, x.s, x.e}) }; return }())
	var top []R; prev := 0.0; for _, x := range rs { idle := x.s - max(prev, x.due); if x.e-x.s > 8 || idle > 8 { top = append(top, R{idle, x.e - x.s, x.s}) }; prev = x.e }
	for _, x := range top { fmt.Fprintf(os.Stderr, "STALL at=%.1f late_wake=%.1f in_request=%.1f\n", x.e, x.due, x.s) }
	held := 0.0; for _, w := range ws[1:] { held = max(held, float64(w.gap.Load())/1e6) }
	el := time.Since(t0).Seconds(); n1 := sum(); c1 := cpu(); runtime.ReadMemStats(&m1); stop.Store(true); wg.Wait()
	sort.Float64s(lat); sort.Float64s(svc); q := func(v []float64, p float64) float64 { return v[min(len(v)-1, int(p*float64(len(v))))] }
	o := map[string]any{"start": t0.Sub(t00).Seconds(), "el": el, "ops_s": float64(n1-n0) / el, "gcs": m1.NumGC - m0.NumGC, "sys_mb": m1.Sys >> 20, "p50": q(lat, .5), "p99": q(lat, .99), "p999": q(lat, .999), "max": q(lat, 1), "svc50": q(svc, .5), "svc99": q(svc, .99), "bins": bins, "held": held}
	for i, k := range []string{"assist", "dedicated", "idle_mark", "pause", "idle", "total", "user"} { o[k] = (c1[i] - c0[i]) / el }
	json.NewEncoder(os.Stdout).Encode(o)
}

func goid() string { b := make([]byte, 64); b = b[:runtime.Stack(b, false)]; return string(b[:20]) }

// The sender runs as its own process, so the collector cannot delay it.
func send() {
	var c net.Conn; var err error
	for i := 0; i < 600; i++ { if c, err = net.Dial("unix", os.Getenv("NET")); err == nil { break }; time.Sleep(50 * time.Millisecond) }
	var n [1]byte; c.Read(n[:]); r := rand.New(rand.NewSource(99)); due := time.Now(); end := due.Add(time.Duration(n[0]) * time.Second)
	for { due = due.Add(time.Duration(r.ExpFloat64() * float64(time.Second) / 300)); if due.After(end) { break }
		if d := time.Until(due); d > 0 { ts := syscall.NsecToTimespec(d.Nanoseconds()); syscall.Nanosleep(&ts, nil) }
		var b [8]byte; binary.LittleEndian.PutUint64(b[:], uint64(due.UnixNano())); c.Write(b[:]) }
	c.Close()
}
