// Copyright 2026 The Go Authors. All rights reserved.
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

package reflect_test

import (
	"reflect"
	"runtime"
	"strconv"
	"sync"
	"testing"
)

type structOfProgramPacked struct {
	A uint8
	B uint16
	C uint32
	D uint64
	E *int
	F bool
	G int32
	H int
}

type StructOfProgramPacked interface {
	Packed(structOfProgramPacked) (int64, *int)
}

type structOfProgramPackedImpl struct{}

func (structOfProgramPackedImpl) Packed(v structOfProgramPacked) (int64, *int) {
	structOfCompactGrow(32)
	runtime.GC()
	if !v.F {
		panic("missing bool")
	}
	return int64(v.A) + int64(v.B) + int64(v.C) + int64(v.D) + int64(*v.E) + int64(v.G) + int64(v.H), v.E
}

type structOfProgramMixed struct {
	A, B, C, D, E, F, G int
	X, Y                float32
}

type StructOfProgramMixed interface {
	Mixed(float32, structOfProgramMixed, int) (float32, int)
}

type structOfProgramMixedImpl struct{}

func (structOfProgramMixedImpl) Mixed(first float32, v structOfProgramMixed, last int) (float32, int) {
	return first + v.X + v.Y, v.A + v.B + v.C + v.D + v.E + v.F + v.G + last
}

type StructOfProgramStack interface {
	Eval(int, float32) float32
}

type structOfProgramStackImpl struct{}

func (*structOfProgramStackImpl) Eval(n int, f float32) float32 {
	structOfCompactGrow(32)
	runtime.GC()
	return float32(n) + f
}

func TestStructOfInterfaceProgramStackReceiver(t *testing.T) {
	if runtime.GOOS != "linux" {
		t.Skip("StructOf method thunks require linux/amd64")
	}
	type receiver struct {
		Padding [2]int
		StructOfProgramStack
	}
	typ := structOfValueType(reflect.TypeFor[receiver]())
	v := reflect.New(typ).Elem()
	v.Field(1).Set(reflect.ValueOf(new(structOfProgramStackImpl)))
	m, _ := typ.MethodByName("Eval")
	if got := reflect.StructOfValueDispatchKind(m.Func.Pointer()); got != "program" {
		t.Fatalf("dispatch = %s, want program", got)
	}
	if got := m.Func.Call([]reflect.Value{v, reflect.ValueOf(3), reflect.ValueOf(float32(1.25))})[0].Float(); got != 4.25 {
		t.Fatalf("reflected Eval = %g", got)
	}
	fn := structOfValueFunction[func(receiver, int, float32) float32](m)
	if got := fn(receiver{StructOfProgramStack: new(structOfProgramStackImpl)}, 3, 1.25); got != 4.25 {
		t.Fatalf("Eval = %g", got)
	}
}

type StructOfProgramResults interface {
	Matching([2]byte, uint8) [2]*int
	Mismatch(structOfTailSeven, int) [2]*int
}

type structOfProgramResultsImpl struct{ p *int }

func (v structOfProgramResultsImpl) Matching(tag [2]byte, n uint8) [2]*int {
	if tag != [2]byte{3, 4} || n != 5 {
		panic("incorrect stack argument")
	}
	runtime.GC()
	return [2]*int{v.p, v.p}
}

func (v structOfProgramResultsImpl) Mismatch(_ structOfTailSeven, _ int) [2]*int {
	return [2]*int{v.p, v.p}
}

func TestStructOfInterfaceProgramStackResults(t *testing.T) {
	if runtime.GOOS != "linux" {
		t.Skip("StructOf method thunks require linux/amd64")
	}
	type receiver struct {
		StructOfProgramResults
		A, B, C, D, E, F, G int
	}
	typ := structOfValueType(reflect.TypeFor[receiver]())
	v := reflect.New(typ).Elem()
	p := new(int)
	v.Field(0).Set(reflect.ValueOf(structOfProgramResultsImpl{p}))
	m, _ := typ.MethodByName("Matching")
	if got := reflect.StructOfValueDispatchKind(m.Func.Pointer()); got != "program" {
		t.Fatalf("matching stack results dispatch = %s", got)
	}
	got := m.Func.Call([]reflect.Value{v, reflect.ValueOf([2]byte{3, 4}), reflect.ValueOf(uint8(5))})
	if got[0].Interface() != [2]*int{p, p} {
		t.Fatalf("Matching = %v", got)
	}
	m, _ = typ.MethodByName("Mismatch")
	if got := reflect.StructOfValueDispatchKind(m.Func.Pointer()); got != "bridge" {
		t.Fatalf("mismatched stack results dispatch = %s", got)
	}
	got = m.Func.Call([]reflect.Value{v, reflect.ValueOf(structOfTailSeven{}), reflect.ValueOf(0)})
	if got[0].Interface() != [2]*int{p, p} {
		t.Fatalf("Mismatch = %v", got)
	}
}

func TestStructOfInterfaceProgramPacked(t *testing.T) {
	if runtime.GOOS != "linux" {
		t.Skip("StructOf method thunks require linux/amd64")
	}
	typ := reflect.StructOf([]reflect.StructField{
		{Name: "Lead", Type: reflect.TypeFor[int]()},
		{Name: "StructOfProgramPacked", Type: reflect.TypeFor[StructOfProgramPacked](), Anonymous: true},
	})
	v := reflect.New(typ).Elem()
	v.Field(1).Set(reflect.ValueOf(structOfProgramPackedImpl{}))
	m, _ := typ.MethodByName("Packed")
	if got := reflect.StructOfValueDispatchKind(m.Func.Pointer()); got != "program" {
		t.Fatalf("dispatch = %s, want program", got)
	}
	p := new(int)
	*p = 11
	input := structOfProgramPacked{1, 2000, 300000, 40000000, p, true, -7, 9}
	out := m.Func.Call([]reflect.Value{v, reflect.ValueOf(input)})
	if got := out[0].Int(); got != 40302014 || out[1].Interface() != p {
		t.Fatalf("Packed = %v", out)
	}
	type receiver struct {
		Lead int
		StructOfProgramPacked
	}
	fn := structOfValueFunction[func(receiver, structOfProgramPacked) (int64, *int)](m)
	if got, ptr := fn(receiver{StructOfProgramPacked: structOfProgramPackedImpl{}}, input); got != 40302014 || ptr != p {
		t.Fatalf("typed Packed = (%d, %p)", got, ptr)
	}
	v.Field(1).SetZero()
	shouldPanic("nil interface value", func() {
		m.Func.Call([]reflect.Value{v, reflect.ValueOf(input)})
	})
}

func TestStructOfInterfaceProgramEncodingBounds(t *testing.T) {
	for _, size := range []uint32{1, 2, 4, 8} {
		if op, ok := reflect.StructOfProgramStackOperand(255, size); !ok || len(op) != 2 || op[1] != 255 {
			t.Errorf("offset 255, width %d: %v, %v", size, op, ok)
		}
		if _, ok := reflect.StructOfProgramStackOperand(256, size); ok {
			t.Errorf("offset 256, width %d was accepted", size)
		}
	}
	for _, size := range []uint32{0, 3, 16} {
		if _, ok := reflect.StructOfProgramStackOperand(0, size); ok {
			t.Errorf("unsupported width %d was accepted", size)
		}
	}
}

func TestStructOfInterfaceProgramMixed(t *testing.T) {
	if runtime.GOOS != "linux" {
		t.Skip("StructOf method thunks require linux/amd64")
	}
	typ := reflect.StructOf([]reflect.StructField{
		{Name: "Lead", Type: reflect.TypeFor[int]()},
		{Name: "StructOfProgramMixed", Type: reflect.TypeFor[StructOfProgramMixed](), Anonymous: true},
	})
	v := reflect.New(typ).Elem()
	v.Field(1).Set(reflect.ValueOf(structOfProgramMixedImpl{}))
	m, _ := typ.MethodByName("Mixed")
	if got := reflect.StructOfValueDispatchKind(m.Func.Pointer()); got != "program" {
		t.Fatalf("dispatch = %s, want program", got)
	}
	input := structOfProgramMixed{1, 2, 3, 4, 5, 6, 7, 1.25, 2.5}
	out := m.Func.Call([]reflect.Value{v, reflect.ValueOf(float32(4)), reflect.ValueOf(input), reflect.ValueOf(8)})
	if out[0].Float() != 7.75 || out[1].Int() != 36 {
		t.Fatalf("Mixed = %v", out)
	}
}

func TestStructOfInterfaceProgramDeferredRecover(t *testing.T) {
	if runtime.GOOS != "linux" {
		t.Skip("StructOf method thunks require linux/amd64")
	}
	type receiver struct {
		Padding float64
		StructOfValueRecover
	}
	typ := structOfValueType(reflect.TypeFor[receiver]())
	m, _ := typ.MethodByName("Recover")
	if got := reflect.StructOfValueDispatchKind(m.Func.Pointer()); got != "program" {
		t.Fatalf("dispatch = %s, want program", got)
	}
	fn := structOfValueFunction[func(receiver)](m)
	var got any
	v := receiver{StructOfValueRecover: structOfValueRecoverImpl{&got}}
	func() {
		defer fn(v)
		panic("program recovery")
	}()
	if got != "program recovery" {
		t.Fatalf("recover = %v", got)
	}
}

func TestStructOfInterfaceProgramReuse(t *testing.T) {
	if runtime.GOOS != "linux" {
		t.Skip("StructOf method thunks require linux/amd64")
	}
	fields := []reflect.StructField{
		{Name: "Lead", Type: reflect.TypeFor[int]()},
		{Name: "StructOfProgramPacked", Type: reflect.TypeFor[StructOfProgramPacked](), Anonymous: true},
	}
	const n = 24
	pcs := make([]uintptr, n)
	var wg sync.WaitGroup
	for i := range pcs {
		wg.Go(func() {
			fs := append([]reflect.StructField(nil), fields...)
			fs[0].Tag = reflect.StructTag(strconv.FormatUint(structOfCacheTestID.Add(1), 10))
			m, _ := reflect.StructOf(fs).MethodByName("Packed")
			pcs[i] = m.Func.Pointer()
		})
	}
	wg.Wait()
	for _, pc := range pcs {
		if pc != pcs[0] {
			t.Fatal("identical programs did not share a thunk")
		}
	}
	method := uint32(structOfCacheTestID.Add(1)) | 1<<31
	before := reflect.StructOfThunkCount()
	for i := range pcs {
		wg.Go(func() {
			pcs[i] = reflect.StructOfProgramInternSynthetic(method)
		})
	}
	wg.Wait()
	for _, pc := range pcs {
		if pc != pcs[0] {
			t.Fatal("cold concurrent programs did not share a thunk")
		}
	}
	if got := reflect.StructOfThunkCount() - before; got != 1 {
		t.Fatalf("cold concurrent programs allocated %d thunks, want 1", got)
	}
	a, b, found := reflect.StructOfProgramCollisionLookup()
	if a != 1 || b != 2 || found {
		t.Fatal("full-program collision lookup failed")
	}
}

func TestStructOfInterfaceProgramWorkload(t *testing.T) {
	if runtime.GOOS != "linux" {
		t.Skip("StructOf method thunks require linux/amd64")
	}
	receivers := []reflect.Type{
		reflect.TypeFor[structOfValueTailReceiver](),
		reflect.TypeFor[structOfValueRegReceiver](),
		reflect.TypeFor[structOfValueStackReceiver](),
	}
	counts := make(map[string]int)
	unique := make(map[string]map[uintptr]bool)
	for _, receiver := range receivers {
		typ := structOfValueType(receiver)
		for i := 0; i < typ.NumMethod(); i++ {
			pc := typ.Method(i).Func.Pointer()
			kind := reflect.StructOfValueDispatchKind(pc)
			counts[kind]++
			if unique[kind] == nil {
				unique[kind] = make(map[uintptr]bool)
			}
			unique[kind][pc] = true
		}
	}
	t.Logf("three existing reflect test receiver layouts: generated methods fixed=%d program=%d bridge=%d; distinct PCs fixed=%d program=%d bridge=%d",
		counts["tail"], counts["program"], counts["bridge"], len(unique["tail"]), len(unique["program"]), len(unique["bridge"]))
	if counts["tail"]+counts["program"]+counts["bridge"] != 9 {
		t.Fatal("some method entry points were not classified")
	}
}

func BenchmarkStructOfInterfaceProgram(b *testing.B) {
	if runtime.GOOS != "linux" {
		b.Skip("StructOf method thunks require linux/amd64")
	}
	type receiver struct {
		Lead int
		StructOfTailNonuniform
	}
	typ := structOfValueType(reflect.TypeFor[receiver]())
	m, _ := typ.MethodByName("Nonuniform")
	fn := structOfValueFunction[func(receiver, structOfTailSeven, int) int](m)
	v := receiver{StructOfTailNonuniform: structOfTailNonuniformImpl{}}
	args := structOfTailSeven{1, 2, 3, 4, 5, 6, 7}
	b.ReportAllocs()
	for b.Loop() {
		if fn(v, args, 8) != 36 {
			b.Fatal("incorrect result")
		}
	}
	context, moves, program := reflect.StructOfValueDispatchFootprint(m.Func.Pointer())
	b.ReportMetric(float64(context+moves+program), "context+program-B")
}

func BenchmarkStructOfProgramInternRetained(b *testing.B) {
	if runtime.GOOS != "linux" {
		b.Skip("StructOf method thunks require linux/amd64")
	}
	var before, after runtime.MemStats
	runtime.GC()
	runtime.ReadMemStats(&before)
	b.ResetTimer()
	for b.Loop() {
		reflect.StructOfProgramInternSynthetic(uint32(structOfCacheTestID.Add(1)))
	}
	b.StopTimer()
	runtime.GC()
	runtime.ReadMemStats(&after)
	if after.HeapAlloc >= before.HeapAlloc {
		b.ReportMetric(float64(after.HeapAlloc-before.HeapAlloc)/float64(b.N), "retained-heap-B/op")
	}
}
