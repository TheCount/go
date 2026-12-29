// Copyright 2026 The Go Authors. All rights reserved.
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

package reflect_test

import (
	. "reflect"
	"runtime"
	"strconv"
	"sync"
	"sync/atomic"
	"testing"
)

type structOfCacheMethod interface {
	CacheMethod() int
}

type structOfCacheValue int

func (v structOfCacheValue) CacheMethod() int { return int(v) }

var structOfCacheTestID atomic.Uint64

func BenchmarkStructOfInterfacePointerCall(b *testing.B) {
	if runtime.GOOS != "linux" || runtime.GOARCH != "amd64" {
		b.Skip("StructOf method thunks require linux/amd64")
	}
	typ := StructOf([]StructField{{
		Name:      "StructOfCacheMethod",
		Type:      TypeFor[structOfCacheMethod](),
		Anonymous: true,
	}})
	v := New(typ)
	v.Elem().Field(0).Set(ValueOf(structOfCacheValue(42)))
	x := v.Interface().(structOfCacheMethod)
	b.ReportAllocs()
	b.ResetTimer()
	for b.Loop() {
		if x.CacheMethod() != 42 {
			b.Fatal("incorrect method result")
		}
	}
}

func BenchmarkStructOfInterfaceTypes(b *testing.B) {
	if runtime.GOOS != "linux" || runtime.GOARCH != "amd64" {
		b.Skip("StructOf method thunks require linux/amd64")
	}
	fields := []StructField{{
		Name:      "StructOfCacheMethod",
		Type:      TypeFor[structOfCacheMethod](),
		Anonymous: true,
	}}
	b.ReportAllocs()
	for b.Loop() {
		fields[0].Tag = StructTag(strconv.FormatUint(
			structOfCacheTestID.Add(1), 10))
		StructOf(fields)
	}
}

func TestStructOfConcurrentMethodCache(t *testing.T) {
	if runtime.GOOS != "linux" || runtime.GOARCH != "amd64" {
		t.Skip("StructOf method thunks are currently supported only on linux/amd64")
	}

	fields := []StructField{
		{
			Name:    "structOfCacheMethod",
			PkgPath: "reflect",
			Type:    TypeFor[int](),
			Tag:     StructTag(strconv.FormatUint(structOfCacheTestID.Add(1), 10)),
		},
		{
			Name:      "StructOfCacheMethod",
			Type:      TypeFor[structOfCacheMethod](),
			Anonymous: true,
		},
	}
	const n = 64
	// Warm the shared pointer thunk using a distinct struct type.
	warm := append([]StructField(nil), fields...)
	warm[0].Tag += "warm"
	StructOf(warm)
	start := make(chan struct{})
	results := make([]Type, n)
	var wg sync.WaitGroup
	before := StructOfThunkCount()
	for i := range results {
		wg.Go(func() {
			<-start
			results[i] = StructOf(fields)
		})
	}
	close(start)
	wg.Wait()
	if got := StructOfThunkCount() - before; got != 1 {
		t.Fatalf("allocated %d thunks, want 1 value-receiver thunk", got)
	}
	for _, typ := range results {
		if typ != results[0] {
			t.Fatal("concurrent StructOf calls returned different types")
		}
	}
	v := New(results[0])
	v.Elem().Field(1).Set(ValueOf(structOfCacheValue(42)))
	if got := v.Interface().(structOfCacheMethod).CacheMethod(); got != 42 {
		t.Fatalf("promoted method returned %d, want 42", got)
	}
	for range n {
		if typ := StructOf(fields); typ != results[0] {
			t.Fatal("cached StructOf call returned a different type")
		}
	}
	if got := StructOfThunkCount() - before; got != 1 {
		t.Fatalf("repeated calls allocated %d thunks, want 1", got)
	}
}

func TestStructOfInterfacePointerReuse(t *testing.T) {
	if runtime.GOOS != "linux" || runtime.GOARCH != "amd64" {
		t.Skip("StructOf method thunks require linux/amd64")
	}
	fields := []StructField{
		{
			Name: "Padding",
			Type: ArrayOf(257+int(structOfCacheTestID.Add(1))*16, TypeFor[byte]()),
		}, {
			Name:      "StructOfCacheMethod",
			Type:      TypeFor[structOfCacheMethod](),
			Anonymous: true,
		},
	}
	before := StructOfThunkCount()
	const n = 32
	pcs := make([]uintptr, n)
	var wg sync.WaitGroup
	for i := range pcs {
		wg.Go(func() {
			fs := append([]StructField(nil), fields...)
			fs[0].Tag = StructTag(strconv.FormatUint(structOfCacheTestID.Add(1), 10))
			pcs[i] = PointerTo(StructOf(fs)).Method(0).Func.Pointer()
		})
	}
	wg.Wait()
	pc := pcs[0]
	for _, got := range pcs {
		if got != pc {
			t.Fatalf("pointer thunk = %#x, want shared %#x", got, pc)
		}
	}
	if got := StructOfThunkCount() - before; got != n+1 {
		t.Fatalf("allocated %d thunks, want %d value thunks and 1 pointer thunk",
			got, n)
	}
	if got := PointerTo(StructOf(fields)).Method(0).Func.Pointer(); got != pc {
		t.Fatal("warm cache did not reuse pointer thunk")
	}
	fields[0].Type = ArrayOf(fields[0].Type.Len()+8, TypeFor[byte]())
	if got := PointerTo(StructOf(fields)).Method(0).Func.Pointer(); got == pc {
		t.Fatal("different field offsets reused the same thunk")
	}
}

type structOfTooManyMethodArgs interface {
	A()
	Z(
		int, int, int, int, int, int, int, int, int, int,
		int, int, int, int, int, int, int, int, int, int,
		int, int, int, int, int, int, int, int, int, int,
		int, int, int, int, int, int, int, int, int, int,
		int, int, int, int, int, int, int, int, int, int,
		int, int, int, int, int, int, int, int, int, int,
		int, int, int, int, int, int, int, int, int, int,
		int, int, int, int, int, int, int, int, int, int,
		int, int, int, int, int, int, int, int, int, int,
		int, int, int, int, int, int, int, int, int, int,
		int, int, int, int, int, int, int, int, int, int,
		int, int, int, int, int, int, int, int, int, int,
		int, int, int, int, int, int, int, int, /* 128 */
	)
}

func TestStructOfMethodPanicDoesNotAllocateThunks(t *testing.T) {
	before := StructOfThunkCount()
	defer func() {
		const expect = "reflect.StructOf: too many method arguments"
		if got := recover(); got != expect {
			t.Errorf("panic = %v, want %v", got, expect)
		}
		if got := StructOfThunkCount() - before; got != 0 {
			t.Errorf("allocated %d thunks before panicking, want 0", got)
		}
	}()
	StructOf([]StructField{
		{
			Name:      "StructOfTooManyMethodArgs",
			Type:      TypeFor[structOfTooManyMethodArgs](),
			Anonymous: true,
		},
	})
}
