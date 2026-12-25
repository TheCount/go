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
	if got := StructOfThunkCount() - before; got != 2 {
		t.Fatalf("allocated %d thunks, want 2", got)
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
	if got := StructOfThunkCount() - before; got != 2 {
		t.Fatalf("repeated calls allocated %d thunks, want 2", got)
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
