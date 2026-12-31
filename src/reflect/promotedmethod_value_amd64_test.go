// Copyright 2026 The Go Authors. All rights reserved.
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

package reflect_test

import (
	"reflect"
	"runtime"
	"strconv"
	"testing"
	"unsafe"
)

type structOfValueTailReceiver struct {
	StructOfCompactInterface
}

type structOfValueRegReceiver struct {
	Lead int
	StructOfCompactInterface
	Float float64
}

type structOfValueStackReceiver struct {
	Padding [2]int
	StructOfCompactInterface
	Trailer *int
}

// The named receiver and the StructOf receiver have identical ABI layouts,
// but different types. Reinterpret only the function value, not its arguments,
// to exercise a typed call without registering an identical unnamed struct.
func structOfValueFunction[F any](m reflect.Method) F {
	fn := m.Func.Interface()
	words := *(*[2]unsafe.Pointer)(unsafe.Pointer(&fn))
	return *(*F)(unsafe.Pointer(&words[1]))
}

func structOfValueType(receiver reflect.Type) reflect.Type {
	fields := make([]reflect.StructField, receiver.NumField())
	for i := range fields {
		fields[i] = receiver.Field(i)
	}
	return reflect.StructOf(fields)
}

func TestStructOfInterfaceValueDispatch(t *testing.T) {
	if runtime.GOOS != "linux" {
		t.Skip("StructOf method thunks require linux/amd64")
	}
	pcs := make(map[uintptr]bool)
	for _, rt := range []reflect.Type{
		reflect.TypeFor[structOfValueTailReceiver](),
		reflect.TypeFor[structOfValueRegReceiver](),
		reflect.TypeFor[structOfValueStackReceiver](),
	} {
		t.Run(rt.Name(), func(t *testing.T) {
			typ := structOfValueType(rt)
			v := reflect.New(typ).Elem()
			value := structOfCompactValue{base: 10}
			if rt == reflect.TypeFor[structOfValueStackReceiver]() {
				v.FieldByName("StructOfCompactInterface").Set(reflect.ValueOf(&value))
			} else {
				v.FieldByName("StructOfCompactInterface").Set(reflect.ValueOf(value))
			}
			a, _ := typ.MethodByName("A")
			if pc := a.Func.Pointer(); pcs[pc] {
				t.Fatal("different value dispatch plans shared a PC")
			} else {
				pcs[pc] = true
			}
			kind := "bridge"
			if rt == reflect.TypeFor[structOfValueTailReceiver]() ||
				rt == reflect.TypeFor[structOfValueStackReceiver]() {
				kind = "tail"
			} else if rt == reflect.TypeFor[structOfValueRegReceiver]() {
				kind = "program"
			}
			gotStr := reflect.StructOfValueDispatchKind(a.Func.Pointer())
			if gotStr != kind {
				t.Fatalf("A dispatch = %q, want %q", gotStr, kind)
			}
			got := a.Func.Call([]reflect.Value{v, reflect.ValueOf(2)})[0].Int()
			if got != 12 {
				t.Fatalf("value A = %d, want 12", got)
			}
			got = int64(v.Interface().(StructOfCompactInterface).A(2))
			if got != 12 {
				t.Fatalf("interface A = %d, want 12", got)
			}
			mix, _ := typ.MethodByName("Mix")
			gotStr = reflect.StructOfValueDispatchKind(mix.Func.Pointer())
			if gotStr != "bridge" {
				t.Fatalf("Mix dispatch = %q, want bridge", gotStr)
			}
			p := new(int)
			*p = 11
			args := []reflect.Value{v}
			for i := 1; i <= 8; i++ {
				args = append(args, reflect.ValueOf(i))
			}
			args = append(args, reflect.ValueOf(1.25), reflect.ValueOf(2.75),
				reflect.ValueOf(p), reflect.ValueOf([2]int{12, 13}))
			results := mix.Func.Call(args)
			if results[0].Int() != 86 || results[1].Interface() != p ||
				results[2].Float() != 4 {
				t.Fatalf("value Mix = %v", results)
			}
			variadic, _ := typ.MethodByName("Variadic")
			got = variadic.Func.CallSlice([]reflect.Value{v,
				reflect.ValueOf([]int{2, 3})})[0].Int()
			if got != 15 {
				t.Fatalf("value Variadic = %d, want 15", got)
			}
			func() {
				defer func() {
					if got := recover(); got != "compact method panic" {
						t.Errorf("method panic = %v", got)
					}
				}()
				a.Func.Call([]reflect.Value{v, reflect.ValueOf(-1)})
			}()
			v.FieldByName("StructOfCompactInterface").SetZero()
			shouldPanic("nil interface value", func() {
				a.Func.Call([]reflect.Value{v, reflect.ValueOf(0)})
			})
		})
	}
}

type StructOfValueAccess interface {
	Exported(int) int
	notExported(int) int
}

type structOfValueAccessImpl int

func (v structOfValueAccessImpl) Exported(n int) int { return int(v) + n }
func (v structOfValueAccessImpl) notExported(n int) int {
	return int(v) + n + 100
}

func TestStructOfInterfaceValueUnexported(t *testing.T) {
	if runtime.GOOS != "linux" {
		t.Skip("StructOf method thunks require linux/amd64")
	}
	typ := reflect.StructOf([]reflect.StructField{{
		Name:      "StructOfValueAccess",
		Type:      reflect.TypeFor[StructOfValueAccess](),
		Anonymous: true,
	}})
	v := reflect.New(typ)
	v.Elem().Field(0).Set(reflect.ValueOf(structOfValueAccessImpl(100)))
	for _, receiver := range []reflect.Value{v.Elem(), v} {
		var x StructOfValueAccess
		reflect.ValueOf(&x).Elem().Set(receiver)
		if got := x.notExported(43); got != 243 {
			t.Fatalf("ordinary unexported method = %d, want 243", got)
		}
		if got := x.Exported(42); got != 142 {
			t.Fatalf("ordinary exported method = %d, want 142", got)
		}
		shouldPanic("unexported method", func() {
			reflect.ValueOf(&x).Elem().MethodByName("notExported").Call(
				[]reflect.Value{reflect.ValueOf(43)})
		})
	}
}

func TestStructOfInterfaceValueTypedNil(t *testing.T) {
	if runtime.GOOS != "linux" {
		t.Skip("StructOf method thunks require linux/amd64")
	}
	typ := reflect.StructOf([]reflect.StructField{
		{
			Name: "Padding",
			Type: reflect.TypeFor[[2]int](),
		}, {
			Name:      "StructOfCacheMethod",
			Type:      reflect.TypeFor[structOfCacheMethod](),
			Anonymous: true,
		},
	})
	v := reflect.New(typ).Elem()
	v.Field(1).Set(reflect.ValueOf((*structOfCompactNilValue)(nil)))
	m, _ := typ.MethodByName("CacheMethod")
	if got := m.Func.Call([]reflect.Value{v})[0].Int(); got != 99 {
		t.Fatalf("typed nil value method = %d, want 99", got)
	}
}

func BenchmarkStructOfInterfaceValueCall(b *testing.B) {
	if runtime.GOOS != "linux" {
		b.Skip("StructOf method thunks require linux/amd64")
	}
	impl := structOfCompactValue{base: 10}
	b.Run("tail", func(b *testing.B) {
		typ := structOfValueType(reflect.TypeFor[structOfValueTailReceiver]())
		m, _ := typ.MethodByName("A")
		fn := structOfValueFunction[func(structOfValueTailReceiver, int) int](m)
		v := structOfValueTailReceiver{impl}
		b.ReportAllocs()
		for b.Loop() {
			if fn(v, 2) != 12 {
				b.Fatal("incorrect result")
			}
		}
		context, moves, key := reflect.StructOfValueDispatchFootprint(
			m.Func.Pointer())
		b.ReportMetric(float64(context+moves+key), "context+B")
	})
	b.Run("stack-tail", func(b *testing.B) {
		typ := structOfValueType(reflect.TypeFor[structOfValueStackReceiver]())
		m, _ := typ.MethodByName("A")
		fn := structOfValueFunction[func(structOfValueStackReceiver, int) int](m)
		v := structOfValueStackReceiver{StructOfCompactInterface: impl}
		b.ReportAllocs()
		for b.Loop() {
			if fn(v, 2) != 12 {
				b.Fatal("incorrect result")
			}
		}
		context, moves, key := reflect.StructOfValueDispatchFootprint(
			m.Func.Pointer())
		b.ReportMetric(float64(context+moves+key), "context+B")
	})
}

type StructOfValueABI interface {
	Echo([3]*int, float32, complex64,
		struct{ _ [0]uint64 }) ([10]*int, float32, complex64)
}

type structOfValueABIImpl struct{}

func (structOfValueABIImpl) Echo(
	p [3]*int, f float32, c complex64, _ struct{ _ [0]uint64 },
) ([10]*int, float32, complex64) {
	structOfCompactGrow(32)
	runtime.GC()
	return [10]*int{p[0], p[1], p[2]}, f, c
}

func TestStructOfInterfaceValueStackResults(t *testing.T) {
	if runtime.GOOS != "linux" {
		t.Skip("StructOf method thunks require linux/amd64")
	}
	for _, kind := range []string{"tail", "register", "stack"} {
		t.Run(kind, func(t *testing.T) {
			padding := reflect.TypeFor[float64]()
			if kind == "stack" {
				padding = reflect.TypeFor[[2]int]()
			}
			fields := []reflect.StructField{{
				Name:      "StructOfValueABI",
				Type:      reflect.TypeFor[StructOfValueABI](),
				Anonymous: true,
			}}
			if kind != "tail" {
				fields = append([]reflect.StructField{{
					Name: "Padding",
					Type: padding,
				}}, fields...)
			}
			typ := reflect.StructOf(fields)
			v := reflect.New(typ).Elem()
			v.Field(len(fields) - 1).Set(reflect.ValueOf(structOfValueABIImpl{}))
			m, _ := typ.MethodByName("Echo")
			wantKind := "bridge"
			if kind == "tail" {
				wantKind = "tail"
			}
			gotStr := reflect.StructOfValueDispatchKind(m.Func.Pointer())
			if gotStr != wantKind {
				t.Fatalf("dispatch = %q, want %q", gotStr, wantKind)
			}
			p := [3]*int{new(int), new(int), new(int)}
			args := []reflect.Value{v, reflect.ValueOf(p),
				reflect.ValueOf(float32(1.25)),
				reflect.ValueOf(complex64(2 + 3i)),
				reflect.ValueOf(struct{ _ [0]uint64 }{})}
			out := m.Func.Call(args)
			want := [10]*int{p[0], p[1], p[2]}
			if out[0].Interface() != want || out[1].Float() != 1.25 ||
				out[2].Complex() != 2+3i {
				t.Fatalf("Echo = %v", out)
			}
		})
	}
}

type StructOfValueRecover interface {
	Recover()
}

type structOfValueRecoverImpl struct{ got *any }

func (r structOfValueRecoverImpl) Recover() { *r.got = recover() }

func TestStructOfInterfaceValueDeferredRecover(t *testing.T) {
	if runtime.GOOS != "linux" {
		t.Skip("StructOf method thunks require linux/amd64")
	}
	type receiver struct {
		Padding [2]int
		StructOfValueRecover
	}
	typ := structOfValueType(reflect.TypeFor[receiver]())
	m, _ := typ.MethodByName("Recover")
	fn := structOfValueFunction[func(receiver)](m)
	var got any
	v := receiver{StructOfValueRecover: structOfValueRecoverImpl{&got}}
	func() {
		defer fn(v)
		panic("value dispatch recovery")
	}()
	if got != "value dispatch recovery" {
		t.Fatalf("recover = %v", got)
	}
}

func TestStructOfInterfaceValueTailReuse(t *testing.T) {
	if runtime.GOOS != "linux" {
		t.Skip("StructOf method thunks require linux/amd64")
	}
	fields := []reflect.StructField{{
		Name:      "StructOfCompactInterface",
		Type:      reflect.TypeFor[StructOfCompactInterface](),
		Anonymous: true,
	}}
	var pc uintptr
	for i := range 3 {
		fields[0].Tag = reflect.StructTag(strconv.FormatUint(
			structOfCacheTestID.Add(1), 10))
		m, _ := reflect.StructOf(fields).MethodByName("A")
		if i == 0 {
			pc = m.Func.Pointer()
		} else if m.Func.Pointer() != pc {
			t.Fatal("equivalent tail plans did not share a PC")
		}
	}
}
