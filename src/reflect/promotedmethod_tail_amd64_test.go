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

type StructOfTailFamily interface {
	A() int
	B([2]int) int
	R1(int8) int
	R2(int8, int16) int
	R3(int8, int16, int32) int
	R4(int8, int16, int32, int64) int
	R5(int8, int16, int32, int64, uintptr) int
	R6(int8, int16, int32, int64, uintptr, *int) int
	R7(int8, int16, int32, int64, uintptr, *int, uint8) int
}

type structOfTailFamilyImpl struct{ base int }

func (v *structOfTailFamilyImpl) A() int {
	structOfCompactGrow(32)
	runtime.GC()
	return v.base
}
func (v *structOfTailFamilyImpl) B(p [2]int) int {
	return v.A() + p[0] + 2*p[1]
}
func (v *structOfTailFamilyImpl) R1(a int8) int {
	return v.A() + int(a)
}
func (v *structOfTailFamilyImpl) R2(a int8, b int16) int {
	return v.R1(a) + 2*int(b)
}
func (v *structOfTailFamilyImpl) R3(a int8, b int16, c int32) int {
	return v.R2(a, b) + 3*int(c)
}
func (v *structOfTailFamilyImpl) R4(a int8, b int16, c int32, d int64) int {
	return v.R3(a, b, c) + 4*int(d)
}
func (v *structOfTailFamilyImpl) R5(
	a int8, b int16, c int32, d int64, e uintptr,
) int {
	return v.R4(a, b, c, d) + 5*int(e)
}
func (v *structOfTailFamilyImpl) R6(
	a int8, b int16, c int32, d int64, e uintptr, f *int,
) int {
	return v.R5(a, b, c, d, e) + 6*(*f)
}
func (v *structOfTailFamilyImpl) R7(
	a int8, b int16, c int32, d int64, e uintptr, f *int, g uint8,
) int {
	return v.R6(a, b, c, d, e, f) + 7*int(g)
}

func structOfTailFields(r, k int) []reflect.StructField {
	var fields []reflect.StructField
	for i := range k {
		fields = append(fields, reflect.StructField{
			Name: "Lead" + strconv.Itoa(i),
			Type: reflect.TypeFor[int8](),
		})
	}
	fields = append(fields, reflect.StructField{
		Name:      "StructOfTailFamily",
		Type:      reflect.TypeFor[StructOfTailFamily](),
		Anonymous: true,
	})
	for i := 0; i < r-k-2; i++ {
		fields = append(fields, reflect.StructField{
			Name: "Trail" + strconv.Itoa(i),
			Type: reflect.TypeFor[uint16](),
		})
	}
	return fields
}

func TestStructOfInterfaceTailFamily(t *testing.T) {
	if runtime.GOOS != "linux" {
		t.Skip("StructOf method thunks require linux/amd64")
	}
	seen := make(map[uintptr]bool)
	for r := 2; r <= 9; r++ {
		for k := 0; k < r-1; k++ {
			t.Run(strconv.Itoa(r)+"/"+strconv.Itoa(k), func(t *testing.T) {
				fields := structOfTailFields(r, k)
				var wg sync.WaitGroup
				types := make([]reflect.Type, 4)
				for i := range types {
					wg.Go(func() {
						fs := append([]reflect.StructField(nil), fields...)
						fs[0].Tag = reflect.StructTag(
							strconv.FormatUint(structOfCacheTestID.Add(1), 10))
						types[i] = reflect.StructOf(fs)
					})
				}
				wg.Wait()
				a, _ := types[0].MethodByName("A")
				if reflect.StructOfValueDispatchKind(a.Func.Pointer()) != "tail" {
					t.Fatal("register receiver did not select a tail")
				}
				if seen[a.Func.Pointer()] {
					t.Fatal("different register selectors shared a thunk")
				}
				seen[a.Func.Pointer()] = true
				for _, typ := range types[1:] {
					m, _ := typ.MethodByName("A")
					if m.Func.Pointer() != a.Func.Pointer() {
						t.Fatal("equivalent selectors did not share a thunk")
					}
				}
				v := reflect.New(types[0]).Elem()
				for i := range k {
					v.Field(i).SetInt(-7)
				}
				v.Field(k).Set(reflect.ValueOf(&structOfTailFamilyImpl{base: 100}))
				if got := a.Func.Call([]reflect.Value{v})[0].Int(); got != 100 {
					t.Fatalf("A = %d", got)
				}
				b, _ := types[0].MethodByName("B")
				if reflect.StructOfValueDispatchKind(b.Func.Pointer()) != "tail" {
					t.Fatal("unchanged stack argument did not select a tail")
				}
				got := b.Func.Call(
					[]reflect.Value{v, reflect.ValueOf([2]int{3, 4})})[0].Int()
				if got != 111 {
					t.Fatalf("B = %d", got)
				}
				if n := 9 - r; n > 0 {
					args := []reflect.Value{v, reflect.ValueOf(int8(1)),
						reflect.ValueOf(int16(2)), reflect.ValueOf(int32(3)),
						reflect.ValueOf(int64(4)), reflect.ValueOf(uintptr(5))}
					p := new(int)
					*p = 6
					args = append(args, reflect.ValueOf(p), reflect.ValueOf(uint8(7)))
					m, _ := types[0].MethodByName("R" + strconv.Itoa(n))
					if reflect.StructOfValueDispatchKind(m.Func.Pointer()) != "tail" {
						t.Fatal("uniform register shift did not select a tail")
					}
					want := 100
					for i := 1; i <= n; i++ {
						want += i * i
					}
					if got := m.Func.Call(args[:n+1])[0].Int(); got != int64(want) {
						t.Fatalf("R%d = %d, want %d", n, got, want)
					}
				} else {
					m, _ := types[0].MethodByName("R1")
					if reflect.StructOfValueDispatchKind(m.Func.Pointer()) != "program" {
						t.Fatal("stack-to-register transition did not select a program")
					}
				}
				v.Field(k).SetZero()
				shouldPanic("nil interface value",
					func() { a.Func.Call([]reflect.Value{v}) })
			})
		}
	}
}

type structOfTailSeven struct{ A, B, C, D, E, F, G int }

type StructOfTailNonuniform interface {
	Nonuniform(structOfTailSeven, int) int
}

type structOfTailNonuniformImpl struct{}

func (structOfTailNonuniformImpl) Nonuniform(v structOfTailSeven, n int) int {
	return v.A + v.B + v.C + v.D + v.E + v.F + v.G + n
}

func TestStructOfInterfaceTailNonuniform(t *testing.T) {
	if runtime.GOOS != "linux" {
		t.Skip("StructOf method thunks require linux/amd64")
	}
	typ := reflect.StructOf([]reflect.StructField{
		{
			Name: "Lead",
			Type: reflect.TypeFor[int](),
		}, {
			Name:      "StructOfTailNonuniform",
			Type:      reflect.TypeFor[StructOfTailNonuniform](),
			Anonymous: true,
		},
	})
	v := reflect.New(typ).Elem()
	v.Field(1).Set(reflect.ValueOf(structOfTailNonuniformImpl{}))
	m, _ := typ.MethodByName("Nonuniform")
	if reflect.StructOfValueDispatchKind(m.Func.Pointer()) != "program" {
		t.Fatal("nonuniform argument shift did not select a program")
	}
	args := []reflect.Value{v,
		reflect.ValueOf(structOfTailSeven{1, 2, 3, 4, 5, 6, 7}),
		reflect.ValueOf(8)}
	if got := m.Func.Call(args)[0].Int(); got != 36 {
		t.Fatalf("Nonuniform = %d, want 36", got)
	}
}

type StructOfTailStack interface {
	Eight(int, int, int, int, int, int, int, *int) (int, float64)
	Nine(int, int, int, int, int, int, int, int, int) int
	Zero() float64
}

type structOfTailStackImpl struct{}

func (*structOfTailStackImpl) Eight(a, b, c, d, e, f, g int, p *int) (
	int, float64,
) {
	structOfCompactGrow(32)
	runtime.GC()
	return a + 2*b + 3*c + 4*d + 5*e + 6*f + 7*g + 8*(*p), 1.25
}
func (*structOfTailStackImpl) Nine(a, b, c, d, e, f, g, h, i int) int {
	return a + b + c + d + e + f + g + h + i
}
func (v *structOfTailStackImpl) Zero() float64 {
	if v == nil {
		return 99
	}
	return 1.25
}

func TestStructOfInterfaceStackTail(t *testing.T) {
	if runtime.GOOS != "linux" {
		t.Skip("StructOf method thunks require linux/amd64")
	}
	type receiver struct {
		Padding [2]int
		StructOfTailStack
	}
	typ := structOfValueType(reflect.TypeFor[receiver]())
	v := reflect.New(typ).Elem()
	v.Field(1).Set(reflect.ValueOf(new(structOfTailStackImpl)))
	eight, _ := typ.MethodByName("Eight")
	if reflect.StructOfValueDispatchKind(eight.Func.Pointer()) != "tail" {
		t.Fatal("eight register words did not select stack tail")
	}
	p := new(int)
	*p = 8
	args := []reflect.Value{v}
	for i := 1; i <= 7; i++ {
		args = append(args, reflect.ValueOf(i))
	}
	args = append(args, reflect.ValueOf(p))
	out := eight.Func.Call(args)
	if out[0].Int() != 204 || out[1].Float() != 1.25 {
		t.Fatalf("Eight = %v", out)
	}
	fn := structOfValueFunction[func(
		receiver, int, int, int, int, int, int, int, *int,
	) (int, float64)](eight)
	n, f := fn(receiver{StructOfTailStack: new(structOfTailStackImpl)},
		1, 2, 3, 4, 5, 6, 7, p)
	if n != 204 || f != 1.25 {
		t.Fatalf("typed Eight = (%d, %g)", n, f)
	}
	nine, _ := typ.MethodByName("Nine")
	if reflect.StructOfValueDispatchKind(nine.Func.Pointer()) != "bridge" {
		t.Fatal("nine register words incorrectly selected stack tail")
	}
	args = []reflect.Value{v}
	for i := 1; i <= 9; i++ {
		args = append(args, reflect.ValueOf(i))
	}
	if got := nine.Func.Call(args)[0].Int(); got != 45 {
		t.Fatalf("Nine = %d, want 45", got)
	}
	zero, _ := typ.MethodByName("Zero")
	if reflect.StructOfValueDispatchKind(zero.Func.Pointer()) != "tail" {
		t.Fatal("zero arguments did not select stack tail")
	}
	v.Field(1).Set(reflect.ValueOf((*structOfTailStackImpl)(nil)))
	if got := zero.Func.Call([]reflect.Value{v})[0].Float(); got != 99 {
		t.Fatalf("typed nil Zero = %g, want 99", got)
	}
	v.Field(1).SetZero()
	shouldPanic("nil interface value",
		func() { zero.Func.Call([]reflect.Value{v}) })

	otherType := reflect.StructOf([]reflect.StructField{
		{
			Name: "Padding",
			Type: reflect.TypeFor[[3]int](),
		}, {
			Name:      "StructOfTailStack",
			Type:      reflect.TypeFor[StructOfTailStack](),
			Anonymous: true,
		},
	})
	otherZero, _ := otherType.MethodByName("Zero")
	if otherZero.Func.Pointer() == zero.Func.Pointer() {
		t.Fatal("different stack interface offsets shared a thunk")
	}
	other := reflect.New(otherType).Elem()
	other.Field(1).Set(reflect.ValueOf(new(structOfTailStackImpl)))
	got := otherZero.Func.Call([]reflect.Value{other})[0].Float()
	if got != 1.25 {
		t.Fatalf("different offset Zero = %g", got)
	}
}

func BenchmarkStructOfInterfaceRegisterTail(b *testing.B) {
	if runtime.GOOS != "linux" {
		b.Skip("StructOf method thunks require linux/amd64")
	}
	type receiver struct {
		Lead int8
		StructOfTailStack
		Trail uint16
	}
	typ := structOfValueType(reflect.TypeFor[receiver]())
	m, _ := typ.MethodByName("Zero")
	fn := structOfValueFunction[func(receiver) float64](m)
	v := receiver{StructOfTailStack: new(structOfTailStackImpl)}
	b.ReportAllocs()
	for b.Loop() {
		if fn(v) != 1.25 {
			b.Fatal("incorrect result")
		}
	}
	context, moves, key := reflect.StructOfValueDispatchFootprint(
		m.Func.Pointer())
	b.ReportMetric(float64(context+moves+key), "context+B")
}
