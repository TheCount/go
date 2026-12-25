// Copyright 2023 The Go Authors. All rights reserved.
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

package reflect_test

import (
	"reflect"
	"runtime"
	"strconv"
	"testing"
)

func TestTypeFor(t *testing.T) {
	type (
		mystring string
		myiface  any
	)

	testcases := []struct {
		wantFrom any
		got      reflect.Type
	}{
		{new(int), reflect.TypeFor[int]()},
		{new(int64), reflect.TypeFor[int64]()},
		{new(string), reflect.TypeFor[string]()},
		{new(mystring), reflect.TypeFor[mystring]()},
		{new(any), reflect.TypeFor[any]()},
		{new(myiface), reflect.TypeFor[myiface]()},
	}
	for _, tc := range testcases {
		want := reflect.ValueOf(tc.wantFrom).Elem().Type()
		if want != tc.got {
			t.Errorf("unexpected reflect.Type: got %v; want %v", tc.got, want)
		}
	}
}

func TestStructOfEmbeddedIfaceMethodCall(t *testing.T) {
	type Named interface {
		Name() string
	}

	typ := reflect.StructOf([]reflect.StructField{
		{
			Anonymous: true,
			Name:      "Named",
			Type:      reflect.TypeFor[Named](),
		},
	})

	v := reflect.New(typ).Elem()
	v.Field(0).Set(
		reflect.ValueOf(reflect.TypeFor[string]()),
	)

	x := v.Interface().(Named)
	if got, want := x.Name(), "string"; got != want {
		t.Errorf("Name() = %q, want %q", got, want)
	}
}

type StructOfPromotedBase struct {
	Value int
}

func (b StructOfPromotedBase) A(n int) int   { return b.Value + n }
func (b StructOfPromotedBase) Z() int        { return b.Value }
func (b *StructOfPromotedBase) Pointer() int { return b.Value }

func (b StructOfPromotedBase) Variadic(ns ...int) int {
	for _, n := range ns {
		b.Value += n
	}
	return b.Value
}

type StructOfPromotedMiddle struct {
	StructOfPromotedBase
}

type StructOfPromotedDeep struct {
	StructOfPromotedMiddle
}

type StructOfPromotedOther struct{}

func (StructOfPromotedOther) A(n int) int { return n + 200 }
func (StructOfPromotedOther) B()          {}

type StructOfPromotedShadow struct {
	StructOfPromotedBase
}

func (StructOfPromotedShadow) A(n int) int { return n + 100 }

type StructOfPromotedRecursive struct {
	*StructOfPromotedRecursive
	StructOfPromotedBase
}

type StructOfPromotedExported struct {
	E int
}

func (e StructOfPromotedExported) Exported(n int) int {
	return e.E + n
}

type StructOfPromotedNotExported struct {
	NE int
}

func (ne StructOfPromotedNotExported) notExported(n int) int {
	return ne.NE + n
}

type StructOfPromotedVariadicInterface interface {
	Variadic(...int) int
}

type StructOfPromotedVariadicImpl struct {
	Value int
}

func (v StructOfPromotedVariadicImpl) Variadic(ns ...int) int {
	for _, n := range ns {
		v.Value += n
	}
	return v.Value
}

type StructOfPromotedADepthInterface interface {
	A(int) int
}

type StructOfPromotedAInterfaceMiddle struct {
	StructOfPromotedADepthInterface
}

type StructOfPromotedPointerMiddle struct {
	*StructOfPromotedBase
}

type StructOfPromotedExportedTestI interface {
	Exported(int) int
	notExported(int) int
}

type StructOfPromotedFieldConflictA struct {
	A int
}

func (StructOfPromotedFieldConflictA) B() {}

type StructOfPromotedFieldConflictB struct {
	B int
}

func (StructOfPromotedFieldConflictB) A() {}

type StructOfFindInterfaceMissA interface {
	InterfaceMissA()
}

type StructOfFindInterfaceMissB interface {
	InterfaceMissB()
}

type StructOfFindInterfaceMissStruct struct {
	StructOfFindInterfaceMissA
	StructOfFindInterfaceMissB
}

type StructOfFindPointerMissA struct{}

func (*StructOfFindPointerMissA) PointerMissA() {}

type StructOfFindPointerMissB struct{}

func (*StructOfFindPointerMissB) PointerMissB() {}

type StructOfFindPointerMissStruct struct {
	*StructOfFindPointerMissA
	*StructOfFindPointerMissB
}

type StructOfFindInterfaceX interface {
	InterfaceFindX()
}

type StructOfFindInterfaceYA interface {
	InterfaceFindYA()
}

type StructOfFindInterfaceYB interface {
	InterfaceFindYB()
}

type StructOfFindInterfaceA struct {
	StructOfFindInterfaceX
	StructOfFindInterfaceYA
}

type StructOfFindInterfaceB struct {
	StructOfFindInterfaceX
	StructOfFindInterfaceYB
}

type StructOfFindPointerX struct{}

func (*StructOfFindPointerX) PointerFindX() {}

type StructOfFindPointerYA struct{}

func (*StructOfFindPointerYA) PointerFindYA() {}

type StructOfFindPointerYB struct{}

func (*StructOfFindPointerYB) PointerFindYB() {}

type StructOfFindPointerA struct {
	*StructOfFindPointerX
	*StructOfFindPointerYA
}

type StructOfFindPointerB struct {
	*StructOfFindPointerX
	*StructOfFindPointerYB
}

type StructOfFindStructX struct{}

func (StructOfFindStructX) StructFindX() {}

type StructOfFindStructXA struct{}

func (StructOfFindStructXA) StructFindXA() {}

type StructOfFindStructXB struct{}

func (StructOfFindStructXB) StructFindXB() {}

type StructOfFindStructA struct {
	StructOfFindStructX
	StructOfFindStructXA
}

type StructOfFindStructB struct {
	StructOfFindStructX
	StructOfFindStructXB
}

func TestStructOfPromotedMethods(t *testing.T) {
	if runtime.GOOS != "linux" || runtime.GOARCH != "amd64" {
		t.Skip("StructOf method thunks are currently supported only on " +
			"linux/amd64")
	}

	baseType := reflect.TypeFor[StructOfPromotedBase]()
	typ := reflect.StructOf([]reflect.StructField{
		{
			Name: "Extra",
			Type: reflect.TypeFor[int](),
		},
		{
			Name:      "StructOfPromotedBase",
			Type:      baseType,
			Anonymous: true,
		},
	})
	v := reflect.New(typ).Elem()
	v.Field(1).Set(reflect.ValueOf(StructOfPromotedBase{Value: 5}))
	got := typ.Method(0).Func.Call(
		[]reflect.Value{v, reflect.ValueOf(3)})[0].Int()
	if got != 8 {
		t.Errorf("method Func A(3) = %d, want 8", got)
	}
	got = v.MethodByName("A").Call([]reflect.Value{reflect.ValueOf(3)})[0].Int()
	if got != 8 {
		t.Errorf("A(3) = %d, want 8", got)
	}
	variadicMethod, ok := typ.MethodByName("Variadic")
	if !ok {
		t.Fatal("Variadic method not found")
	}
	if got := variadicMethod.Func.Call([]reflect.Value{
		v, reflect.ValueOf(3), reflect.ValueOf(4),
	})[0].Int(); got != 12 {
		t.Errorf("method Func Variadic(3, 4) = %d, want 12", got)
	}
	if got := variadicMethod.Func.CallSlice([]reflect.Value{
		v, reflect.ValueOf([]int{3, 4}),
	})[0].Int(); got != 12 {
		t.Errorf("method Func Variadic(3, 4...) = %d, want 12", got)
	}
	if got := v.MethodByName("Variadic").Call([]reflect.Value{
		reflect.ValueOf(3), reflect.ValueOf(4),
	})[0].Int(); got != 12 {
		t.Errorf("Variadic(3, 4) = %d, want 12", got)
	}
	if got := v.MethodByName("Variadic").CallSlice([]reflect.Value{
		reflect.ValueOf([]int{3, 4}),
	})[0].Int(); got != 12 {
		t.Errorf("Variadic(3, 4...) = %d, want 12", got)
	}
	variadic := v.Interface().(interface{ Variadic(...int) int }).Variadic
	if got := variadic(3, 4); got != 12 {
		t.Errorf("interface Variadic(3, 4) = %d, want 12", got)
	}

	if got := variadic([]int{3, 4}...); got != 12 {
		t.Errorf("interface Variadic(3, 4...) = %d, want 12", got)
	}
	interfaceType := reflect.StructOf([]reflect.StructField{{
		Name:      "StructOfPromotedVariadicInterface",
		Type:      reflect.TypeFor[StructOfPromotedVariadicInterface](),
		Anonymous: true,
	}})
	interfaceValue := reflect.New(interfaceType).Elem()
	interfaceValue.Field(0).Set(
		reflect.ValueOf(StructOfPromotedVariadicImpl{Value: 5}))
	if got := interfaceValue.MethodByName("Variadic").Call([]reflect.Value{
		reflect.ValueOf(3), reflect.ValueOf(4),
	})[0].Int(); got != 12 {
		t.Errorf("embedded interface Variadic(3, 4) = %d, want 12", got)
	}
	if got := interfaceValue.MethodByName("Variadic").CallSlice([]reflect.Value{
		reflect.ValueOf([]int{3, 4}),
	})[0].Int(); got != 12 {
		t.Errorf("embedded interface Variadic(3, 4...) = %d, want 12", got)
	}
	if _, ok := typ.MethodByName("Pointer"); ok {
		t.Error("value embedding promoted a pointer-receiver method")
	}

	ptrMethodType := reflect.PointerTo(typ)
	if _, ok := ptrMethodType.MethodByName("Pointer"); !ok {
		t.Fatal("pointer type did not promote a pointer-receiver method")
	}
	ptrValue := reflect.New(typ)
	ptrValue.Elem().Field(1).Set(reflect.ValueOf(StructOfPromotedBase{Value: 6}))
	if got := ptrValue.MethodByName("Pointer").Call(nil)[0].Int(); got != 6 {
		t.Errorf("pointer receiver Pointer() = %d, want 6", got)
	}
	got = int64(ptrValue.Interface().(interface{ Pointer() int }).Pointer())
	if got != 6 {
		t.Errorf("pointer interface Pointer() = %d, want 6", got)
	}

	ptrType := reflect.StructOf([]reflect.StructField{
		{
			Name:      "StructOfPromotedBase",
			Type:      reflect.PointerTo(baseType),
			Anonymous: true,
		},
		{
			Name: "Extra",
			Type: reflect.TypeFor[int](),
		},
	})
	ptrValue = reflect.New(ptrType).Elem()
	ptrValue.Field(0).Set(reflect.ValueOf(&StructOfPromotedBase{Value: 7}))
	if got := ptrValue.MethodByName("Pointer").Call(nil)[0].Int(); got != 7 {
		t.Errorf("Pointer() = %d, want 7", got)
	}
	got = int64(ptrValue.Interface().(interface{ Pointer() int }).Pointer())
	if got != 7 {
		t.Errorf("interface Pointer() = %d, want 7", got)
	}

	nestedType := reflect.StructOf([]reflect.StructField{
		{
			Name:      "StructOfPromotedMiddle",
			Type:      reflect.TypeFor[StructOfPromotedMiddle](),
			Anonymous: true,
		},
	})
	nestedValue := reflect.New(nestedType).Elem()
	nestedValue.Field(0).Set(
		reflect.ValueOf(StructOfPromotedMiddle{StructOfPromotedBase{Value: 9}}))
	if got := nestedValue.Interface().(interface{ Z() int }).Z(); got != 9 {
		t.Errorf("nested Z() = %d, want 9", got)
	}

	recursiveType := reflect.StructOf([]reflect.StructField{
		{
			Name:      "StructOfPromotedRecursive",
			Type:      reflect.TypeFor[StructOfPromotedRecursive](),
			Anonymous: true,
		},
	})
	if _, ok := recursiveType.MethodByName("Z"); !ok {
		t.Error("recursive embedding did not promote Z")
	}

	ambiguousType := reflect.StructOf([]reflect.StructField{
		{
			Name:      "StructOfPromotedOther",
			Type:      reflect.TypeFor[StructOfPromotedOther](),
			Anonymous: true,
		},
		{
			Name:      "StructOfPromotedBase",
			Type:      baseType,
			Anonymous: true,
		},
	})
	if got, want := ambiguousType.NumMethod(), 3; got != want {
		t.Fatalf("NumMethod() = %d, want %d", got, want)
	}
	for i, want := range []string{"B", "Variadic", "Z"} {
		if got := ambiguousType.Method(i).Name; got != want {
			t.Errorf("Method(%d).Name = %q, want %q", i, got, want)
		}
	}
	if _, ok := ambiguousType.MethodByName("A"); ok {
		t.Error("ambiguous method A was promoted")
	}

	depthType := reflect.StructOf([]reflect.StructField{
		{
			Name:      "StructOfPromotedDeep",
			Type:      reflect.TypeFor[StructOfPromotedDeep](),
			Anonymous: true,
		},
		{
			Name:      "StructOfPromotedBase",
			Type:      baseType,
			Anonymous: true,
		},
	})
	depthValue := reflect.New(depthType).Elem()
	depthValue.Field(0).Set(reflect.ValueOf(StructOfPromotedDeep{
		StructOfPromotedMiddle{StructOfPromotedBase{Value: 10}},
	}))
	depthValue.Field(1).Set(reflect.ValueOf(StructOfPromotedBase{Value: 20}))
	if got := depthValue.Interface().(interface{ A(int) int }).A(1); got != 21 {
		t.Errorf("shallower A(1) = %d, want 21", got)
	}

	shadowType := reflect.StructOf([]reflect.StructField{
		{
			Name:      "StructOfPromotedShadow",
			Type:      reflect.TypeFor[StructOfPromotedShadow](),
			Anonymous: true,
		},
	})
	shadowValue := reflect.New(shadowType).Elem()
	shadowValue.Field(0).Set(reflect.ValueOf(StructOfPromotedShadow{}))
	if got := shadowValue.Interface().(interface{ A(int) int }).A(1); got != 101 {
		t.Errorf("shadowed A(1) = %d, want 101", got)
	}

	mixedExportType := reflect.StructOf([]reflect.StructField{
		{
			Name:      "StructOfPromotedExported",
			Type:      reflect.TypeFor[StructOfPromotedExported](),
			Anonymous: true,
		}, {
			Name:      "StructOfPromotedNotExported",
			Type:      reflect.TypeFor[StructOfPromotedNotExported](),
			Anonymous: true,
		},
	})
	mixedExportValue := reflect.New(mixedExportType).Elem()
	mixedExportValue.Field(0).Set(reflect.ValueOf(StructOfPromotedExported{100}))
	mixedExportValue.Field(1).Set(
		reflect.ValueOf(StructOfPromotedNotExported{200}))
	var mixedExportI StructOfPromotedExportedTestI
	rMixedExportI := reflect.ValueOf(&mixedExportI).Elem()
	rMixedExportI.Set(mixedExportValue)
	if got := mixedExportI.Exported(42); got != 142 {
		t.Errorf("Exported(42) = %d, want 142", got)
	}
	if got := mixedExportI.notExported(43); got != 243 {
		t.Errorf("notExported(43) = %d, want 243", got)
	}

	fieldDirectConflictType := reflect.StructOf([]reflect.StructField{
		{
			Name:      "StructOfPromotedFieldConflictA",
			Type:      reflect.TypeFor[StructOfPromotedFieldConflictA](),
			Anonymous: true,
		}, {
			Name: "B",
			Type: reflect.TypeFor[int](),
		},
	})
	if numMethod := fieldDirectConflictType.NumMethod(); numMethod != 0 {
		t.Errorf("type has %d methods despite field conflict", numMethod)
	}

	fieldConflictType := reflect.StructOf([]reflect.StructField{
		{
			Name:      "StructOfPromotedFieldConflictA",
			Type:      reflect.TypeFor[StructOfPromotedFieldConflictA](),
			Anonymous: true,
		}, {
			Name:      "StructOfPromotedFieldConflictB",
			Type:      reflect.TypeFor[StructOfPromotedFieldConflictB](),
			Anonymous: true,
		},
	})
	if numMethod := fieldConflictType.NumMethod(); numMethod != 0 {
		t.Errorf("type has %d methods despite field conflicts", numMethod)
	}

	interfaceMissType := reflect.StructOf([]reflect.StructField{{
		Name:      "StructOfFindInterfaceMissStruct",
		Type:      reflect.TypeFor[StructOfFindInterfaceMissStruct](),
		Anonymous: true,
	}})
	for _, name := range []string{"InterfaceMissA", "InterfaceMissB"} {
		if _, ok := interfaceMissType.MethodByName(name); !ok {
			t.Errorf("interface method %s not promoted", name)
		}
	}

	pointerMissType := reflect.StructOf([]reflect.StructField{{
		Name:      "StructOfFindPointerMissStruct",
		Type:      reflect.TypeFor[StructOfFindPointerMissStruct](),
		Anonymous: true,
	}})
	for _, name := range []string{"PointerMissA", "PointerMissB"} {
		if _, ok := pointerMissType.MethodByName(name); !ok {
			t.Errorf("pointer method %s not promoted", name)
		}
	}

	findIType := reflect.StructOf([]reflect.StructField{{
		Name:      "StructOfFindInterfaceA",
		Type:      reflect.TypeFor[StructOfFindInterfaceA](),
		Anonymous: true,
	}, {
		Name:      "StructOfFindInterfaceB",
		Type:      reflect.TypeFor[StructOfFindInterfaceB](),
		Anonymous: true,
	}})
	if _, ok := findIType.MethodByName("InterfaceFindX"); ok {
		t.Error("InterfaceFindX promoted despite ambiguity")
	}
	for _, name := range []string{"InterfaceFindYA", "InterfaceFindYB"} {
		if _, ok := findIType.MethodByName(name); !ok {
			t.Errorf("Interface method %s not promoted", name)
		}
	}

	findPType := reflect.StructOf([]reflect.StructField{{
		Name:      "StructOfFindPointerA",
		Type:      reflect.TypeFor[StructOfFindPointerA](),
		Anonymous: true,
	}, {
		Name:      "StructOfFindPointerB",
		Type:      reflect.TypeFor[StructOfFindPointerB](),
		Anonymous: true,
	}})
	if _, ok := findPType.MethodByName("PointerFindX"); ok {
		t.Error("PointerFindX promoted despite ambiguity")
	}
	for _, name := range []string{"PointerFindYA", "PointerFindYB"} {
		if _, ok := findPType.MethodByName(name); !ok {
			t.Errorf("Pointer method %s not promoted", name)
		}
	}

	findSType := reflect.StructOf([]reflect.StructField{{
		Name:      "StructOfFindStructA",
		Type:      reflect.TypeFor[StructOfFindStructA](),
		Anonymous: true,
	}, {
		Name:      "StructOfFindStructB",
		Type:      reflect.TypeFor[StructOfFindStructB](),
		Anonymous: true,
	}})
	if _, ok := findSType.MethodByName("StructFindX"); ok {
		t.Error("StructFindX promoted despite ambiguity")
	}
	for _, name := range []string{"StructFindXA", "StructFindXB"} {
		if _, ok := findSType.MethodByName(name); !ok {
			t.Errorf("Method %s not promoted", name)
		}
	}
}

func TestStructOfPromotedMethodsMultipleMappings(t *testing.T) {
	if runtime.GOOS != "linux" || runtime.GOARCH != "amd64" {
		t.Skip("StructOf method thunks are currently supported only on " +
			"linux/amd64")
	}

	fields := []reflect.StructField{
		{
			Name: "Extra",
			Type: reflect.TypeFor[int](),
		},
		{
			Name:      "StructOfPromotedExported",
			Type:      reflect.TypeFor[StructOfPromotedExported](),
			Anonymous: true,
		},
	}
	// Distinct types prevent StructOf's cache from reusing thunks. Allocate
	// more than one mapping can hold so lookupContext must search past it.
	values := make([]reflect.Value, reflect.NumContextsPerMapping+1)
	for i := range values {
		fields[0].Tag = reflect.StructTag(strconv.Itoa(i))
		typ := reflect.StructOf(fields)
		v := reflect.New(typ).Elem()
		v.Field(1).Set(reflect.ValueOf(StructOfPromotedExported{E: i}))
		values[i] = v
	}

	for i, v := range values {
		got := v.Interface().(interface{ Exported(int) int }).Exported(42)
		if got != i+42 {
			t.Fatalf("type %d: interface Exported(42) = %d, want %d",
				i, got, i+42)
		}
		got2 := v.Type().Method(0).Func.Call(
			[]reflect.Value{v, reflect.ValueOf(42)})[0].Int()
		if got2 != int64(i+42) {
			t.Fatalf("type %d: method Func Exported(42) = %d, want %d",
				i, got2, i+42)
		}
	}
}

func TestStructOfPromotedMethodsConcurrent(t *testing.T) {
	if runtime.GOOS != "linux" || runtime.GOARCH != "amd64" {
		t.Skip("StructOf method thunks are currently supported only on linux/amd64")
	}

	fields := []reflect.StructField{
		{Name: "StructOfPromotedBase", Type: reflect.TypeFor[StructOfPromotedBase](), Anonymous: true},
		{Name: "ConcurrentExtra", Type: reflect.TypeFor[int]()},
	}
	const n = 8
	types := make(chan reflect.Type, n)
	for range n {
		go func() {
			typ := reflect.StructOf(fields)
			if _, ok := reflect.PointerTo(typ).MethodByName("Pointer"); !ok {
				t.Error("pointer type did not promote Pointer")
			}
			types <- typ
		}()
	}

	var first reflect.Type
	for range n {
		typ := <-types
		if first == nil {
			first = typ
		} else if typ != first {
			t.Errorf("StructOf returned different types: %v and %v", first, typ)
		}
	}
}

func TestStructOfPromotedInterfaceDepth(t *testing.T) {
	if runtime.GOOS != "linux" || runtime.GOARCH != "amd64" {
		t.Skip("StructOf method thunks are currently supported only on linux/amd64")
	}

	interfaceShallowType := reflect.StructOf([]reflect.StructField{
		{
			Name:      "StructOfPromotedADepthInterface",
			Type:      reflect.TypeFor[StructOfPromotedADepthInterface](),
			Anonymous: true,
		}, {
			Name:      "StructOfPromotedMiddle",
			Type:      reflect.TypeFor[StructOfPromotedMiddle](),
			Anonymous: true,
		},
	})
	interfaceShallowValue := reflect.New(interfaceShallowType).Elem()
	interfaceShallowValue.Field(0).Set(
		reflect.ValueOf(StructOfPromotedBase{Value: 30}))
	got := interfaceShallowValue.Interface().(interface{ A(int) int }).A(1)
	if got != 31 {
		t.Errorf("shallow interface A(1) = %d, want 31", got)
	}

	concreteShallowType := reflect.StructOf([]reflect.StructField{
		{
			Name:      "StructOfPromotedBase",
			Type:      reflect.TypeFor[StructOfPromotedBase](),
			Anonymous: true,
		}, {
			Name:      "StructOfPromotedAInterfaceMiddle",
			Type:      reflect.TypeFor[StructOfPromotedAInterfaceMiddle](),
			Anonymous: true,
		},
	})
	concreteShallowValue := reflect.New(concreteShallowType).Elem()
	concreteShallowValue.Field(0).Set(reflect.ValueOf(
		StructOfPromotedBase{Value: 40}))
	got = concreteShallowValue.Interface().(interface{ A(int) int }).A(2)
	if got != 42 {
		t.Errorf("shallow concrete A(2) = %d, want 42", got)
	}
}

func TestStructOfPromotedPointerMethodNested(t *testing.T) {
	if runtime.GOOS != "linux" || runtime.GOARCH != "amd64" {
		t.Skip("StructOf method thunks are currently supported only on linux/amd64")
	}

	typ := reflect.StructOf([]reflect.StructField{
		{
			Name:      "StructOfPromotedPointerMiddle",
			Type:      reflect.TypeFor[StructOfPromotedPointerMiddle](),
			Anonymous: true,
		},
	})
	value := reflect.New(typ)
	value.Elem().Field(0).Set(reflect.ValueOf(StructOfPromotedPointerMiddle{
		StructOfPromotedBase: &StructOfPromotedBase{Value: 50},
	}))
	if got := value.MethodByName("Pointer").Call(nil)[0].Int(); got != 50 {
		t.Errorf("nested Pointer() = %d, want 50", got)
	}
}

func TestIsRegularMemory(t *testing.T) {
	type args struct {
		t reflect.Type
	}
	type S struct {
		int
	}
	tests := []struct {
		name string
		args args
		want bool
	}{
		{"struct{i int}", args{reflect.TypeOf(struct{ i int }{})}, true},
		{"struct{}", args{reflect.TypeOf(struct{}{})}, true},
		{"struct{i int; s S}", args{reflect.TypeOf(struct {
			i int
			s S
		}{})}, true},
		{"map[int][int]", args{reflect.TypeOf(map[int]int{})}, false},
		{"[4]chan int", args{reflect.TypeOf([4]chan int{})}, true},
		{"[0]struct{_ S}", args{reflect.TypeOf([0]struct {
			_ S
		}{})}, true},
		{"struct{i int; _ S}", args{reflect.TypeOf(struct {
			i int
			_ S
		}{})}, false},
		{"struct{a int16; b int32}", args{reflect.TypeOf(struct {
			a int16
			b int32
		}{})}, false},
		{"struct {x int32; y int16}", args{reflect.TypeOf(struct {
			x int32
			y int16
		}{})}, false},
		{"struct {_ int32 }", args{reflect.TypeOf(struct{ _ int32 }{})}, false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			if got := reflect.IsRegularMemory(tt.args.t); got != tt.want {
				t.Errorf("isRegularMemory() = %v, want %v", got, tt.want)
			}
		})
	}
}

var sinkType reflect.Type

func BenchmarkTypeForString(b *testing.B) {
	for i := 0; i < b.N; i++ {
		sinkType = reflect.TypeFor[string]()
	}
}

func BenchmarkTypeForError(b *testing.B) {
	for i := 0; i < b.N; i++ {
		sinkType = reflect.TypeFor[error]()
	}
}

func TestType_CanSeq(t *testing.T) {
	tests := []struct {
		name string
		tr   reflect.Type
		want bool
	}{
		{"func(func(int) bool)", reflect.TypeOf(func(func(int) bool) {}), true},
		{"func(func(int))", reflect.TypeOf(func(func(int)) {}), false},
		{"methodIter.Seq", reflect.ValueOf(methodIter{}).MethodByName("Seq").Type(), true},
		{"methodIter.NonSeq", reflect.ValueOf(methodIter{}).MethodByName("NonSeq").Type(), false},
		{"int64", reflect.TypeOf(int64(1)), true},
		{"uint64", reflect.TypeOf(uint64(1)), true},
		{"*[4]int", reflect.TypeOf(&[4]int{}), true},
		{"chan int64", reflect.TypeOf(make(chan int64)), true},
		{"<-chan int64", reflect.TypeFor[<-chan int64](), true},
		{"chan<- int64", reflect.TypeFor[chan<- int64](), false},
		{"map[int]int", reflect.TypeOf(make(map[int]int)), true},
		{"string", reflect.TypeOf(""), true},
		{"[]int", reflect.TypeOf([]int{}), true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			if got := tt.tr.CanSeq(); got != tt.want {
				t.Errorf("Type.CanSeq() = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestType_CanSeq2(t *testing.T) {
	tests := []struct {
		name string
		tr   reflect.Type
		want bool
	}{
		{"func(func(int, int) bool)", reflect.TypeOf(func(func(int, int) bool) {}), true},
		{"func(func(int, int))", reflect.TypeOf(func(func(int, int)) {}), false},
		{"methodIter2.Seq2", reflect.ValueOf(methodIter2{}).MethodByName("Seq2").Type(), true},
		{"methodIter2.NonSeq2", reflect.ValueOf(methodIter2{}).MethodByName("NonSeq2").Type(), false},
		{"int64", reflect.TypeOf(int64(1)), false},
		{"uint64", reflect.TypeOf(uint64(1)), false},
		{"*[4]int", reflect.TypeOf(&[4]int{}), true},
		{"chan int64", reflect.TypeOf(make(chan int64)), false},
		{"map[int]int", reflect.TypeOf(make(map[int]int)), true},
		{"string", reflect.TypeOf(""), true},
		{"[]int", reflect.TypeOf([]int{}), true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			if got := tt.tr.CanSeq2(); got != tt.want {
				t.Errorf("Type.CanSeq2() = %v, want %v", got, tt.want)
			}
		})
	}
}
