// Copyright 2026 The Go Authors. All rights reserved.
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

package reflect

import (
	"internal/abi"
	"sync"
	"unsafe"
)

type structOfIfaceMethodKey struct {
	fieldOffset uint32
	methodIdx   uint32
}

// structOfIfaceCtx is a func value context for structOfIfaceMethodCall.
// Unlike MakeFunc, it needs no signature or stack map: the assembly tail
// call replaces one pointer receiver with one interface data word.
type structOfIfaceCtx struct {
	fn uintptr
	structOfIfaceMethodKey
}

const (
	structOfIfaceMethodFunOffset   = unsafe.Offsetof(abi.ITab{}.Fun)
	structOfIfaceMethodFieldOffset = unsafe.Offsetof(
		structOfIfaceCtx{}.fieldOffset)
	structOfIfaceMethodMethodIdx = unsafe.Offsetof(
		structOfIfaceCtx{}.methodIdx)
)

var structOfIfaceMethods struct {
	sync.Mutex
	pcs map[structOfIfaceMethodKey]uintptr
}

// interfaceMethodPC checks whether fast dispatch via structOfIfaceMethodCall
// is possible for the given receiver and method candidate.
// If so, it returns the program counter to the dispatch thunk.
func (c *structOfMetCand) interfaceMethodPC(receiver Type) (uintptr, bool) {
	if c.FieldType.Kind() != abi.Interface {
		return 0, false
	}
	if receiver.Kind() == Struct {
		return c.valueInterfaceMethodPC(receiver)
	}
	if receiver.Kind() != Pointer {
		return 0, false
	}
	st := (*structType)(unsafe.Pointer(receiver.Elem().common()))
	if st.NotInHeap() {
		return 0, false
	}
	offset := st.Fields[c.FieldIdx].Offset
	if offset > 1<<32-1 || uint64(c.MethodIdx) > 1<<32-1 {
		return 0, false
	}
	key := structOfIfaceMethodKey{
		fieldOffset: uint32(offset),
		methodIdx:   uint32(c.MethodIdx),
	}
	structOfIfaceMethods.Lock()
	defer structOfIfaceMethods.Unlock()
	if pc, ok := structOfIfaceMethods.pcs[key]; ok {
		return pc, true
	}
	ctxt := &structOfIfaceCtx{
		fn:          abi.FuncPCABI0(structOfIfaceMethodCall),
		fieldOffset: uint32(offset),
		methodIdx:   uint32(c.MethodIdx),
	}
	pc, err := thunkContexts.AllocThunk(unsafe.Pointer(ctxt))
	if err != nil {
		return abi.FuncPCABIInternal(promotedMethStub), true
	}
	if structOfIfaceMethods.pcs == nil {
		structOfIfaceMethods.pcs = make(map[structOfIfaceMethodKey]uintptr)
	}
	structOfIfaceMethods.pcs[key] = pc
	return pc, true
}

// structOfIfaceMethodCall receives ABIInternal arguments despite its ABI0
// declaration. It is entered only by a thunk, never by an ordinary Go call.
func structOfIfaceMethodCall()

func structOfIfaceMethodNilReceiver() {
	panic(&ValueError{"reflect.Value.Field", Invalid})
}

func structOfIfaceMethodNilInterface() {
	panic("reflect: call of method on nil interface value")
}
