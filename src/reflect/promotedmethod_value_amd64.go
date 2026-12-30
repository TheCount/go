// Copyright 2026 The Go Authors. All rights reserved.
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

package reflect

import (
	"internal/abi"
	"runtime"
	"strconv"
	"sync"
	"unsafe"
)

// Locations are relative to the incoming/outgoing argument frame, or index
// an integer or floating-point register. Only amd64 register encodings apply.
type structOfIfaceLoc struct {
	offset uint32
	size   uint32
	kind   uint8
}

type structOfIfaceMove struct {
	from, to structOfIfaceLoc
	typ      *abi.Type // non-nil for a whole stack-assigned argument
}

type structOfIfaceValueCtx struct {
	makeFuncCtxt
	frameType               *abi.Type
	framePool               *sync.Pool
	moves                   []structOfIfaceMove
	itab, data              structOfIfaceLoc
	method                  uint32
	retOffset, outRetOffset uint32
	frameSize               uint32
	outRegPtrs              abi.IntArgRegBitmap
}

type structOfIfaceValueKey struct {
	method uint32
	plan   string // empty for the signature-independent tail dispatcher
}

var structOfIfaceValues struct {
	sync.Mutex
	pcs map[structOfIfaceValueKey]uintptr
}

func structOfIfaceLocation(st abiStep) structOfIfaceLoc {
	offset := st.stkOff
	switch st.kind {
	case abiStepIntReg, abiStepPointer:
		offset = uintptr(st.ireg)
	case abiStepFloatReg:
		offset = uintptr(st.freg)
	}
	return structOfIfaceLoc{uint32(offset), uint32(st.size), uint8(st.kind)}
}

func (c *structOfMetCand) valueInterfaceMethodPC(receiver Type) (uintptr, bool) {
	st := (*structType)(unsafe.Pointer(receiver.common()))
	if st.NotInHeap() || uint64(c.MethodIdx) > 1<<32-1 {
		return 0, false
	}
	mt := toType(c.Type())
	in := make([]Type, mt.NumIn()+1)
	in[0] = receiver
	for i := 0; i < mt.NumIn(); i++ {
		in[i+1] = mt.In(i)
	}
	out := make([]Type, mt.NumOut())
	for i := range out {
		out[i] = mt.Out(i)
	}
	inType := FuncOf(in, out, mt.IsVariadic()).common().FuncType()
	_, _, src := funcLayout(inType, nil)
	in[0] = TypeFor[unsafe.Pointer]()
	outType := FuncOf(in, out, mt.IsVariadic()).common().FuncType()
	frameType, framePool, dst := funcLayout(outType, nil)
	frameSize := frameType.Size() + dst.spill
	if src.retOffset+src.ret.stackBytes > 1<<32-1 || frameSize > 1<<30 {
		return 0, false
	}
	fieldOffset := st.Fields[c.FieldIdx].Offset
	var itab, data structOfIfaceLoc
	recv := src.call.stepsForValue(0)
	if recv[0].kind == abiStepStack {
		if recv[0].stkOff+fieldOffset+16 > 1<<32-1 {
			return 0, false
		}
		itab = structOfIfaceLoc{uint32(recv[0].stkOff + fieldOffset), 8, uint8(abiStepStack)}
		data = itab
		data.offset += 8
	} else {
		for _, step := range recv {
			if step.offset == fieldOffset {
				itab = structOfIfaceLocation(step)
			}
			if step.offset == fieldOffset+8 {
				data = structOfIfaceLocation(step)
			}
		}
	}
	if itab.size != 8 || data.size != 8 {
		return 0, false
	}
	tail := len(recv) == 2 && itab.kind == uint8(abiStepIntReg) && itab.offset == 0 &&
		data.kind == uint8(abiStepPointer) && data.offset == 1 &&
		src.retOffset == dst.retOffset && src.spill >= dst.spill
	var moves []structOfIfaceMove
	for i := 1; i < len(in); i++ {
		a, b := src.call.stepsForValue(i), dst.call.stepsForValue(i)
		if len(a) == 0 {
			continue
		}
		if a[0].kind == abiStepStack && b[0].kind == abiStepStack {
			moves = append(moves, structOfIfaceMove{
				structOfIfaceLocation(a[0]), structOfIfaceLocation(b[0]), in[i].common(),
			})
			tail = tail && a[0] == b[0]
			continue
		}
		if a[0].kind == abiStepStack || b[0].kind == abiStepStack {
			tail = false
			if a[0].kind == abiStepStack {
				for _, step := range b {
					from := structOfIfaceLoc{uint32(a[0].stkOff + step.offset), uint32(step.size), uint8(abiStepStack)}
					moves = append(moves, structOfIfaceMove{from, structOfIfaceLocation(step), nil})
				}
			} else {
				for _, step := range a {
					to := structOfIfaceLoc{uint32(b[0].stkOff + step.offset), uint32(step.size), uint8(abiStepStack)}
					moves = append(moves, structOfIfaceMove{structOfIfaceLocation(step), to, nil})
				}
			}
			continue
		}
		for j, step := range a {
			to := b[j]
			if step.kind == abiStepFloatReg {
				tail = tail && step == to
			} else {
				tail = tail && step.kind == to.kind && step.ireg == to.ireg+1 &&
					step.size == to.size && step.offset == to.offset
			}
			if step != to || step.kind == abiStepPointer {
				moves = append(moves, structOfIfaceMove{structOfIfaceLocation(step), structOfIfaceLocation(to), nil})
			}
		}
	}
	key := structOfIfaceValueKey{method: uint32(c.MethodIdx)}
	var context unsafe.Pointer
	if tail {
		context = unsafe.Pointer(&structOfIfaceCtx{
			fn:                     abi.FuncPCABI0(structOfIfaceValueTail),
			structOfIfaceMethodKey: structOfIfaceMethodKey{methodIdx: key.method},
		})
	} else {
		ctxt := &structOfIfaceValueCtx{
			makeFuncCtxt: makeFuncCtxt{
				fn: abi.FuncPCABI0(structOfIfaceValueCall), stack: src.stackPtrs,
				argLen: src.stackCallArgsSize, regPtrs: src.inRegPtrs,
			},
			frameType: frameType, framePool: framePool, moves: moves,
			itab: itab, data: data, method: key.method,
			retOffset: uint32(src.retOffset), outRetOffset: uint32(dst.retOffset),
			frameSize: uint32(frameSize), outRegPtrs: dst.outRegPtrs,
		}
		key.plan = ctxt.planKey()
		context = unsafe.Pointer(ctxt)
	}
	structOfIfaceValues.Lock()
	defer structOfIfaceValues.Unlock()
	if pc, ok := structOfIfaceValues.pcs[key]; ok {
		return pc, true
	}
	pc, err := thunkContexts.AllocThunk(context)
	if err != nil {
		return abi.FuncPCABIInternal(promotedMethStub), true
	}
	if structOfIfaceValues.pcs == nil {
		structOfIfaceValues.pcs = make(map[structOfIfaceValueKey]uintptr)
	}
	structOfIfaceValues.pcs[key] = pc
	return pc, true
}

// The key describes the actual ABI transformation, not the enclosing type.
// Frame types retain the outgoing signature's GC layout, shared by funcLayout.
func (c *structOfIfaceValueCtx) planKey() string {
	var key []byte
	number := func(n uint64) {
		key = strconv.AppendUint(key, n, 16)
		key = append(key, ',')
	}
	location := func(l structOfIfaceLoc) {
		number(uint64(l.kind))
		number(uint64(l.offset))
		number(uint64(l.size))
	}
	number(uint64(uintptr(unsafe.Pointer(c.frameType))))
	number(uint64(c.argLen))
	number(uint64(c.retOffset))
	number(uint64(c.outRetOffset))
	number(uint64(c.frameSize))
	number(uint64(c.stack.n))
	key = append(key, c.regPtrs[:]...)
	key = append(key, c.outRegPtrs[:]...)
	key = append(key, c.stack.data...)
	location(c.itab)
	location(c.data)
	for _, move := range c.moves {
		location(move.from)
		location(move.to)
		number(uint64(uintptr(unsafe.Pointer(move.typ))))
	}
	return string(key)
}

func (l structOfIfaceLoc) address(frame unsafe.Pointer, regs *abi.RegArgs) unsafe.Pointer {
	switch abiStepKind(l.kind) {
	case abiStepStack:
		return add(frame, uintptr(l.offset), "precomputed argument location")
	case abiStepPointer:
		return unsafe.Pointer(&regs.Ptrs[l.offset])
	case abiStepIntReg:
		return unsafe.Pointer(&regs.Ints[l.offset])
	case abiStepFloatReg:
		return unsafe.Pointer(&regs.Floats[l.offset])
	default:
		panic("reflect: invalid interface dispatch location")
	}
}

// This helper and its ABI wrapper are marked WRAPPER by the compiler.
func callStructOfIfaceValue(ctxt *structOfIfaceValueCtx, frame unsafe.Pointer, retValid *bool, regs *abi.RegArgs) {
	itab := *(**abi.ITab)(ctxt.itab.address(frame, regs))
	if itab == nil {
		panic("reflect: call of method on nil interface value")
	}
	data := *(*unsafe.Pointer)(ctxt.data.address(frame, regs))
	fn := unsafe.Pointer(&unsafe.Slice(&itab.Fun[0], int(ctxt.method)+1)[ctxt.method])
	outFrame := ctxt.framePool.Get().(unsafe.Pointer)
	defer func() {
		typedmemclr(ctxt.frameType, outFrame)
		ctxt.framePool.Put(outFrame)
	}()
	outRegs := *regs
	for _, move := range ctxt.moves {
		from, to := move.from.address(frame, regs), move.to.address(outFrame, &outRegs)
		if move.typ != nil {
			typedmemmove(move.typ, to, from)
		} else if abiStepKind(move.from.kind) == abiStepPointer || abiStepKind(move.to.kind) == abiStepPointer {
			*(*unsafe.Pointer)(to) = *(*unsafe.Pointer)(from)
			if abiStepKind(move.to.kind) == abiStepPointer {
				outRegs.Ints[move.to.offset] = uintptr(outRegs.Ptrs[move.to.offset])
			}
		} else {
			memmove(to, from, uintptr(move.from.size))
		}
	}
	outRegs.Ints[0], outRegs.Ptrs[0] = uintptr(data), data
	outRegs.ReturnIsPtr = ctxt.outRegPtrs
	call(ctxt.frameType, fn, outFrame, uint32(ctxt.frameType.Size()), ctxt.outRetOffset, ctxt.frameSize, &outRegs)
	if size := ctxt.frameType.Size() - uintptr(ctxt.outRetOffset); size > 0 {
		memmove(add(frame, uintptr(ctxt.retOffset), "incoming results"), add(outFrame, uintptr(ctxt.outRetOffset), "outgoing results"), size)
	}
	*regs = outRegs
	*retValid = true
	runtime.KeepAlive(ctxt)
	runtime.KeepAlive(regs)
}

func structOfIfaceValueTail()
func structOfIfaceValueCall()
