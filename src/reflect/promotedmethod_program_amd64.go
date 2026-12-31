// Copyright 2026 The Go Authors. All rights reserved.
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

package reflect

import (
	"internal/abi"
	"sync"
	"unsafe"
)

// Each operand is an integer register (0..8), or a stack load (9..12)
// followed by its byte offset. The stack opcodes load 1, 2, 4, or 8 bytes.
// The fixed sequence is: method index (little endian), itab, data, and
// the eight integer argument registers following the interface receiver, and
// three float operands (255 means leave the float register unchanged).
type structOfIfaceProgramCtx struct {
	fn      uintptr
	program *byte
}

type structOfIfaceProgramEntry struct {
	program string
	pc      uintptr
}

var structOfIfacePrograms struct {
	sync.Mutex
	entries map[uint32][]structOfIfaceProgramEntry
}

func structOfIfaceProgramOperand(loc structOfIfaceLoc) ([]byte, bool) {
	switch abiStepKind(loc.kind) {
	case abiStepPointer, abiStepIntReg:
		if loc.offset < 9 {
			return []byte{byte(loc.offset)}, true
		}
	case abiStepStack:
		var op byte
		switch loc.size {
		case 1:
			op = 9
		case 2:
			op = 10
		case 4:
			op = 11
		case 8:
			op = 12
		default:
			return nil, false
		}
		if loc.offset <= 255 {
			return []byte{op, byte(loc.offset)}, true
		}
	}
	return nil, false
}

// No argument or result stack words are rewritten. The target's stack
// arguments must stay at their original offsets, and stack results must be
// returned where expected.
func structOfIfaceProgram(
	src, dst abiDesc, itab, data structOfIfaceLoc,
	frameSize uintptr, method uint32,
) (string, bool) {
	if src.call.fregs > 3 || dst.call.fregs > 3 ||
		(dst.ret.stackBytes != 0 && src.retOffset != dst.retOffset) ||
		frameSize > align(src.retOffset+src.ret.stackBytes, 8)+src.spill {
		return "", false
	}
	itabOp, ok := structOfIfaceProgramOperand(itab)
	if !ok {
		return "", false
	}
	dataOp, ok := structOfIfaceProgramOperand(data)
	if !ok {
		return "", false
	}
	var args [8][]byte
	var floats [3][]byte
	for i := range args {
		args[i] = []byte{0} // unused output registers may contain anything
	}
	for i := range floats {
		floats[i] = []byte{255}
	}
	for i := 1; i < len(src.call.valueStart); i++ {
		from, to := src.call.stepsForValue(i), dst.call.stepsForValue(i)
		if len(from) == 0 {
			if len(to) != 0 {
				return "", false
			}
			continue
		}
		if to[0].kind == abiStepStack {
			if from[0].kind != abiStepStack || from[0] != to[0] {
				return "", false
			}
			continue
		}
		for j, dest := range to {
			var source structOfIfaceLoc
			if from[0].kind == abiStepStack {
				offset := from[0].stkOff + dest.offset
				if offset > 255 || offset+dest.size > src.stackCallArgsSize {
					return "", false
				}
				source = structOfIfaceLoc{
					uint32(offset), uint32(dest.size), uint8(abiStepStack)}
			} else {
				if len(from) != len(to) || from[j].kind != dest.kind ||
					from[j].size != dest.size || from[j].offset != dest.offset {
					return "", false
				}
				if dest.kind == abiStepFloatReg {
					if from[j].freg != dest.freg {
						return "", false
					}
					continue
				}
				source = structOfIfaceLocation(from[j])
			}
			op, ok := structOfIfaceProgramOperand(source)
			if !ok {
				return "", false
			}
			switch dest.kind {
			case abiStepIntReg, abiStepPointer:
				if dest.ireg < 1 || dest.ireg > 8 {
					return "", false
				}
				args[dest.ireg-1] = op
			case abiStepFloatReg:
				if dest.freg >= len(floats) {
					return "", false
				}
				floats[dest.freg] = op
			default:
				return "", false
			}
		}
	}
	program := []byte{
		byte(method), byte(method >> 8), byte(method >> 16), byte(method >> 24),
	}
	program = append(program, itabOp...)
	program = append(program, dataOp...)
	for _, arg := range args {
		program = append(program, arg...)
	}
	for _, arg := range floats {
		program = append(program, arg...)
	}
	return string(program), true
}

func structOfIfaceProgramPC(program string) uintptr {
	hash := fnv1(0, unsafe.Slice(unsafe.StringData(program), len(program))...)
	structOfIfacePrograms.Lock()
	defer structOfIfacePrograms.Unlock()
	pc, ok := structOfIfaceFindProgram(
		structOfIfacePrograms.entries[hash], program)
	if ok {
		return pc
	}
	context := &structOfIfaceProgramCtx{
		fn:      abi.FuncPCABI0(structOfIfaceProgramCall),
		program: unsafe.StringData(program),
	}
	pc, err := thunkContexts.AllocThunk(unsafe.Pointer(context))
	if err != nil {
		return abi.FuncPCABIInternal(promotedMethStub)
	}
	if structOfIfacePrograms.entries == nil {
		structOfIfacePrograms.entries = make(map[uint32][]structOfIfaceProgramEntry)
	}
	structOfIfacePrograms.entries[hash] =
		append(structOfIfacePrograms.entries[hash],
			structOfIfaceProgramEntry{program, pc})
	return pc
}

func structOfIfaceFindProgram(
	entries []structOfIfaceProgramEntry, program string,
) (uintptr, bool) {
	for _, entry := range entries {
		if entry.program == program {
			return entry.pc, true
		}
	}
	return 0, false
}

func structOfIfaceProgramCall()
func structOfIfaceProgramLoad()
