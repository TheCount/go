// Copyright 2026 The Go Authors. All rights reserved.
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

package reflect

import (
	"unsafe"
)

const StructOfInterfaceContextSize = unsafe.Sizeof(structOfIfaceCtx{})

func StructOfValueDispatchKind(pc uintptr) string {
	structOfIfacePrograms.Lock()
	for _, entries := range structOfIfacePrograms.entries {
		for _, entry := range entries {
			if entry.pc == pc {
				structOfIfacePrograms.Unlock()
				return "program"
			}
		}
	}
	structOfIfacePrograms.Unlock()
	structOfIfaceValues.Lock()
	defer structOfIfaceValues.Unlock()
	for key, p := range structOfIfaceValues.pcs {
		if p == pc {
			if key.plan == "" {
				return "tail"
			}

			return "bridge"
		}
	}
	return ""
}

func StructOfValueDispatchFootprint(pc uintptr) (contextBytes, moveBytes, keyBytes uintptr) {
	structOfIfacePrograms.Lock()
	for _, entries := range structOfIfacePrograms.entries {
		for _, entry := range entries {
			if entry.pc == pc {
				structOfIfacePrograms.Unlock()
				return unsafe.Sizeof(structOfIfaceProgramCtx{}), 0, uintptr(len(entry.program))
			}
		}
	}
	structOfIfacePrograms.Unlock()
	structOfIfaceValues.Lock()
	defer structOfIfaceValues.Unlock()
	for key, p := range structOfIfaceValues.pcs {
		if p != pc {
			continue
		}

		if key.plan == "" {
			return unsafe.Sizeof(structOfIfaceCtx{}), 0, 0
		}
		thunkContexts.writeMx.Lock()
		defer thunkContexts.writeMx.Unlock()
		for _, mapping := range thunkContexts.contextMappings {
			if pc >= mapping.PCThunkBase && pc < mapping.PCThunkBase+thunkMappingBytes {
				context := mapping.Contexts[(pc-mapping.PCThunkBase)/contextThunkSize]
				ctxt := (*structOfIfaceValueCtx)(context)
				return unsafe.Sizeof(*ctxt), uintptr(cap(ctxt.moves)) * unsafe.Sizeof(structOfIfaceMove{}), uintptr(len(key.plan))
			}
		}
	}
	panic("missing StructOf value dispatch context")
}

func StructOfProgramCollisionLookup() (uintptr, uintptr, bool) {
	first := "\xea\xf0\xf6\x19\xef\x42\xfa\x14"
	second := "\x95\xe6\x70\x19\x2a\x66\xc3\x61"
	if fnv1(0, []byte(first)...) != fnv1(0, []byte(second)...) {
		panic("test inputs do not collide")
	}
	bucket := []structOfIfaceProgramEntry{{first, 1}, {second, 2}}
	a, _ := structOfIfaceFindProgram(bucket, first)
	b, _ := structOfIfaceFindProgram(bucket, second)
	_, found := structOfIfaceFindProgram(bucket, "missing")
	return a, b, found
}

func StructOfProgramStackOperand(offset, size uint32) ([]byte, bool) {
	return structOfIfaceProgramOperand(structOfIfaceLoc{offset, size, uint8(abiStepStack)})
}

func StructOfProgramInternSynthetic(method uint32) uintptr {
	program := []byte{byte(method), byte(method >> 8), byte(method >> 16), byte(method >> 24)}
	program = append(program, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 255, 255, 255)
	return structOfIfaceProgramPC(string(program))
}
