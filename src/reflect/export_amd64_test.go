// Copyright 2026 The Go Authors. All rights reserved.
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

package reflect

import (
	"unsafe"
)

const StructOfInterfaceContextSize = unsafe.Sizeof(structOfIfaceCtx{})

func StructOfValueDispatchKind(pc uintptr) string {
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
