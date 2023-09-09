// Copyright 2021 The Go Authors. All rights reserved.
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

//go:build amd64

package reflect

import (
	"bytes"
	"internal/abi"
	"strconv"
	"unsafe"
)

const (
	// pageSize is the size of a memory page in bytes.
	pageSize = 4096

	// dispatchStep is the number of bytes we should call deeper into
	// dispatchToMethod with each generated method.
	dispatchStep = 5

	// dispatchLimit is the upper limit for currentMethodKey. Once this limit
	// is reached, we need to switch to a different page.
	dispatchLimit = dispatchStep * 812
)

var (
	// dispatchRelocationOffset is the offset into the dispatch code
	// (see dispatchToMethod in assembler) where the relocation takes place.
	dispatchRelocationOffset int

	// dispatchRelocationMarker are the magic marker bytes to find the
	// dispatchRelocationOffset in dispatchToMethod.
	dispatchRelocationMarker = [8]byte{
		0xde, 0xca, 0xfa, 0xed, 0x0d, 0xec, 0xdd, 0xba}

	// dispatchRelocation is the actual relocation to copy in at
	// dispatchRelocationOffset when a new dispatch code clone is created.
	dispatchRelocation [8]byte
)

func init() {
	relocatableCode := (*[pageSize]byte)(unsafe.Pointer(
		abi.FuncPCABIInternal(dispatchToMethod)))
	dispatchRelocationOffset =
		bytes.Index(relocatableCode[:], dispatchRelocationMarker[:])
	if dispatchRelocationOffset < 0 ||
		dispatchRelocationOffset > pageSize-len(dispatchRelocationMarker) {
		panic("bad method slots relocation point")
	}
	relocationAddr := abi.FuncPCABIInternal(getMethodImpl)
	dispatchRelocation[0] = byte(relocationAddr >> 0)
	dispatchRelocation[1] = byte(relocationAddr >> 8)
	dispatchRelocation[2] = byte(relocationAddr >> 16)
	dispatchRelocation[3] = byte(relocationAddr >> 24)
	dispatchRelocation[4] = byte(relocationAddr >> 32)
	dispatchRelocation[5] = byte(relocationAddr >> 40)
	dispatchRelocation[6] = byte(relocationAddr >> 48)
	dispatchRelocation[7] = byte(relocationAddr >> 56)

	// ignore errors,
	// no need to kill the program just because method slots are broken.
	refreshMethodSlots()
}

// getMethodImpl returns the pointer to the closure for the specified key.
// It is called from the ASM dispatch code.
func getMethodImpl(
	// forward all possible register args,
	// force key and closure onto the stack.
	ax, bx, cx, di, si, r8, r9, r10, r11 uintptr,
	// FIXME: does sync.Map.Load clobber FP registers?
	// If not, we could omit x0 through x14 here.
	x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14 float64,
	key uintptr,
) (
	rax, rbx, rcx, rdi, rsi, rr8, rr9, rr10, rr11 uintptr,
	rx0, rx1, rx2, rx3, rx4, rx5, rx6, rx7, rx8, rx9,
	rx10, rx11, rx12, rx13, rx14 float64,
	closure unsafe.Pointer,
) {
	if x, ok := methodMap.Load(key); !ok {
		panic("reflect: method " + strconv.Itoa(int(key)) + " not found")
	} else {
		return ax, bx, cx, di, si, r8, r9, r10, r11,
			x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14,
			x.(unsafe.Pointer)
	}
}
