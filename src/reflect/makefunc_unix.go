// Copyright 2021 The Go Authors. All rights reserved.
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

//go:build unix

package reflect

import (
	"internal/abi"
	"syscall"
	"unsafe"
)

// refreshMethodSlots allocates a fresh page of method slots if necessary.
// On error, a non-nil panic function is returned.
func refreshMethodSlots() (panicfunc func()) {
	dispatchToMethodMx.Lock()
	defer dispatchToMethodMx.Unlock()

	if currentMethodKey <= dispatchToMethodAddr+dispatchLimit {
		// some other goroutine was faster and did the work.
		return nil
	}

	newpage, err := syscall.Mmap(-1, 0, pageSize,
		syscall.PROT_READ|syscall.PROT_WRITE,
		syscall.MAP_ANONYMOUS|syscall.MAP_PRIVATE)
	if err != nil {
		return func() {
			panic("reflect: mmap method slots failed")
		}
	}
	copy(newpage, (*[pageSize]byte)(unsafe.Pointer(
		abi.FuncPCABIInternal(dispatchToMethod)))[:])
	copy(newpage[dispatchRelocationOffset:], dispatchRelocation[:])
	err = syscall.Mprotect(newpage, syscall.PROT_READ|syscall.PROT_EXEC)
	if err != nil {
		syscall.Munmap(newpage)
		return func() {
			panic("reflect: protect method slots failed")
		}
	}

	dispatchToMethodAddr = uintptr(unsafe.Pointer(&newpage[0]))
	currentMethodKey = dispatchToMethodAddr
	return nil
}
