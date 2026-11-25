// Copyright 2012 The Go Authors. All rights reserved.
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

//go:build linux

package reflect

import (
	"errors"
	"internal/abi"
	"runtime"
	"slices"
	"sync"
	"syscall"
	"unsafe"
)

// TODO: system call related definitions should go in the syscall package.
// The constants and wrappers below were lifted from the x/unix package.

const (
	sc_SYS_MEMFD_CREATE    = 319
	sc_MEMFD_CLOEXEC       = 0x0001
	sc_MEMFD_ALLOW_SEALING = 0x0002
	sc_F_ADD_SEALS         = 1033
	sc_F_SEAL_GROW         = 0x4
	sc_F_SEAL_SEAL         = 0x1
	sc_F_SEAL_SHRINK       = 0x2
	sc_F_SEAL_WRITE        = 0x8
)

func memfdCreate(name string, flags int) (fd int, err error) {
	bname, err := syscall.BytePtrFromString(name)
	if err != nil {
		return -1, err
	}
	r1, _, e1 := syscall.Syscall(sc_SYS_MEMFD_CREATE,
		uintptr(unsafe.Pointer(bname)), uintptr(flags), 0)
	fd = int(r1)
	if e1 != 0 {
		err = e1
	}
	return
}

func fcntlInt(fd int, cmd, arg int) (int, error) {
	ret, _, errno := syscall.Syscall(syscall.SYS_FCNTL,
		uintptr(fd), uintptr(cmd), uintptr(arg))
	var err error
	if errno != 0 {
		err = errno
	}
	return int(ret), err
}

// contextThunkSize is the code size of the dispatch thunk to lookupContext.
// TODO: this is arch specific, not OS specific.
const (
	contextThunkSize     = 16
	contextThunkSizeLog2 = 4
)

type thunkContextMapOSSpecific struct {
	initOnce sync.Once
	initErr  error
	fd       int // fd for anonymous file holding the prototype thunk code
}

func (tc *thunkContextMapOSSpecific) init() error {
	tc.initOnce.Do(func() {
		// TODO: would memfdSecret give any advantage?
		fd, err := memfdCreate(
			"contextThunks", sc_MEMFD_CLOEXEC|sc_MEMFD_ALLOW_SEALING)
		if err != nil {
			tc.initErr = err
			return
		}
		defer func() {
			if tc.initErr != nil {
				syscall.Close(fd)
			}
		}()

		if err = syscall.Ftruncate(fd, thunkMappingBytes); err != nil {
			tc.initErr = err
			return
		}

		funcStart := abi.FuncPCABI0(lookupContext)
		var thunkCode [contextThunkSize]byte
		switch runtime.GOARCH {
		case "amd64":
			// Note: R13 is a permanent scratch register, so we can safely
			// use it here, see
			// https://go.dev/src/cmd/compile/abi-internal#amd64-architecture.
			thunkCode = {
				0x40 | 0b1001, // REX.WB
				0xb8 | 0x05,   // MOVQ $val, R13

				// $val = absolute start address of lookupContext
				byte(funcStart >> 0),
				byte(funcStart >> 8),
				byte(funcStart >> 16),
				byte(funcStart >> 24),
				byte(funcStart >> 32),
				byte(funcStart >> 40),
				byte(funcStart >> 48),
				byte(funcStart >> 56),

				0x40 | 0b0001,      // REX.B
				0xFF, 0b11_010_101, // CALL R13
				0x0F, 0x1F, 0x00, // NOP
			}
		default:
			tc.initErr = errors.New(runtime.GOARCH + " not supported")
			return
		}

		thunkPrototypeMapping :=
			slices.Repeat(thunkCode[:], thunkMappingBytes/len(thunkCode))
		for len(thunkPrototypeMapping) > 0 {
			n, err := syscall.Write(fd, thunkPrototypeMapping)
			if err != nil {
				tc.initErr = err
				return
			}
			thunkPrototypeMapping = thunkPrototypeMapping[n:]
		}

		_, err = fcntlInt(fd, sc_F_ADD_SEALS,
			sc_F_SEAL_SHRINK|sc_F_SEAL_GROW|sc_F_SEAL_WRITE|sc_F_SEAL_SEAL)
		if err != nil {
			// TODO: maybe ignore this error?
			tc.initErr = err
			return
		}

		tc.fd = fd
	})

	return tc.initErr
}

// TODO: nothing calls Close rn.
// Could leak an fd in a dlopen/close situation.
func (tc *thunkContextMapOSSpecific) Close() error {
	if err := tc.init(); err != nil {
		return err
	}

	return syscall.Close(tc.fd)
}

// NewThunkMapping maps the anonymous thunk code file into virtual memory
// and returns the PC of the first thunk.
// This method can be called multiple times.
// Each successful call needs thunkMappingBytes virtual memory and
// the accompanying entry in the page table, but no additional physical memory.
func (tc *thunkContextMapOSSpecific) NewThunkMapping() (uintptr, error) {
	if err := tc.init(); err != nil {
		return 0, err
	}

	code, err := syscall.Mmap(int(tc.fd), 0, thunkMappingBytes,
		syscall.PROT_EXEC, syscall.MAP_PRIVATE)
	if err != nil {
		return 0, err
	}

	return uintptr(unsafe.Pointer(unsafe.SliceData(code))), nil
}
