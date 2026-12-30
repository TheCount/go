// Copyright 2012 The Go Authors. All rights reserved.
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

#include "textflag.h"
#include "funcdata.h"
#include "go_asm.h"

// The frames of each of the two functions below contain two locals, at offsets
// that are known to the runtime.
//
// The first local is a bool called retValid with a whole pointer-word reserved
// for it on the stack. The purpose of this word is so that the runtime knows
// whether the stack-allocated return space contains valid values for stack
// scanning.
//
// The second local is an abi.RegArgs value whose offset is also known to the
// runtime, so that a stack map for it can be constructed, since it contains
// pointers visible to the GC.
#define LOCAL_RETVALID 32
#define LOCAL_REGARGS 40

// makeFuncStub is the code half of the function returned by MakeFunc.
// See the comment on the declaration of makeFuncStub in makefunc.go
// for more details.
// No arg size here; runtime pulls arg map out of the func value.
// This frame contains two locals. See the comment above LOCAL_RETVALID.
TEXT ·makeFuncStub(SB),(NOSPLIT|WRAPPER),$312
	NO_LOCAL_POINTERS
	// NO_LOCAL_POINTERS is a lie. The stack map for the two locals in this
	// frame is specially handled in the runtime. See the comment above LOCAL_RETVALID.
	LEAQ	LOCAL_REGARGS(SP), R12
	CALL	runtime·spillArgs(SB)
	MOVQ	DX, 24(SP) // outside of moveMakeFuncArgPtrs's arg area
	MOVQ	DX, 0(SP)
	MOVQ	R12, 8(SP)
	CALL	·moveMakeFuncArgPtrs(SB)
	MOVQ	24(SP), DX
	MOVQ	DX, 0(SP)
	LEAQ	argframe+0(FP), CX
	MOVQ	CX, 8(SP)
	MOVB	$0, LOCAL_RETVALID(SP)
	LEAQ	LOCAL_RETVALID(SP), AX
	MOVQ	AX, 16(SP)
	LEAQ	LOCAL_REGARGS(SP), AX
	MOVQ	AX, 24(SP)
	CALL	·callReflect(SB)
	LEAQ	LOCAL_REGARGS(SP), R12
	CALL	runtime·unspillArgs(SB)
	RET

// methodValueCall is the code half of the function returned by makeMethodValue.
// See the comment on the declaration of methodValueCall in makefunc.go
// for more details.
// No arg size here; runtime pulls arg map out of the func value.
// This frame contains two locals. See the comment above LOCAL_RETVALID.
TEXT ·methodValueCall(SB),(NOSPLIT|WRAPPER),$312
	NO_LOCAL_POINTERS
	// NO_LOCAL_POINTERS is a lie. The stack map for the two locals in this
	// frame is specially handled in the runtime. See the comment above LOCAL_RETVALID.
	LEAQ	LOCAL_REGARGS(SP), R12
	CALL	runtime·spillArgs(SB)
	MOVQ	DX, 24(SP) // outside of moveMakeFuncArgPtrs's arg area
	MOVQ	DX, 0(SP)
	MOVQ	R12, 8(SP)
	CALL	·moveMakeFuncArgPtrs(SB)
	MOVQ	24(SP), DX
	MOVQ	DX, 0(SP)
	LEAQ	argframe+0(FP), CX
	MOVQ	CX, 8(SP)
	MOVB	$0, LOCAL_RETVALID(SP)
	LEAQ	LOCAL_RETVALID(SP), AX
	MOVQ	AX, 16(SP)
	LEAQ	LOCAL_REGARGS(SP), AX
	MOVQ	AX, 24(SP)
	CALL	·callMethod(SB)
	LEAQ	LOCAL_REGARGS(SP), R12
	CALL	runtime·unspillArgs(SB)
	RET

// lookupContext is entered from the short code thunks managed by
// thunkContexts. Its task is to restore the context pointer passed
// to thunkContextMap.AllocThunk to the context register DX.
//
// lookupContext is unusual in various respects:
// * On entry, SP is skewed (0 (mod 16) instead of 8 (mod 16)).
//   This is because the thunk code doesn't set up a stack frame,
//   but instead issues a call to ·lookupContext immediately.
// * lookupContext doesn't return normally; instead, once the context
//   register has been restored and SP has been fixed,
//   it hands control over to the context with a JMP.
// * lookupContext doesn't have a stack map, nor does it set up a
//   stack frame. It also doesn't know its args.
//   As a result, we can only use DX, R12, and R13
//   (see https://go.dev/src/cmd/compile/abi-internal#amd64-architecture).
//
// The runtime protects lookupContext from asynchronous GC pauses,
// and until we hand over to the context, it is our responsibility
// not to cause any synchronous ones.
TEXT ·lookupContext(SB),(NOSPLIT|WRAPPER|NOFRAME),$0-0
	NO_LOCAL_POINTERS
	// NO_LOCAL_POINTERS is exactly as truthful as a NO_LOCAL_POINTERS
	// in the restored context (typically makeFuncStub, so a lie).
	// Note that the extra stack word at (SP), the context key,
	// is not a pointer in the GC sense as it points into the thunk.

	MOVQ ·thunkContexts+thunkContextMap_contextMappingsBase(SB), R12
	// R12 = &contextMappings[0], load counterpart to the store in
	// thunkContextMap.allocNewThunkMapping.
	// At this point, the context mappings pointer may have become
	// invisible to the GC, so one more reason not to trigger a cycle.
	POPQ DX // DX = thunkAddr + fuzz, also fixes stack
	SUBQ $contextMapping__size, R12
	PCALIGN $16
linearSearch:
	MOVQ DX, R13 // R13 = thunkAddr + fuzz
	ADDQ $contextMapping__size, R12 // R12 = &contextMappings[i]
	SUBQ contextMapping_PCThunkBase(R12), R13
	JB linearSearch
	// thunkAddr >= PCThunkBase
	CMPQ R13, $const_thunkMappingBytes
	JAE linearSearch
	// 0 <= thunkAddr - PCThunkBase < thunkMappingBytes
contextLookup:
	MOVQ contextMapping_Contexts(R12), R12 // R12 = contextMappings[i].Contexts
	SHRQ $const_contextThunkSizeLog2, R13 // R13 = thunk number in this mapping
	MOVQ (R12)(R13*8), DX // DX = Contexts[thunk number]
	MOVQ (DX), R13
	JMP R13 // TODO: could use JMP (DX) instead but that fails spectre mitigations

// structOfIfaceMethodCall handles calls to methods promoted from
// interface fields on StructOf-generated pointer types.
// It simply adds the interface field offset to the pointer receiver
// and loads the method and its receiver.
// All other arguments and the caller's frame remain unchanged.
TEXT ·structOfIfaceMethodCall(SB),(NOSPLIT|WRAPPER|NOFRAME),$0-0
	NO_LOCAL_POINTERS
	TESTQ AX, AX
	JE nilReceiver
	MOVL const_structOfIfaceMethodFieldOffset(DX), R12
	ADDQ AX, R12
	MOVQ nonEmptyInterface_itab(R12), R13
	TESTQ R13, R13
	JE nilInterface
	MOVQ nonEmptyInterface_word(R12), AX
	MOVL const_structOfIfaceMethodMethodIdx(DX), DX
	MOVQ const_structOfIfaceMethodFunOffset(R13)(DX*8), R13
	JMP R13
	// TODO: could also provoke faults like the compiler does
	// in its wrapper methods. But this gives reflect-related panic messages.
nilReceiver:
	JMP ·structOfIfaceMethodNilReceiver(SB)
nilInterface:
	JMP ·structOfIfaceMethodNilInterface(SB)

// An interface-only value receiver uses AX/BX. Removing the itab shifts
// integer arguments left one register; eligible stack slots do not move.
TEXT ·structOfIfaceValueTail(SB),(NOSPLIT|WRAPPER|NOFRAME),$0-0
	NO_LOCAL_POINTERS
	TESTQ AX, AX
	JE valueNilInterface
	MOVL const_structOfIfaceMethodMethodIdx(DX), R12
	MOVQ const_structOfIfaceMethodFunOffset(AX)(R12*8), R13
	MOVQ BX, AX
	MOVQ CX, BX
	MOVQ DI, CX
	MOVQ SI, DI
	MOVQ R8, SI
	MOVQ R9, R8
	MOVQ R10, R9
	MOVQ R11, R10
	JMP R13
valueNilInterface:
	JMP ·structOfIfaceMethodNilInterface(SB)

// Match makeFuncStub's runtime-recognized dynamic argument map and locals.
TEXT ·structOfIfaceValueCall(SB),(NOSPLIT|WRAPPER),$312
	NO_LOCAL_POINTERS
	LEAQ LOCAL_REGARGS(SP), R12
	CALL runtime·spillArgs(SB)
	MOVQ DX, 24(SP)
	MOVQ DX, 0(SP)
	MOVQ R12, 8(SP)
	CALL ·moveMakeFuncArgPtrs(SB)
	MOVQ 24(SP), DX
	MOVQ DX, 0(SP)
	LEAQ argframe+0(FP), CX
	MOVQ CX, 8(SP)
	MOVB $0, LOCAL_RETVALID(SP)
	LEAQ LOCAL_RETVALID(SP), AX
	MOVQ AX, 16(SP)
	LEAQ LOCAL_REGARGS(SP), AX
	MOVQ AX, 24(SP)
	CALL ·callStructOfIfaceValue(SB)
	LEAQ LOCAL_REGARGS(SP), R12
	CALL runtime·unspillArgs(SB)
	RET
