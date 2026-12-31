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

// VALUE_SHIFTr drops the first r-1 receiver words from the argument registers
// (except AX, which will hold the interface data as new receiver),
// to prepare for a method call on an embedded interface.
// Stack is not touched (this is the case if there are at most
// 9-r parameter words beyond the receiver,
// plus in some additional cases that don't require moving things on the stack).
#define VALUE_SHIFT2 MOVQ CX, BX; MOVQ DI, CX; MOVQ SI, DI; MOVQ R8, SI; \
	MOVQ R9, R8; MOVQ R10, R9; MOVQ R11, R10
#define VALUE_SHIFT3 MOVQ DI, BX; MOVQ SI, CX; MOVQ R8, DI; MOVQ R9, SI; \
	MOVQ R10, R8; MOVQ R11, R9
#define VALUE_SHIFT4 MOVQ SI, BX; MOVQ R8, CX; MOVQ R9, DI; MOVQ R10, SI; \
	MOVQ R11, R8
#define VALUE_SHIFT5 MOVQ R8, BX; MOVQ R9, CX; MOVQ R10, DI; MOVQ R11, SI
#define VALUE_SHIFT6 MOVQ R9, BX; MOVQ R10, CX; MOVQ R11, DI
#define VALUE_SHIFT7 MOVQ R10, BX; MOVQ R11, CX
#define VALUE_SHIFT8 MOVQ R11, BX
#define VALUE_SHIFT9

#define VALUE_TAIL(NAME, ITAB, DATA, SHIFT) \
TEXT NAME(SB),(NOSPLIT|WRAPPER|NOFRAME),$0-0; \
	NO_LOCAL_POINTERS; \
	MOVQ ITAB, R13; \
	TESTQ R13, R13; \
	JE nilInterface; \
	MOVQ DATA, R12; \
	MOVL const_structOfIfaceMethodMethodIdx(DX), DX; \
	MOVQ const_structOfIfaceMethodFunOffset(R13)(DX*8), R13; \
	SHIFT; \
	MOVQ R12, AX; \
	JMP R13; \
nilInterface: \
	JMP ·structOfIfaceMethodNilInterface(SB)

VALUE_TAIL(·structOfIfaceValueTail2_0, AX, BX, VALUE_SHIFT2)
VALUE_TAIL(·structOfIfaceValueTail3_0, AX, BX, VALUE_SHIFT3)
VALUE_TAIL(·structOfIfaceValueTail3_1, BX, CX, VALUE_SHIFT3)
VALUE_TAIL(·structOfIfaceValueTail4_0, AX, BX, VALUE_SHIFT4)
VALUE_TAIL(·structOfIfaceValueTail4_1, BX, CX, VALUE_SHIFT4)
VALUE_TAIL(·structOfIfaceValueTail4_2, CX, DI, VALUE_SHIFT4)
VALUE_TAIL(·structOfIfaceValueTail5_0, AX, BX, VALUE_SHIFT5)
VALUE_TAIL(·structOfIfaceValueTail5_1, BX, CX, VALUE_SHIFT5)
VALUE_TAIL(·structOfIfaceValueTail5_2, CX, DI, VALUE_SHIFT5)
VALUE_TAIL(·structOfIfaceValueTail5_3, DI, SI, VALUE_SHIFT5)
VALUE_TAIL(·structOfIfaceValueTail6_0, AX, BX, VALUE_SHIFT6)
VALUE_TAIL(·structOfIfaceValueTail6_1, BX, CX, VALUE_SHIFT6)
VALUE_TAIL(·structOfIfaceValueTail6_2, CX, DI, VALUE_SHIFT6)
VALUE_TAIL(·structOfIfaceValueTail6_3, DI, SI, VALUE_SHIFT6)
VALUE_TAIL(·structOfIfaceValueTail6_4, SI, R8, VALUE_SHIFT6)
VALUE_TAIL(·structOfIfaceValueTail7_0, AX, BX, VALUE_SHIFT7)
VALUE_TAIL(·structOfIfaceValueTail7_1, BX, CX, VALUE_SHIFT7)
VALUE_TAIL(·structOfIfaceValueTail7_2, CX, DI, VALUE_SHIFT7)
VALUE_TAIL(·structOfIfaceValueTail7_3, DI, SI, VALUE_SHIFT7)
VALUE_TAIL(·structOfIfaceValueTail7_4, SI, R8, VALUE_SHIFT7)
VALUE_TAIL(·structOfIfaceValueTail7_5, R8, R9, VALUE_SHIFT7)
VALUE_TAIL(·structOfIfaceValueTail8_0, AX, BX, VALUE_SHIFT8)
VALUE_TAIL(·structOfIfaceValueTail8_1, BX, CX, VALUE_SHIFT8)
VALUE_TAIL(·structOfIfaceValueTail8_2, CX, DI, VALUE_SHIFT8)
VALUE_TAIL(·structOfIfaceValueTail8_3, DI, SI, VALUE_SHIFT8)
VALUE_TAIL(·structOfIfaceValueTail8_4, SI, R8, VALUE_SHIFT8)
VALUE_TAIL(·structOfIfaceValueTail8_5, R8, R9, VALUE_SHIFT8)
VALUE_TAIL(·structOfIfaceValueTail8_6, R9, R10, VALUE_SHIFT8)
VALUE_TAIL(·structOfIfaceValueTail9_0, AX, BX, VALUE_SHIFT9)
VALUE_TAIL(·structOfIfaceValueTail9_1, BX, CX, VALUE_SHIFT9)
VALUE_TAIL(·structOfIfaceValueTail9_2, CX, DI, VALUE_SHIFT9)
VALUE_TAIL(·structOfIfaceValueTail9_3, DI, SI, VALUE_SHIFT9)
VALUE_TAIL(·structOfIfaceValueTail9_4, SI, R8, VALUE_SHIFT9)
VALUE_TAIL(·structOfIfaceValueTail9_5, R8, R9, VALUE_SHIFT9)
VALUE_TAIL(·structOfIfaceValueTail9_6, R9, R10, VALUE_SHIFT9)
VALUE_TAIL(·structOfIfaceValueTail9_7, R10, R11, VALUE_SHIFT9)

// Only the receiver occupies incoming stack argument space. The selected
// target needs no stack arguments/results, and its spill area fits.
TEXT ·structOfIfaceValueStackTail(SB),(NOSPLIT|WRAPPER|NOFRAME),$0-0
	NO_LOCAL_POINTERS
	MOVL const_structOfIfaceMethodFieldOffset(DX), R12
	LEAQ 8(SP)(R12*1), R12
	MOVQ nonEmptyInterface_itab(R12), R13
	TESTQ R13, R13
	JE valueStackNil
	MOVQ nonEmptyInterface_word(R12), R12
	MOVL const_structOfIfaceMethodMethodIdx(DX), DX
	MOVQ const_structOfIfaceMethodFunOffset(R13)(DX*8), R13
	MOVQ R10, R11
	MOVQ R9, R10
	MOVQ R8, R9
	MOVQ SI, R8
	MOVQ DI, SI
	MOVQ CX, DI
	MOVQ BX, CX
	MOVQ AX, BX
	MOVQ R12, AX
	JMP R13
valueStackNil:
	JMP ·structOfIfaceMethodNilInterface(SB)

// Program dispatch preserves X0..X2 and snapshots integer inputs in X3..X11.
// X12 and X13 hold the data and target. Neither frame has a safepoint.
TEXT ·structOfIfaceProgramCall(SB),(NOSPLIT|WRAPPER|NOFRAME),$0-0
	NO_LOCAL_POINTERS
	MOVQ AX, X3
	MOVQ BX, X4
	MOVQ CX, X5
	MOVQ DI, X6
	MOVQ SI, X7
	MOVQ R8, X8
	MOVQ R9, X9
	MOVQ R10, X10
	MOVQ R11, X11
	MOVQ structOfIfaceProgramCtx_program(DX), DX
	MOVL (DX), R13
	MOVQ R13, X14
	ADDQ $4, DX
	CALL ·structOfIfaceProgramLoad(SB)
	TESTQ R12, R12
	JE programNilInterface
	MOVQ R12, X13
	CALL ·structOfIfaceProgramLoad(SB)
	MOVQ R12, X12
	MOVQ X13, R13
	MOVQ X14, R12
	MOVQ const_structOfIfaceMethodFunOffset(R13)(R12*8), R13
	MOVQ R13, X13
	CALL ·structOfIfaceProgramLoad(SB)
	MOVQ R12, BX
	CALL ·structOfIfaceProgramLoad(SB)
	MOVQ R12, CX
	CALL ·structOfIfaceProgramLoad(SB)
	MOVQ R12, DI
	CALL ·structOfIfaceProgramLoad(SB)
	MOVQ R12, SI
	CALL ·structOfIfaceProgramLoad(SB)
	MOVQ R12, R8
	CALL ·structOfIfaceProgramLoad(SB)
	MOVQ R12, R9
	CALL ·structOfIfaceProgramLoad(SB)
	MOVQ R12, R10
	CALL ·structOfIfaceProgramLoad(SB)
	MOVQ R12, R11
	MOVBLZX (DX), R13
	CMPQ R13, $255
	JE programFloat0Unchanged
	CALL ·structOfIfaceProgramLoad(SB)
	MOVQ R12, X0
	JMP programFloat1
programFloat0Unchanged:
	INCQ DX
programFloat1:
	MOVBLZX (DX), R13
	CMPQ R13, $255
	JE programFloat1Unchanged
	CALL ·structOfIfaceProgramLoad(SB)
	MOVQ R12, X1
	JMP programFloat2
programFloat1Unchanged:
	INCQ DX
programFloat2:
	MOVBLZX (DX), R13
	CMPQ R13, $255
	JE programFloat2Unchanged
	CALL ·structOfIfaceProgramLoad(SB)
	MOVQ R12, X2
programFloat2Unchanged:
	MOVQ X12, AX
	MOVQ X13, R13
	JMP R13
programNilInterface:
	JMP ·structOfIfaceMethodNilInterface(SB)

// DX points into an immutable validated program. Return the next operand in
// R12, clobbering only R13 and DX. The extra CALL word accounts for 16(SP).
TEXT ·structOfIfaceProgramLoad(SB),(NOSPLIT|NOFRAME),$0-0
	NO_LOCAL_POINTERS
	MOVBLZX (DX), R13
	INCQ DX
	CMPQ R13, $0
	JE programReg0
	CMPQ R13, $1
	JE programReg1
	CMPQ R13, $2
	JE programReg2
	CMPQ R13, $3
	JE programReg3
	CMPQ R13, $4
	JE programReg4
	CMPQ R13, $5
	JE programReg5
	CMPQ R13, $6
	JE programReg6
	CMPQ R13, $7
	JE programReg7
	CMPQ R13, $8
	JE programReg8
	MOVBLZX (DX), R12
	INCQ DX
	CMPQ R13, $9
	JE programStack1
	CMPQ R13, $10
	JE programStack2
	CMPQ R13, $11
	JE programStack4
	MOVQ 16(SP)(R12*1), R12
	RET
programStack1:
	MOVBLZX 16(SP)(R12*1), R12
	RET
programStack2:
	MOVWLZX 16(SP)(R12*1), R12
	RET
programStack4:
	MOVL 16(SP)(R12*1), R12
	RET
programReg0:
	MOVQ X3, R12
	RET
programReg1:
	MOVQ X4, R12
	RET
programReg2:
	MOVQ X5, R12
	RET
programReg3:
	MOVQ X6, R12
	RET
programReg4:
	MOVQ X7, R12
	RET
programReg5:
	MOVQ X8, R12
	RET
programReg6:
	MOVQ X9, R12
	RET
programReg7:
	MOVQ X10, R12
	RET
programReg8:
	MOVQ X11, R12
	RET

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
