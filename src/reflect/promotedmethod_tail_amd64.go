// Copyright 2026 The Go Authors. All rights reserved.
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

package reflect

import "internal/abi"

// Entries are ordered by receiver register count r=2..9, then itab register
// k=0..r-2. The entry encodes both interface location and argument shift.
var structOfIfaceRegisterTails = [...]uintptr{
	abi.FuncPCABI0(structOfIfaceValueTail2_0),
	abi.FuncPCABI0(structOfIfaceValueTail3_0),
	abi.FuncPCABI0(structOfIfaceValueTail3_1),
	abi.FuncPCABI0(structOfIfaceValueTail4_0),
	abi.FuncPCABI0(structOfIfaceValueTail4_1),
	abi.FuncPCABI0(structOfIfaceValueTail4_2),
	abi.FuncPCABI0(structOfIfaceValueTail5_0),
	abi.FuncPCABI0(structOfIfaceValueTail5_1),
	abi.FuncPCABI0(structOfIfaceValueTail5_2),
	abi.FuncPCABI0(structOfIfaceValueTail5_3),
	abi.FuncPCABI0(structOfIfaceValueTail6_0),
	abi.FuncPCABI0(structOfIfaceValueTail6_1),
	abi.FuncPCABI0(structOfIfaceValueTail6_2),
	abi.FuncPCABI0(structOfIfaceValueTail6_3),
	abi.FuncPCABI0(structOfIfaceValueTail6_4),
	abi.FuncPCABI0(structOfIfaceValueTail7_0),
	abi.FuncPCABI0(structOfIfaceValueTail7_1),
	abi.FuncPCABI0(structOfIfaceValueTail7_2),
	abi.FuncPCABI0(structOfIfaceValueTail7_3),
	abi.FuncPCABI0(structOfIfaceValueTail7_4),
	abi.FuncPCABI0(structOfIfaceValueTail7_5),
	abi.FuncPCABI0(structOfIfaceValueTail8_0),
	abi.FuncPCABI0(structOfIfaceValueTail8_1),
	abi.FuncPCABI0(structOfIfaceValueTail8_2),
	abi.FuncPCABI0(structOfIfaceValueTail8_3),
	abi.FuncPCABI0(structOfIfaceValueTail8_4),
	abi.FuncPCABI0(structOfIfaceValueTail8_5),
	abi.FuncPCABI0(structOfIfaceValueTail8_6),
	abi.FuncPCABI0(structOfIfaceValueTail9_0),
	abi.FuncPCABI0(structOfIfaceValueTail9_1),
	abi.FuncPCABI0(structOfIfaceValueTail9_2),
	abi.FuncPCABI0(structOfIfaceValueTail9_3),
	abi.FuncPCABI0(structOfIfaceValueTail9_4),
	abi.FuncPCABI0(structOfIfaceValueTail9_5),
	abi.FuncPCABI0(structOfIfaceValueTail9_6),
	abi.FuncPCABI0(structOfIfaceValueTail9_7),
}

func structOfIfaceTailEntry(
	src, dst abiDesc, itab, data structOfIfaceLoc, frameSize uintptr,
) (uintptr, uint8, bool) {
	recv := src.call.stepsForValue(0)
	stack := recv[0].kind == abiStepStack
	shift, id := 0, 0
	if stack {
		// Only the receiver occupies source stack argument space. The target
		// owns the reused argument/spill area; no live caller locals are moved.
		// No stack results means RET needs neither relocation nor an adapter.
		if src.call.iregs > 8 || src.call.fregs != 0 || dst.call.fregs != 0 ||
			src.stackCallArgsSize != recv[0].size || dst.stackCallArgsSize != 0 ||
			src.ret.stackBytes != 0 || dst.ret.stackBytes != 0 {
			return 0, 0, false
		}
		shift, id = -1, len(structOfIfaceRegisterTails)
	} else {
		r, k := len(recv), int(itab.offset)
		if r < 2 || r > 9 || itab.kind != uint8(abiStepIntReg) ||
			data.kind != uint8(abiStepPointer) || k >= r-1 ||
			data.offset != itab.offset+1 || src.retOffset != dst.retOffset {
			return 0, 0, false
		}
		for i, step := range recv {
			if (step.kind != abiStepIntReg && step.kind != abiStepPointer) ||
				step.ireg != i {
				return 0, 0, false
			}
		}
		// Preserve the original interface-only entry's float argument support.
		if r != 2 && (src.call.fregs != 0 || dst.call.fregs != 0) {
			return 0, 0, false
		}
		shift, id = r-1, (r-2)*(r-1)/2+k
	}
	if frameSize > align(src.retOffset+src.ret.stackBytes, 8)+src.spill {
		return 0, 0, false
	}
	for i := 1; i < len(src.call.valueStart); i++ {
		a, b := src.call.stepsForValue(i), dst.call.stepsForValue(i)
		if len(a) != len(b) {
			return 0, 0, false
		}
		for j, from := range a {
			to := b[j]
			switch from.kind {
			case abiStepStack:
				if stack || from != to {
					return 0, 0, false
				}
			case abiStepFloatReg:
				if from != to {
					return 0, 0, false
				}
			default:
				if from.kind != to.kind || from.size != to.size ||
					from.offset != to.offset || from.ireg != to.ireg+shift {
					return 0, 0, false
				}
			}
		}
	}
	if stack {
		return abi.FuncPCABI0(structOfIfaceValueStackTail), uint8(id), true
	}
	return structOfIfaceRegisterTails[id], uint8(id), true
}

func structOfIfaceValueTail2_0()
func structOfIfaceValueTail3_0()
func structOfIfaceValueTail3_1()
func structOfIfaceValueTail4_0()
func structOfIfaceValueTail4_1()
func structOfIfaceValueTail4_2()
func structOfIfaceValueTail5_0()
func structOfIfaceValueTail5_1()
func structOfIfaceValueTail5_2()
func structOfIfaceValueTail5_3()
func structOfIfaceValueTail6_0()
func structOfIfaceValueTail6_1()
func structOfIfaceValueTail6_2()
func structOfIfaceValueTail6_3()
func structOfIfaceValueTail6_4()
func structOfIfaceValueTail7_0()
func structOfIfaceValueTail7_1()
func structOfIfaceValueTail7_2()
func structOfIfaceValueTail7_3()
func structOfIfaceValueTail7_4()
func structOfIfaceValueTail7_5()
func structOfIfaceValueTail8_0()
func structOfIfaceValueTail8_1()
func structOfIfaceValueTail8_2()
func structOfIfaceValueTail8_3()
func structOfIfaceValueTail8_4()
func structOfIfaceValueTail8_5()
func structOfIfaceValueTail8_6()
func structOfIfaceValueTail9_0()
func structOfIfaceValueTail9_1()
func structOfIfaceValueTail9_2()
func structOfIfaceValueTail9_3()
func structOfIfaceValueTail9_4()
func structOfIfaceValueTail9_5()
func structOfIfaceValueTail9_6()
func structOfIfaceValueTail9_7()
func structOfIfaceValueStackTail()
