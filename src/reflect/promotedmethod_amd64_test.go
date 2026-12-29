// Copyright 2026 The Go Authors. All rights reserved.
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

package reflect_test

import (
	"reflect"
	"testing"
)

func TestStructOfInterfaceContextSize(t *testing.T) {
	if got := reflect.StructOfInterfaceContextSize; got != 16 {
		t.Fatalf("compact context size = %d, want 16", got)
	}
}
