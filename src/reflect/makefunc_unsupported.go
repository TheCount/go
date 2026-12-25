// Copyright 2012 The Go Authors. All rights reserved.
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

//go:build !linux

package reflect

import (
	"errors"
)

const contextThunkSize = 8

type thunkContextMapOSSpecific struct{}

func (tc *thunkContextMapOSSpecific) Close() error {
	return errors.New("not supported")
}

func (tc *thunkContextMapOSSpecific) NewThunkMapping() (uintptr, error) {
	return 0, errors.New("not supported")
}
