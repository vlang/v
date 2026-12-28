// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module sys

// js_default_rand implements the WyRand step with exact 64-bit arithmetic.
// JavaScript number multiplication would lose the high half of the product.
fn js_default_rand(r &SysRNG) int {
	return int(JS.eval('(() => {
		const seed = r.wyState ?? BigInt(Date.now());
		const state = BigInt.asUintN(64, seed + 0x2d358dccaa6c78a5n);
		r.wyState = state;
		const product = (state ^ 0x8bb84b93962eacc9n) * state;
		return Number(BigInt.asUintN(32, product ^ (product >> 64n)));
	})()'))
}

fn js_seed(r &SysRNG, value u32) {
	JS.eval('r.wyState = BigInt(value)')
}
