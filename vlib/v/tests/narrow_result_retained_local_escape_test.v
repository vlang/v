// A frame whose only Result unwrap is a zero-argument narrow scalar call must
// still move a local to the heap when a callee keeps its address through a
// `mut` receiver, a `mut` parameter, a local alias, a wrapper value, an append,
// a dereferenced out-parameter, or an interface method.
struct Val {
mut:
	v int
}

struct Keeper {
mut:
	p  &Val = unsafe { nil }
	w  Wrap
	ps []&Val
}

struct Wrap {
	p &Val = unsafe { nil }
}

interface Storer {
mut:
	store(p &Val)
}

fn (mut k Keeper) keep(p &Val) {
	k.p = p
}

fn keep_mut(mut h Keeper, p &Val) {
	h.p = p
}

fn keep_alias(mut h Keeper, p &Val) {
	q := unsafe { p }
	h.p = q
}

fn keep_wrap(mut h Keeper, p &Val) {
	h.w = unsafe { Wrap{p} }
}

fn keep_push(mut h Keeper, p &Val) {
	h.ps << p
}

fn keep_arr(mut a []&Val, p &Val) {
	a << p
}

fn keep_deref(out &&Val, p &Val) {
	unsafe {
		*out = p
	}
}

fn (mut k Keeper) store(p &Val) {
	k.p = p
}

fn read() !u8 {
	return 7
}

@[noinline]
fn churn(n int) int {
	mut a := [64]int{}
	for i in 0 .. 64 {
		a[i] = n + i
	}
	return a[63]
}

@[noinline]
fn w2(mut k Keeper, seed int) u8 {
	local := Val{seed}
	k.keep(&local)
	return read() or { 0 }
}

@[noinline]
fn w3(mut k Keeper, seed int) u8 {
	local := Val{seed}
	keep_mut(mut k, &local)
	return read() or { 0 }
}

@[noinline]
fn w4(mut k Keeper, seed int) u8 {
	local := Val{seed}
	keep_alias(mut k, &local)
	return read() or { 0 }
}

@[noinline]
fn w5(mut k Keeper, seed int) u8 {
	local := Val{seed}
	keep_wrap(mut k, &local)
	return read() or { 0 }
}

@[noinline]
fn w6(mut k Keeper, seed int) u8 {
	local := Val{seed}
	keep_push(mut k, &local)
	return read() or { 0 }
}

@[noinline]
fn w7(mut a []&Val, seed int) u8 {
	local := Val{seed}
	keep_arr(mut a, &local)
	return read() or { 0 }
}

@[noinline]
fn w8(out &&Val, seed int) u8 {
	local := Val{seed}
	keep_deref(out, &local)
	return read() or { 0 }
}

@[noinline]
fn w9(mut s Storer, seed int) u8 {
	local := Val{seed}
	s.store(&local)
	return read() or { 0 }
}

fn test_narrow_result_frame_keeps_retained_locals_on_heap() {
	mut k := Keeper{}
	w2(mut k, 22)
	churn(5)
	assert k.p.v == 22
	w3(mut k, 23)
	churn(5)
	assert k.p.v == 23
	w4(mut k, 24)
	churn(5)
	assert k.p.v == 24
	w5(mut k, 25)
	churn(5)
	assert k.w.p.v == 25
	w6(mut k, 26)
	churn(5)
	assert k.ps[0].v == 26
	mut a := []&Val{}
	w7(mut a, 27)
	churn(5)
	assert a[0].v == 27
	mut slot := &Val(unsafe { nil })
	w8(&slot, 28)
	churn(5)
	assert slot.v == 28
	mut k2 := Keeper{}
	mut s := Storer(k2)
	w9(mut s, 29)
	churn(5)
	if mut s is Keeper {
		assert s.p.v == 29
	}
}
