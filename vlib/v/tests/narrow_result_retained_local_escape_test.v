// vtest vflags: -enable-globals
// A frame whose only Result unwrap is a zero-argument narrow scalar call must
// still move a local to the heap when a callee keeps its address through a
// `mut` receiver, a `mut` parameter, a local alias, a wrapper value, an append,
// a dereferenced out-parameter, an interface method, a spawned thread, or a
// channel send (plain or as a `select` send arm), or an address stored as a
// pointer-sized integer (cast in the callee or passed as an integer argument).
import time

__global narrow_result_uint_addr = uint(0)
__global narrow_result_u64_addr = u64(0)
__global narrow_result_u64_arg_addr = u64(0)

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

fn spawn_worker(p &Val, ch chan int) {
	time.sleep(20 * time.millisecond)
	ch <- p.v
}

fn spawner(p &Val, ch chan int) {
	spawn spawn_worker(p, ch)
}

fn go_spawner(p &Val, ch chan int) {
	go spawn_worker(p, ch)
}

fn send_ptr(ch chan &Val, p &Val) {
	ch <- p
}

fn select_send_ptr(ch chan &Val, p &Val) {
	select {
		ch <- p {
		}
	}
}

fn keep_uint(p &Val) {
	narrow_result_uint_addr = uint(p)
}

fn keep_u64(p &Val) {
	narrow_result_u64_addr = u64(voidptr(p))
}

fn keep_u64_arg(a u64) {
	narrow_result_u64_arg_addr = a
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

@[noinline]
fn w10(seed int, ch chan int) u8 {
	local := Val{seed}
	spawner(&local, ch)
	return read() or { 0 }
}

@[noinline]
fn w11(seed int, ch chan int) u8 {
	local := Val{seed}
	go_spawner(&local, ch)
	return read() or { 0 }
}

@[noinline]
fn w12(seed int, ch chan &Val) u8 {
	local := Val{seed}
	send_ptr(ch, &local)
	return read() or { 0 }
}

@[noinline]
fn w13(seed int, ch chan &Val) u8 {
	local := Val{seed}
	select_send_ptr(ch, &local)
	return read() or { 0 }
}

@[noinline]
fn w14(seed int) ! {
	mut local := Val{seed}
	keep_uint(&local)
	assert read()! == 7
}

@[noinline]
fn w15(seed int) ! {
	mut local := Val{seed}
	keep_u64(&local)
	assert read()! == 7
}

@[noinline]
fn w16(seed int) ! {
	mut local := Val{seed}
	keep_u64_arg(u64(voidptr(&local)))
	assert read()! == 7
}

fn test_narrow_result_frame_keeps_integer_encoded_addresses_on_heap() {
	w14(34)!
	churn(5)
	assert unsafe { &Val(voidptr(narrow_result_uint_addr)) }.v == 34
	w15(35)!
	churn(5)
	assert unsafe { &Val(voidptr(narrow_result_u64_addr)) }.v == 35
	w16(36)!
	churn(5)
	assert unsafe { &Val(voidptr(narrow_result_u64_arg_addr)) }.v == 36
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
	ch := chan int{cap: 1}
	w10(30, ch)
	churn(5)
	got30 := <-ch
	assert got30 == 30
	w11(31, ch)
	churn(5)
	got31 := <-ch
	assert got31 == 31
	pch := chan &Val{cap: 1}
	w12(32, pch)
	churn(5)
	got32 := <-pch
	assert got32.v == 32
	w13(33, pch)
	churn(5)
	got33 := <-pch
	assert got33.v == 33
}
