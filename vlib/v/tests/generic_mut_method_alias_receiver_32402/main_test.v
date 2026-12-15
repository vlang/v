module main

import inner32402

// Regression test for https://github.com/vlang/v/issues/32402
//
// A generic `mut` method called through a cross-module type alias used to
// receive the address of a temporary copy, so its writes were lost.
// `type Ctx = inner32402.Ctx` erases to the parent struct in C; the receiver
// must be passed by address (`&d`), not materialized (`&((T[]){d})[0]`).
type Ctx = inner32402.Ctx

struct SameModInner {
pub mut:
	n int
}

type SameModCtx = SameModInner

fn (mut c SameModInner) set[T](status int, v T) {
	c.n = status
}

fn test_generic_mut_method_through_cross_module_alias() {
	mut d := Ctx{}
	d.set(201, 5)
	assert d.n == 201
}

fn test_generic_mut_method_through_same_module_alias() {
	mut d := SameModCtx{}
	d.set(202, 5)
	assert d.n == 202
}

fn test_non_generic_mut_method_through_cross_module_alias() {
	mut d := Ctx{}
	d.set_plain(203)
	assert d.n == 203
}

fn test_generic_mut_method_direct() {
	mut d := inner32402.Ctx{}
	d.set(204, 5)
	assert d.n == 204
}

fn put_through_mut_parameter(mut c Ctx, status int) {
	c.put(status, 5)
}

fn (mut c Ctx) forward[T](status int, value T) {
	c.put(status, value)
}

struct ContextHolder {
mut:
	ctx Ctx
}

fn test_generic_mut_method_uses_original_alias_parameter_storage() {
	mut local := Ctx{}
	put_through_mut_parameter(mut local, 205)
	assert local.n == 205
	local.forward(206, 'value')
	assert local.n == 206

	mut pointer := &Ctx{}
	put_through_mut_parameter(mut pointer, 207)
	assert pointer.n == 207
	pointer.put(208, true)
	assert pointer.n == 208

	mut holder := ContextHolder{}
	holder.ctx.put(209, 5)
	assert holder.ctx.n == 209
	put_through_mut_parameter(mut holder.ctx, 210)
	assert holder.ctx.n == 210

	mut contexts := [Ctx{}]
	contexts[0].put(211, 5)
	assert contexts[0].n == 211
	put_through_mut_parameter(mut contexts[0], 212)
	assert contexts[0].n == 212
}
