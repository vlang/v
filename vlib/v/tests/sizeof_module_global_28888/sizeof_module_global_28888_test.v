module main

import globals28888

// https://github.com/vlang/v/issues/28888
fn test_sizeof_unqualified_module_global() {
	assert globals28888.bar_size() == 32
	assert globals28888.bar_size() == sizeof([4]u64)
}

fn test_sizeof_struct_module_global() {
	assert globals28888.point_size() == sizeof(globals28888.Point)
}

fn test_sizeof_module_globals_in_expressions() {
	assert globals28888.sum_size() == 34
	assert globals28888.const_size() == 32
	assert globals28888.generic_size(u16(1)) == 34
	assert globals28888.generic_size(u64(1)) == 40
}

fn test_sizeof_exported_module_global() {
	assert globals28888.exported_size() == 10
}

struct Context {
	width u16
}

struct Holder {
	ctx &Context = unsafe { nil }
}

struct AppState {
	Holder
}

struct NestedState {
	AppState
}

struct ShadowState {
	Holder
	ctx u8
}

struct GenericHolder[T] {
	ctx T
}

struct GenericState[T] {
	GenericHolder[T]
}

type AppAlias = AppState

type AppPointer = &AppAlias

__global (
	app               AppState
	app_pointer       &AppState
	nested            NestedState
	shadow            ShadowState
	generic           GenericState[u64]
	app_alias         AppAlias
	app_pointer_alias AppPointer
)

fn test_sizeof_promoted_global_fields() {
	assert sizeof(app.ctx) == sizeof(&Context)
	assert sizeof(app_pointer.ctx) == sizeof(&Context)
	assert sizeof(nested.ctx) == sizeof(&Context)
	assert sizeof(app.ctx.width) == sizeof(u16)
	assert sizeof(app_pointer.ctx.width) == sizeof(u16)
	assert sizeof(nested.ctx.width) == sizeof(u16)
	assert sizeof(shadow.ctx) == sizeof(u8)
	assert sizeof(generic.ctx) == sizeof(u64)
	assert sizeof(app_alias.ctx.width) == sizeof(u16)
	assert sizeof(app_pointer_alias.ctx.width) == sizeof(u16)
	globals28888.check_embedded_field_sizes()
}
