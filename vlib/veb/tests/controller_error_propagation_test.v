import veb

pub struct BadReturnApp {}

struct BadReturnContext {
	veb.Context
}

@['/bad'; get]
pub fn (app &BadReturnApp) bad(mut ctx BadReturnContext) string {
	return 'not a veb.Result'
}

pub struct ConflictLeaf {}

struct ConflictContext {
	veb.Context
}

pub fn (app &ConflictLeaf) leaf(mut ctx ConflictContext) veb.Result {
	return ctx.text('leaf')
}

pub struct ConflictParent {
	veb.Controller
}

@['/nested/leaf'; get]
pub fn (app &ConflictParent) conflicting_leaf(mut ctx ConflictContext) veb.Result {
	return ctx.text('leaf')
}

fn test_controller_propagates_generate_routes_error() {
	mut app := &BadReturnApp{}
	mut caught := ''
	veb.controller[BadReturnApp, BadReturnContext]('/bad', mut app) or {
		caught = err.msg()
	}
	assert caught.contains('invalid return type'), caught
}

fn test_controller_propagates_duplicate_route_error() {
	mut leaf := &ConflictLeaf{}
	mut app := &ConflictParent{}
	app.register_controller[ConflictLeaf, ConflictContext]('/nested', mut leaf)!
	mut caught := ''
	veb.controller[ConflictParent, ConflictContext]('/parent', mut app) or {
		caught = err.msg()
	}
	assert caught.contains('conflicting paths'), caught
	assert caught.contains('/nested/leaf'), caught
}
