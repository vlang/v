module globals28888

struct EmbeddedContext {
	width u16
}

struct EmbeddedHolder {
	ctx &EmbeddedContext = unsafe { nil }
}

struct EmbeddedAppState {
	EmbeddedHolder
}

__global (
	embedded_app         EmbeddedAppState
	embedded_app_pointer &EmbeddedAppState
)

// check_embedded_field_sizes checks sizeof on promoted fields of module globals.
pub fn check_embedded_field_sizes() {
	assert sizeof(embedded_app.ctx) == sizeof(&EmbeddedContext)
	assert sizeof(embedded_app_pointer.ctx) == sizeof(&EmbeddedContext)
	assert sizeof(embedded_app.ctx.width) == sizeof(u16)
	assert sizeof(embedded_app_pointer.ctx.width) == sizeof(u16)
}
