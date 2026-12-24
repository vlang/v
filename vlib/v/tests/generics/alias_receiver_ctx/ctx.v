module alias_receiver_ctx

pub struct Context {
pub:
	body string
pub mut:
	reads int
}

// read returns a T with the body in its string fields, and counts the call.
pub fn (mut c Context) read[T]() !T {
	c.reads++
	mut out := T{}
	$for field in T.fields {
		$if field.typ is string {
			out.$(field.name) = c.body
		}
	}
	return out
}

// size returns the size of T.
pub fn (c &Context) size[T]() int {
	return int(sizeof(T))
}
