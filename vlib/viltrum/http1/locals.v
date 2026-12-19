module http1

// set_local leaves a value for the handlers after this one in the chain, as Actix's
// request extensions do: an auth middleware sets the user, the handler reads it with
// local. A name set again takes the new value. At most 8 names; the value must stay
// valid until the response is written (literals, request views and values the
// handler keeps are fine). Values last for one request: after and fetch callbacks
// see none.
pub fn (mut c Context) set_local(name string, value string) {
	for k in 0 .. c.nlocals {
		if c.locals[k].name == name {
			c.locals[k] = HeaderPair{
				name:  name
				value: value
			}
			return
		}
	}
	if c.nlocals == c.locals.len {
		// cold: a panic would take the whole process down (recover cannot catch it)
		$if viltrum_debug ? {
			panic('viltrum: more than 8 locals')
		}
		return
	}
	c.locals[c.nlocals] = HeaderPair{
		name:  name
		value: value
	}
	c.nlocals++
}

// local is the value set_local left under name, none when nothing did.
pub fn (c &Context) local(name string) ?string {
	for k in 0 .. c.nlocals {
		if c.locals[k].name == name {
			return c.locals[k].value
		}
	}
	return none
}
