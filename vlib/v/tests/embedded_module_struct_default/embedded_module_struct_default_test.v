module main

import embedded_module_struct_default.inner

struct Type {
mut:
	idx int
}

// An embed of a struct from another module can have a default value, like a local embed.
struct One {
	inner.Type = inner.Type{
		idx: 8
	}
mut:
	one int
}

// The local `Type` and the imported `inner.Type` are different structs with the same name.
struct Local {
	Type = Type{
		idx: 7
	}
}

fn test_imported_embed_default() {
	o := One{}
	assert o.idx == 8
	assert o.Type.idx == 8
	assert o.get() == 8
	assert o.one == 0
	explicit := One{
		Type: inner.Type{
			idx: 3
		}
	}
	assert explicit.idx == 3
	promoted := One{
		idx: 5
	}
	assert promoted.idx == 5
}

fn test_local_embed_default_with_the_same_name() {
	assert Local{}.idx == 7
}
