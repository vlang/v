module main

import fontstash

#include "@VMODROOT/cstruct.h"

fn test_c_struct_fields_are_pub() {
	params := &C.FONSparams{
		width:        512
		height:       512
		flags:        0
		userPtr:      unsafe { nil }
		renderCreate: fn (uptr voidptr, width i32, height i32) i32 {
			return 1
		}
		renderResize: fn (uptr voidptr, width i32, height i32) i32 {
			return 1
		}
		renderUpdate: fn (uptr voidptr, rect &i32, data &u8) {}
		renderDraw:   fn (uptr voidptr, verts &f32, tcoords &f32, colors &u32, nverts i32) {}
		renderDelete: fn (uptr voidptr) {}
	}

	context := fontstash.create_internal(params)
	// After porting sfons/fontstash to V, C.FONScontext now has public fields
	// so the string representation shows the fields instead of being empty
	assert context.str().starts_with('fontstash.Context(C.FONScontext{')
}

struct Foo {
	a int = 3
}

struct C.Bar {
	a int = 3
	b f64
}

struct FooBar {
	foo Foo
	bar C.Bar
}

fn test_main() {
	a := dump(Foo{})
	b := dump(C.Bar{})
	c := dump(FooBar{})

	assert a.a == b.a
	assert b.a == c.bar.a
	assert b.b == c.bar.b
}
