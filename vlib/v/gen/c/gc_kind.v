module c

// GcKind names the garbage-collection backend the build's defines select.
enum GcKind {
	none
	boehm
	vgc
	prealloc
}

// gc_kind reports the GC backend selected by the build's `-d` defines.
// `gcboehm` wins over `vgc`, which wins over `prealloc`, mirroring the
// order in which the emission sites below used to test the defines. It
// reads compile_defines live, so callers and tests that set the defines
// directly always see the current selection.
fn (g &FlatGen) gc_kind() GcKind {
	if 'gcboehm' in g.compile_defines {
		return .boehm
	}
	if 'vgc' in g.compile_defines {
		return .vgc
	}
	if 'prealloc' in g.compile_defines {
		return .prealloc
	}
	return .none
}
