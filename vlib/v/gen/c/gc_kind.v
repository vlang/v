module c

enum GcKind {
	boehm
	vgc
	prealloc
}

// uses_gc checks each allocator independently because prealloc can coexist with a collector.
fn (g &FlatGen) uses_gc(kind GcKind) bool {
	return match kind {
		.boehm { 'gcboehm' in g.compile_defines }
		.vgc { 'vgc' in g.compile_defines }
		.prealloc { 'prealloc' in g.compile_defines }
	}
}
