// vtest batch: allowed
module c

fn test_gc_kind_reads_compile_defines() {
	mut g := FlatGen.new()
	assert g.gc_kind() == .none
	g.compile_defines = ['vgc']
	assert g.gc_kind() == .vgc
	g.compile_defines = ['gcboehm']
	assert g.gc_kind() == .boehm
	g.compile_defines = ['prealloc']
	assert g.gc_kind() == .prealloc
	g.compile_defines = []
	assert g.gc_kind() == .none
}

fn test_gc_kind_precedence() {
	mut g := FlatGen.new()
	// gcboehm wins over vgc, which wins over prealloc.
	g.compile_defines = ['prealloc', 'vgc']
	assert g.gc_kind() == .vgc
	g.compile_defines = ['prealloc', 'vgc', 'gcboehm']
	assert g.gc_kind() == .boehm
	g.compile_defines = ['prealloc', 'gcboehm']
	assert g.gc_kind() == .boehm
}
