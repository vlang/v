// vtest batch: allowed
module c

fn test_gc_kind_reads_compile_defines() {
	mut g := FlatGen.new()
	assert !g.needs_gc_runtime_init()
	g.compile_defines = ['gcboehm']
	assert g.ownership_free_call('p') == 'v_gc_free(p);'
	g.compile_defines = ['prealloc']
	assert !g.needs_gc_runtime_init()
	g.compile_defines = ['prealloc', 'gcboehm', 'is_coroutine']
	assert g.needs_gc_runtime_init()
	assert !g.allows_coroutine_spawns()
	assert g.ownership_free_call('p') == 'v_free(p);'
	g.compile_defines = ['vgc', 'gcboehm']
	assert g.uses_gc(.vgc) && g.uses_gc(.boehm)
	assert g.ownership_free_call('p') == 'v_free(p);'
	g.compile_defines = ['prealloc', 'vgc']
	assert g.needs_gc_runtime_init()
	assert g.ownership_free_call('p') == 'v_free(p);'
	g.compile_defines = []
	assert !g.needs_gc_runtime_init()
}
