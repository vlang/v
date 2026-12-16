// vtest vflags: -d v3_no_parallel
module driver

import v.flat
import v.gen.c as cgen
import v.pref

// A `v3_no_parallel` build keeps transform, and the markused and transform
// preparation threads that read the checker beside the main thread, off.
fn test_no_parallel_build_disallows_parallel_transform() {
	assert !v3_parallel_transform_allowed(true, false)
	assert !v3_parallel_transform_allowed(true, true)
}

fn test_serial_build_bypasses_native_header_cache() {
	mut a := flat.FlatAst.new()
	a.add_val(.file, '/project/main.v')
	a.add_node(flat.Node{ kind: .directive, value: 'insert', typ: flat.source_type_id('"native.h"') })
	inputs := cgen.cache_native_inputs(&a, @VEXEROOT, pref.host_target(), []string{}, map[string]string{},
		map[string]bool{})
	assert inputs.user_supplied != ''
}
