module c

import os
import v.markused
import v.parser
import v.pref
import v.transform
import v.types

fn generate_cinit_global_source(name string, source string) string {
	source_path := os.join_path(os.vtmp_dir(), 'v3_cinit_global_${name}_${os.getpid()}.v')
	os.write_file(source_path, source) or { panic(err) }
	defer {
		os.rm(source_path) or {}
	}
	mut prefs := pref.new_preferences()
	prefs.enable_globals = true
	mut p := parser.Parser.new(prefs)
	mut a := p.parse_file(source_path)
	mut tc := types.TypeChecker.new(a)
	tc.enable_globals = true
	tc.collect(a)
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	transform.transform(mut a, &tc)
	tc.annotate_types()
	used_fns := markused.mark_used(a, tc)
	mut g := FlatGen.new()
	return g.gen_with_used_options(a, used_fns, &tc, true)
}

// The defaults of a fixed array of structs inside a `@[cinit]` global are part of the
// global's static initializer, itself a compound literal. GCC before 12 rejects compound
// literals nested in it as not constant (`initializer element is not constant`), which
// broke every `-gc vgc` program (`vgc_heap`) on Ubuntu 22.04.
fn test_cinit_global_fixed_array_struct_defaults_use_bare_braces() {
	code := generate_cinit_global_source('fixed_array_defaults', 'struct Slot {
mut:
	head voidptr = unsafe { nil }
	tail voidptr = unsafe { nil }
	inner Inner
}

struct Inner {
	ptr voidptr = unsafe { nil }
}

struct Heap {
mut:
	first voidptr = unsafe { nil }
	slots [3]Slot
}

@[cinit]
__global heap = Heap{}

fn main() {
	heap.slots[1].head = voidptr(&heap)
}
')
	lines := code.split_into_lines().filter(it.contains(' heap = '))
	assert lines.len == 1, code
	init := lines[0].all_after(' heap = ')
	assert init.contains('.slots = {{'), init
	// The direct initializer of the global is a plain brace list too.
	assert init.starts_with('{.first = '), init
	assert init.count('){') == 0, init
}
