module c

import v.flat
import v.types

fn test_const_array_pruning_keeps_references_and_transitive_dependencies() {
	used := {
		'main': true
	}
	mut g := FlatGen.new()
	g.used_fns = &used
	g.sb.write_string('typedef int element;\n')
	start := g.sb.len
	g.sb.write_string('const int leaf[1] = {7};
const int called[1] = {sizeof(leaf)};
const int global_default[1] = {11};
const int runtime_const[1] = {13};
const int segmented[1] = {17};
const int unused_leaf[1] = {19};
const int unused_parent[1] = {sizeof(unused_leaf)};
int runtime_initialized[1];
const element alias_table[1] = {23};
')
	end := g.sb.len
	g.sb.write_string('int value = sizeof(global_default);
void _vinit(void) { runtime_initialized[0] = runtime_const[0]; side_effect(); }
')
	g.fn_segs = ['int segment(void) { return segmented[0]; }']
	g.prune_unused_const_arrays(start, end, 'int main(void) { return called[0]; }')
	output := g.sb.str()
	for name in ['leaf', 'called', 'global_default', 'runtime_const', 'segmented'] {
		assert output.contains('const int ${name}[1]'), output
	}
	assert !output.contains('unused_leaf'), output
	assert !output.contains('unused_parent'), output
	assert output.contains('const element alias_table[1] = {23};'), output
	assert output.contains('int runtime_initialized[1];'), output
	assert output.contains('side_effect();'), output
}

fn test_const_array_pruning_keeps_assembly_references_and_attributed_storage() {
	mut a := flat.FlatAst.new()
	value := a.add_node(flat.Node{ kind: .array_literal })
	a.children << value
	field := a.add_node(flat.Node{
		kind:           .const_field
		value:          'retained'
		children_start: 0
		children_count: 1
	})
	a.children << field
	decl := a.add_node(flat.Node{
		kind:           .const_decl
		children_start: 1
		children_count: 1
	})
	mut tc := types.TypeChecker.new(&a)
	used := {
		'main': true
	}
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	g.used_fns = &used
	g.decl_attrs[int(decl)] = ['markused']
	g.const_vals['retained'] = value
	g.sb.write_string('const u8 retained[1] = {7};
const u8 asm_storage[1] = {11};
const u8 unused[1] = {13};
')
	end := g.sb.len
	g.sb.write_string('__asm__("mov asm_storage, %rax");\n')
	g.prune_unused_const_arrays(0, end, '')
	output := g.sb.str()
	assert output.contains('const u8 retained[1]'), output
	assert output.contains('const u8 asm_storage[1]'), output
	assert !output.contains('const u8 unused[1]'), output
}

fn test_const_array_pruning_keeps_module_storage_and_unfiltered_output() {
	used := {
		'main': true
	}
	for mode in 0 .. 7 {
		mut g := FlatGen.new()
		if mode > 0 { g.used_fns = &used }
		g.cache_split = mode == 1
		g.object_file_mode = mode == 2
		g.is_shared = mode == 3
		if mode == 4 { g.postinclude_directives = ['external.h'] }
		g.set_keep_unused_constants(mode == 5)
		if mode == 6 { g.set_initial_c_flags(['-include', 'external.h']) }
		source := 'const int unused[2] = {3, 5};\n'
		g.sb.write_string(source)
		g.prune_unused_const_arrays(0, source.len, '')
		assert g.sb.str() == source
	}
}

fn test_const_array_pruning_treats_user_native_directives_as_opaque() {
	used := {
		'main': true
	}
	for directive in ['flag', 'pkgconfig', 'include', 'insert', 'define'] {
		mut a := flat.FlatAst.new()
		a.add_node(flat.Node{ kind: .file, value: '/project/native.c.v' })
		a.add_node(flat.Node{ kind: .directive, value: directive })
		mut g := FlatGen.new()
		g.a = &a
		g.used_fns = &used
		g.compiler_vroot = '/compiler'
		source := 'const int other_module__table[2] = {3, 5};\n'
		g.sb.write_string(source)
		g.prune_unused_const_arrays(0, source.len, '')
		assert g.sb.str() == source
	}
	for mode in ['shipped', 'metadata'] {
		mut a := flat.FlatAst.new()
		if mode == 'shipped' {
			a.add_node(flat.Node{ kind: .file, value: '/compiler/vlib/builtin/runtime.c.v' })
			a.add_node(flat.Node{ kind: .directive, value: 'include' })
		} else {
			a.add_node(flat.Node{ kind: .file, value: '/project/main.v' })
			a.add_node(flat.Node{ kind: .directive, value: '@attributes:0' })
			a.add_node(flat.Node{ kind: .directive, value: 'string_interp_format' })
		}
		mut g := FlatGen.new()
		g.a = &a
		g.used_fns = &used
		g.compiler_vroot = '/compiler'
		source := 'const int unused[2] = {3, 5};\n'
		g.sb.write_string(source)
		g.prune_unused_const_arrays(0, source.len, '')
		assert g.sb.len == 0
	}
}

fn test_const_array_pruning_checks_complete_names_at_every_alignment() {
	// The last pair of table0 and tablep collides in the search table.
	for names in [['table0', 'tablep', 'tableprefix', 'repeated_repeated'],
		['very_long_repeated_repeated_repeated_repeated'], ['x', 'xy'], ['xy']] {
		mut definitions := map[string][]int{}
		mut candidates := map[string]bool{}
		for i, name in names {
			definitions[name] = [i]
			candidates[name] = true
		}
		search := const_array_search(candidates)
		for pad in 0 .. 34 {
			for name in names {
				// Leading digits are skipped by the original identifier scan,
				// but digits inside a longer word must not split that word.
				source := 'left_' + ' '.repeat(pad) + 'x123${name};_${name};${name}_x;123${name}_right'
				mut refs := map[string]bool{}
				mut pending := []string{}
				const_array_collect_refs(source, 5, source.len, definitions, search, mut refs, mut pending)
				assert pending.len == 0, '${source} produced ${pending}'
				const_array_collect_refs(source, 5, source.len - 6, definitions, search, mut refs, mut pending)
				assert pending == [name], '${source} produced ${pending}'
			}
		}
	}
}
