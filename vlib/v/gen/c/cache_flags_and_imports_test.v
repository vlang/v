module c

import os
import v.flat
import v.markused
import v.parser
import v.pref
import v.transform
import v.types
import v.util.cache_refresh

fn test_refresh_keeps_updated_module_flags_and_project_group_order() {
	mut a := flat.FlatAst.new()
	a.add_node(flat.Node{ kind: .file, value: os.join_path(@VEXEROOT, 'vlib', 'sample', 'sample.v') })
	a.add_node(flat.Node{ kind: .module_decl, value: 'sample' })
	a.add_node(flat.Node{ kind: .directive, value: 'flag', typ: flat.source_type_id('-DMODULE=new') })
	a.add_node(flat.Node{ kind: .directive, value: 'flag', typ: flat.source_type_id('-DADDED') })
	project := [
		cache_refresh.FlagGroup{ flags: ['-DSTART'], at_start: true, in_main: true },
		cache_refresh.FlagGroup{ flags: ['-DPROJECT', '-include', 'config.h'], in_main: true },
	]
	flags := cache_directive_flags_with_project(&a, @VEXEROOT, pref.target_from('linux', 'amd64') or { panic(err) }, map[string]string{}, project)
	assert flags == ['-DSTART', '-DMODULE=new', '-DADDED', '-DPROJECT', '-include', 'config.h']
}

fn test_refresh_deduplicates_project_groups_before_linker_filtering() {
	fresh := CFlagDirectiveGroup{ flags: ['-DDUP', '-L', 'library'], in_main: false }
	recorded := CFlagDirectiveGroup{ flags: ['-DDUP'], in_main: true, identity: fresh.flags.join('\x00') }
	assert ordered_c_flag_directive_groups([fresh, recorded]) == fresh.flags
}

fn test_project_flag_inventory_excludes_vlib_and_keeps_vlib_entry_files() {
	mut a := flat.FlatAst.new()
	module_file := os.join_path(@VEXEROOT, 'vlib', 'sample', 'sample.v')
	entry_file := os.join_path(@VEXEROOT, 'vlib', 'sample', 'sample_test.v')
	project_file := os.join_path(os.vtmp_dir(), 'project', 'main.v')
	for file in [module_file, entry_file, project_file] {
		a.add_node(flat.Node{ kind: .file, value: file })
		a.add_node(flat.Node{
			kind:  .module_decl
			value: if file == module_file {
				'sample'
			} else {
				'main'
			}
		})
		a.add_node(flat.Node{
			kind:  .directive
			value: 'flag'
			typ:   flat.source_type_id(if file == module_file {
				'-DMODULE'
			} else {
				'-DPROJECT'
			})
		})
	}
	groups := cache_project_flag_groups(&a, @VEXEROOT, pref.target_from('linux', 'amd64') or { panic(err) }, map[string]string{}, {
		entry_file: true
	})
	assert groups.len == 2
	assert groups.all(it.flags == ['-DPROJECT'] && it.in_main)
}

fn generate_import_cache_reuse_source(mut g FlatGen) string {
	source_path := os.join_path(os.temp_dir(), 'v3_import_cache_reuse_${os.getpid()}.v')
	os.write_file(source_path, 'fn main() {
	println(1)
}
') or {
		panic(err)
	}
	defer {
		os.rm(source_path) or {}
	}
	prefs := pref.new_preferences()
	mut p := parser.Parser.new(prefs)
	mut a := p.parse_file(source_path)
	defer { a.free_parents() }
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	transform.transform(mut a, &tc)
	tc.annotate_types()
	used_fns := markused.mark_used(a, tc)
	// Serial generation: it has no function dispatch that resets lookup caches.
	return g.gen_with_used_options(a, used_fns, &tc, true)
}

// One FlatGen may generate more than one program. The import front caches keep
// answers, including misses, from the previous program's checker; a new
// generation must not resolve imports through them.
fn test_import_caches_do_not_survive_into_the_next_generation() {
	mut first_a := flat.FlatAst.new()
	mut first_tc := types.TypeChecker.new(&first_a)
	first_tc.file_imports['shared.v\nmodel'] = 'first.model'
	mut g := FlatGen.new()
	g.a = &first_a
	g.tc = &first_tc
	assert g.cached_file_import('shared.v', 'model')? == 'first.model'
	assert g.tc.file_selective_import_ids_by_name('shared.v', 'Item') == none

	c_source := generate_import_cache_reuse_source(mut g)
	// A Windows target has a wide entry point, see windows_entry_point_test.v.
	entry_point := if g.target.os == 'windows' { 'int wmain(' } else { 'int main(' }
	assert c_source.contains(entry_point), c_source
	// The same file/alias keys now resolve through the new program's checker.
	g.tc.file_imports['shared.v\nmodel'] = 'second.model'
	item_id := flat.source_type_id('second.Item')
	g.tc.selective_import_files['shared.v'] = &types.FileImportInfo{
		selective_imports: {
			flat.source_type_id('Item'): [item_id]
		}
	}
	assert g.cached_file_import('shared.v', 'model')? == 'second.model'
	assert g.tc.file_selective_import_ids_by_name('shared.v', 'Item')? == [item_id]
}
