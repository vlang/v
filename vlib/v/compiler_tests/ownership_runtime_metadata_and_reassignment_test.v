import os
import v.cmdexec
import v.tempname

const ownership_runtime_tests_dir = os.dir(@FILE)
const ownership_runtime_compiler_dir = os.dir(ownership_runtime_tests_dir)
const ownership_runtime_vlib_dir = os.dir(ownership_runtime_compiler_dir)

fn ownership_runtime_bootstrap(root string, suffix string) string {
	source := os.join_path(ownership_runtime_compiler_dir, 'v.v')
	// The runner's standalone driver can build the ownership-enabled overlay.
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3')
	if os.getenv('VFLAGS') == '' && os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(source) {
		return os.real_path(shared)
	}
	// Compile the optional ownership helpers with normal value semantics. The
	// bare frontend permits this bootstrap for either compiler entry point.
	bootstrap := os.join_path(root, 'bootstrap${suffix}')
	build := os.exec([@VEXE, '-no-retry-compilation', '-cc', 'clang', '-gc', 'none', '-path',
		'${ownership_runtime_vlib_dir}|@vlib|@vmodules', '-o', bootstrap, source])
	assert build.exit_code == 0, build.output
	return bootstrap
}

fn test_ownership_checker_runtime_metadata_survives_arena_release() {
	root := os.join_path(os.vtmp_dir(), 'ownership_runtime_metadata_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	suffix := $if windows { '.exe' } $else { '' }
	bootstrap := ownership_runtime_bootstrap(root, suffix)

	overlay_vlib := os.join_path(root, 'vlib')
	overlay_types := os.join_path(overlay_vlib, 'v', 'types')
	os.mkdir_all(overlay_types)!
	os.cp_all(os.join_path(ownership_runtime_compiler_dir, 'types'), overlay_types, false)!
	fixtures := os.join_path(ownership_runtime_tests_dir, 'testdata', 'ownership_runtime_metadata')
	for name in ['drop_queries', 'scoped_metadata', 'storage_queries'] {
		os.write_file(os.join_path(overlay_types, '${name}_runtime.v'), os.read_file(os.join_path(fixtures, '${name}.vv'))!)!
	}
	os.write_file(os.join_path(overlay_types, 'ownership_runtime_runner.v'), 'module types

pub fn run_runtime_tests() {
	test_ownership_drop_queries_do_not_cache_cycle_truncated_children()
	test_ownership_drop_queries_distinguish_type_variants_and_generic_contexts()
	test_ownership_drop_queries_are_invalidated_after_collection()
	test_ownership_drop_queries_are_private_to_the_function_and_worker()
	test_ownership_drop_name_collection_keeps_all_destructors()
	test_ownership_observation_views_keep_parent_state_private()
	test_ownership_results_survive_batch_arena_release()
	test_storage_query_results_survive_nested_arena_release()
	test_storage_query_views_isolate_types_and_share_symbols()
	test_storage_query_views_preserve_cold_declaration_lookups()
	test_complete_empty_summaries_remove_only_their_own_guard()
	println("runtime metadata assertions passed")
}
')!
	entry := os.join_path(root, 'cmd', 'v', 'v.v')
	os.mkdir_all(os.dir(entry))!
	os.write_file(entry, 'module main

import v.types

fn main() { types.run_runtime_tests() }
')!
	executable := os.join_path(root, 'runtime_metadata${suffix}')
	compiled := os.exec([bootstrap, '-no-retry-compilation', '-cc', 'clang', '-d', 'ownership',
		'-prealloc', '-path', '${overlay_vlib}|${ownership_runtime_vlib_dir}|@vlib|@vmodules',
		'-o', executable, entry])
	assert compiled.exit_code == 0, compiled.output
	result := os.exec([executable])
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == 'runtime metadata assertions passed', result.output
}

// Regression test for the `x = f(mut x)` use-after-free.
//
// When a call takes `x` by mutable reference, mutates its owned (heap) storage
// in place, and returns (a copy of) `x`, the assignment `x = f(mut x)` must NOT
// drop `x` before the assignment: the returned value aliases `x`'s heap buffer,
// so dropping first frees storage the result still points at. This reproduced as
// corrupted array contents (e.g. `2043 0 3 4` instead of `1 2 3 4`) and, in the
// ripgrep port's literal extractor (`seq = ex.cross(seq, ...)`), as a crash.

fn test_self_reassign_preserves_owned_storage() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v3_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v3_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v3_self_reassign_${tempname.unique_token()}')
	os.mkdir(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'v3_self_reassign.v')
	os.write_file(src, 'struct Bag implements IClone {
mut:
	items []int
}

fn (b &Bag) clone() Bag {
	return Bag{ items: b.items.clone() }
}

fn combine(mut a Bag, mut b Bag) Bag {
	for x in b.items {
		a.items << x
	}
	return a
}

fn check_bag() {
	mut acc := Bag{ items: [1, 2] }
	mut other := Bag{ items: [3, 4] }
	acc = combine(mut acc, mut other)
	assert acc.items.len == 4
	assert acc.items[0] == 1
	assert acc.items[1] == 2
	assert acc.items[2] == 3
	assert acc.items[3] == 4
	println("bag")
}

struct Lit implements IClone {
mut:
	bytes []u8
}

fn (l &Lit) clone() Lit {
	return Lit{ bytes: l.bytes.clone() }
}

struct Seq implements IClone {
mut:
	lits []Lit
}

fn (s &Seq) clone() Seq {
	mut out := []Lit{cap: s.lits.len}
	for l in s.lits {
		out << l.clone()
	}
	return Seq{ lits: out }
}

fn grow(mut s Seq, b u8) Seq {
	mut fresh := []u8{}
	fresh << b
	s.lits << Lit{ bytes: fresh }
	return s
}

fn check_nested() {
	mut seq := Seq{ lits: [] }
	seq = grow(mut seq, `a`)
	seq = grow(mut seq, `b`)
	seq = grow(mut seq, `c`)
	assert seq.lits.len == 3
	assert seq.lits[0].bytes[0] == `a`
	assert seq.lits[1].bytes[0] == `b`
	assert seq.lits[2].bytes[0] == `c`
	println("nested")
}

fn main() {
	check_bag()
	check_nested()
}
') or { panic(err) }
	bin := os.join_path(root, 'v3_self_reassign')
	compile := cmdexec.run_in_merged_with_env(compiler, ['-ownership', '-d', 'ownership', '-b',
		'c', '-o', bin, src], '', {
		'VFLAGS':               ''
		'VTOOLS_CACHE_VERBOSE': ''
	})
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == ['bag', 'nested'], run.output
}

fn test_copyable_optional_can_be_read_and_assigned_repeatedly() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v3_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v3_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v3_ownership_optional_copy_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'v3_ownership_optional_copy_input.v')
	os.write_file(source,
		"struct Cursor {\nmut:\n\tprevious ?rune\n}\n\nfn (mut cursor Cursor) replace(value ?rune) ?rune {\n\told := cursor.previous\n\tcursor.previous = value\n\treturn old\n}\n\nfn main() {\n\tmut cursor := Cursor{previous: rune(`a`)}\n\tfirst := cursor.previous\n\tassert first? == `a`\n\tassert cursor.previous? == `a`\n\tassert cursor.replace(rune(`b`))? == `a`\n\tassert cursor.previous? == `b`\n\tprintln('ok')\n}\n") or {
		panic(err)
	}
	out := cmdexec.run_in_merged_with_env(compiler, ['-ownership', '-d', 'ownership', '-no-parallel',
		'run', source], '', {
		'VFLAGS':               ''
		'VTOOLS_CACHE_VERBOSE': ''
	})
	assert out.exit_code == 0, out.output
	assert out.output.trim_space() == 'ok', out.output
}

fn test_owned_optional_array_overwrite_wraps_cloned_payload() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v3_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v3_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v3_optional_array_overwrite_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'v3_optional_array_overwrite_input.v')
	os.write_file(source,
		"struct Holder {\nmut:\n\tvalue ?[]u8\n\tseparator_value ?[]u8\n}\n\nfn (mut holder Holder) set(value ?[]u8) {\n\tif bytes := value {\n\t\tholder.value = bytes.clone()\n\t} else {\n\t\tholder.value = none\n\t}\n}\n\nfn (mut holder Holder) separator(separator ?[]u8) {\n\tif sep := separator {\n\t\tholder.separator_value = sep.clone()\n\t} else {\n\t\tholder.separator_value = none\n\t}\n}\n\nfn main() {\n\tmut holder := Holder{}\n\tholder.set([u8(4), 2])\n\tassert holder.value? == [u8(4), 2]\n\tholder.separator([u8(5), 3])\n\tassert holder.separator_value? == [u8(5), 3]\n\tprintln('ok')\n}\n")!
	out := cmdexec.run_in_merged_with_env(compiler, ['-ownership', '-d', 'ownership', '-no-parallel',
		'run', source], '', {
		'VFLAGS':               ''
		'VTOOLS_CACHE_VERBOSE': ''
	})
	assert out.exit_code == 0, out.output
	assert out.output.trim_space() == 'ok', out.output
}
