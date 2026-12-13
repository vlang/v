import os
import v.tempname

fn test_heap_map_nested_struct_assignment_in_mut_receiver() {
	root := os.join_path(os.vtmp_dir(), 'heap_map_nested_assignment_${os.getpid()}')
	os.mkdir_all(root)!
	previous_cache := os.getenv_opt('V3CACHE')
	defer {
		if previous := previous_cache {
			os.setenv('V3CACHE', previous, true)
		} else {
			os.unsetenv('V3CACHE')
		}
		os.rmdir_all(root) or {}
	}
	os.setenv('V3CACHE', os.join_path(root, 'cache'), true)
	source := os.join_path(root, 'main.v')
	os.write_file(source, "struct Task {
	id string
}

@[heap]
struct Item {
mut:
	task Task
}

@[heap]
struct Box {
mut:
	items []Item
}

fn (mut m map[string]Box) keep_tasks(key string, old []Item) {
	for i, it in old {
		m[key].items[i].task = it.task
	}
}

fn main() {
	mut m := map[string]Box{}
	m['a'] = Box{
		items: [Item{}]
	}
	m.keep_tasks('a', [Item{
		task: Task{'t1'}
	}])
	println(m['a'].items[0].task.id)
}
")!
	for mode in ['', '-nocache', '-no-parallel'] {
		output := os.join_path(root, 'app')
		mut args := [@VEXE, '-o', output]
		if mode != '' {
			args << mode
		}
		args << source
		result := os.exec(args)
		assert result.exit_code == 0, result.output
		run := os.exec([output])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 't1', run.output
	}
}

fn test_pointer_map_index_is_preserved_in_multi_return_lvalue() {
	root := os.join_path(os.vtmp_dir(), 'v3_pointer_map_lvalue_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'v3_pointer_map_lvalue.v')
	bin := os.join_path(root, 'v3_pointer_map_lvalue_program')

	os.write_file(src, "fn pair() ([]int, int) {
	return [7], 9
}

struct Inner {
mut:
	values []int
}

struct Item {
	Inner
}

struct NestedItem {
mut:
	inner Inner
}

struct MapState {
mut:
	values map[string]int
}

struct MapOwner {
mut:
	state MapState
}

fn (mut owner MapOwner) current_state() &MapState {
	return &owner.state
}

struct Link {
	value int
}

struct Holder {
	link &Link
}

fn (link &Link) read() int {
	return link.value
}

fn (holder &Holder) read_link() int {
	return holder.link.read()
}

fn update(m_ref &map[string][]int, ch chan []int) int {
	mut x := 0
	unsafe {
		m_ref['key'], x = pair()
		select {
			m_ref['key'] = <-ch {}
		}
		m_ref['key'] << 11
	}
	return x
}

fn main() {
	mut values := {
		'key': [1]
	}
	ch := chan []int{cap: 1}
	ch <- [13]
	x := update(&values, ch)
	mut items := map[string]Item{}
	items['key'].values << 17
	assert items['key'].values == [17]
	mut nested := map[string]NestedItem{}
	nested['key'].inner.values << 23
	assert nested['key'].inner.values == [23]
	mut owner := MapOwner{}
	for i in 0 .. 100 {
		owner.current_state().values[i.str()] = i
	}
	assert owner.state.values.len == 100
	assert owner.state.values['99'] == 99
	link := &Link{
		value: 7
	}
	holder := Holder{
		link: link
	}
	assert holder.read_link() == 7
	println('\${values['key'][0] + values['key'][1]}:\${x}')
}
") or {
		panic(err)
	}
	compile := os.exec([@VEXE, '-nocache', '-no-parallel', '-keepc', '-b', 'c', src, '-o', bin])
	assert compile.exit_code == 0, compile.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '24:9', run.output

	generated := os.read_file(bin + '.c') or { panic(err) }
	compact := generated.replace('\t', '').replace(' ', '').replace('\n', '')
	assert compact.contains('map__get_or_set(m_ref,'), generated
	assert compact.contains('.Inner.values'), generated
	assert compact.contains('map__get_or_set(&nested,'), generated
	assert !compact.contains('(m_ref)[_str_'), generated
}

const fallback_reason = 'external C inputs cannot be assigned to cache units'
const marker_reason = 'native C inputs that an earlier build with these arguments found after parsing'

fn build_native_input_fixture(name string, source string, expected string, flags []string) (string, string) {
	root := os.join_path(os.vtmp_dir(), 'native_input_marker_${name}_${os.getpid()}')
	scratch := os.join_path(root, 'vtmp')
	os.mkdir_all(scratch) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	main := os.join_path(root, 'main.v')
	output := os.join_path(root, 'program')
	os.write_file(main, source) or { panic(err) }
	args := ['env', 'VTMP=${scratch}', 'V3CACHE=${os.join_path(root, 'cache')}',
		'VMODULES=${os.join_path(root, 'modules')}', 'VFLAGS=', 'VOSARGS=',
		'V3_DISABLE_UNCHANGED_BUILD_CACHE=1', 'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE=1',
		'V3_CACHE_TRACE=1', @VEXE, '-cc', 'tcc', ...flags, '-o', output, main]
	mut traces := []string{cap: 2}
	for _ in 0 .. 2 {
		build := os.exec(args)
		assert build.exit_code == 0, build.output
		run := os.exec([output])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == expected, run.output
		traces << build.output
	}
	return traces[0], traces[1]
}

fn test_a_shipped_native_input_restarts_only_the_first_build() {
	$if macos || linux {
		// This header is shipped with V and has no module-cache ownership contract.
		first, second := build_native_input_fixture('fallback', '#include "@VEXEROOT/vlib/v/compiler_tests/testdata/vexeroot_insert.h"
fn C.v3_vexeroot_insert_value() int
fn main() { println(C.v3_vexeroot_insert_value()) }
', '37', [])
		assert first.contains(fallback_reason), first
		assert first.contains('vexeroot_insert.h'), first
		assert !first.contains(marker_reason), first
		assert second.contains(marker_reason), second
		assert !second.contains(fallback_reason), second
	}
}

fn test_cmdexec_native_interface_reuses_the_module_cache() {
	$if macos || linux {
		first, second := build_native_input_fixture('cmdexec', "import v.cmdexec
fn main() { println(cmdexec.run('true', []string{}).exit_code) }
", '0', ['-show-timings'])
		for trace in [first, second] {
			assert !trace.contains(fallback_reason), trace
			assert !trace.contains(marker_reason), trace
		}
		assert second.split_into_lines().any(it.trim_space().starts_with('.vh files: ')
			&& it.contains('/cmdexec_')), second
	}
}

fn test_incremental_cache_synthesizes_recursive_struct_equality() {
	$if !macos {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'incremental_recursive_struct_equality_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	source := 'module main
struct Node {
 name string
 children []Node
}
fn equal(left Node, right Node) bool {
 _ = left
 _ = right
 return false
}
fn main() {
 left := Node{name: "root", children: [Node{name: ["le", "af"].join("")}]}
 right := Node{name: "root", children: [Node{name: ["l", "eaf"].join("")}]}
 println(equal(left, right))
}
'
	os.write_file(path, source)!
	cache := os.join_path(root, 'cache')
	for phase in ['cold', 'warm'] {
		output := os.join_path(root, phase)
		// Explicit -b c disables module caching; the implicit C backend with an
		// explicit C compiler exercises the incremental cache instead.
		build := os.exec(['env', '-u', 'VEXE', '-u', 'VFLAGS', 'V3CACHE=${cache}', @VEXE, '-cc',
			'clang', '-show-timings', '-o', output, path])
		assert build.exit_code == 0, '${phase}: ${build.output}'
		run := os.exec([output])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'false', run.output
	}
	os.write_file(path, source.replace(' _ = left\n _ = right\n return false',
		' return left == right'))!
	for phase in ['incremental', 'warm_equality'] {
		output := os.join_path(root, phase)
		build := os.exec(['env', '-u', 'VEXE', '-u', 'VFLAGS', 'V3CACHE=${cache}', @VEXE, '-cc',
			'clang', '-show-timings', '-o', output, path])
		assert build.exit_code == 0, '${phase}: ${build.output}'
		if phase == 'incremental' {
			assert build.output.contains('transform (incremental)'), build.output
			assert build.output.contains('cgen (incremental)'), build.output
		}
		run := os.exec([output])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true', run.output
	}
}
