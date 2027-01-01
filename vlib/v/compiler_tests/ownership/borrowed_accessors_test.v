module borrowed_accessors

import arrays.parallel
import os
import v.tempname

const borrowed_tests_dir = os.dir(@FILE)
const borrowed_v_dir = os.dir(os.dir(borrowed_tests_dir))
const borrowed_vlib_dir = os.dir(borrowed_v_dir)
const borrowed_v_src = os.join_path(borrowed_v_dir, 'v.v')
const borrowed_vexe = @VEXE
const borrowed_work_dir = os.join_path(os.temp_dir(),
	'v3_borrowed_accessors_test_${tempname.unique_token()}')
const borrowed_compiler = os.join_path(borrowed_work_dir, 'compiler') +
	$if windows { '.exe' } $else { '' }

fn testsuite_begin() {
	os.mkdir(borrowed_work_dir) or { panic(err) }
	build := os.exec([borrowed_vexe, '-gc', 'none', '-d', 'ownership', '-path', borrowed_vlib_dir,
		'-o', borrowed_compiler, borrowed_v_src])
	assert build.exit_code == 0, build.output
}

fn testsuite_end() {
	os.rmdir_all(borrowed_work_dir) or {}
}

// run_borrowed_accessor_program compiles `code` with -ownership -gc none and
// runs the result, so a double free aborts the process and fails the test.
fn run_borrowed_accessor_program(v_bin string, name string, code string) os.Result {
	tmp_dir := os.join_path(borrowed_work_dir, name)
	os.rmdir_all(tmp_dir) or {}
	os.mkdir_all(tmp_dir) or { panic(err) }
	src := os.join_path(tmp_dir, 'main.v')
	out := os.join_path(tmp_dir, 'out')
	os.write_file(src, code) or { panic(err) }
	build := os.exec([v_bin, '-ownership', '-gc', 'none', '-b', 'c', '-o', '${out}', '${src}'])
	if build.exit_code != 0 {
		return build
	}
	exe := out + $if windows { '.exe' } $else { '' }
	return os.exec([exe])
}

// Read accessors on generic containers return a shallow copy of a stored
// value while the container keeps its own copy. Under -ownership the
// returned copy must stay non-owning, or scope-exit cleanup frees the same
// allocation twice (#34605, #34616, #34624, #34629, #34630, #34631).
fn test_ownership_borrowed_accessors_do_not_double_free() {
	resource := r"struct Resource implements Drop {
	id  int
	ptr voidptr
}

fn (mut r Resource) drop() {
	println('drop ${r.id}')
	unsafe { free(r.ptr) }
}
"
	cases := {
		'user_slotmap_get':    resource + r"struct SlotMap {}

fn (m SlotMap) get() Resource {
	return Resource{id: 7, ptr: unsafe { malloc(64) }}
}

fn main() {
	{
		m := SlotMap{}
		got := m.get()
		println(got.id)
	}
	println('after')
}
"
		'slotmap_get':         r"import datatypes

" + resource + r"fn main() {
	{
		mut m := datatypes.new_slot_map[Resource]()
		key := m.insert(Resource{id: 7, ptr: unsafe { malloc(64) }})
		got := m.get(key) or { panic('missing') }
		println(got.id)
	}
	println('after')
}
"
		'ipq_priority':        r"import datatypes

" + resource + r"fn (a Resource) < (b Resource) bool {
	return a.id < b.id
}

fn main() {
	{
		mut q := datatypes.new_indexed_priority_queue[string, Resource]()
		q.push('a', Resource{id: 7, ptr: unsafe { malloc(64) }}) or { panic(err) }
		got := q.priority('a') or { panic('missing') }
		println(got.id)
	}
	println('after')
}
"
		'oncelock_get':        r"import sync

" + resource + r"fn main() {
	{
		mut cell := sync.new_once_lock[Resource]()
		_ := cell.set(Resource{id: 7, ptr: unsafe { malloc(64) }})
		a := cell.get() or { panic('unset') }
		b := cell.get() or { panic('unset') }
		println(a.id)
		println(b.id)
	}
	println('after')
}
"
		'lazylock_get':        r"import sync

" + resource + r"fn make_resource() Resource {
	return Resource{id: 7, ptr: unsafe { malloc(64) }}
}

fn main() {
	{
		mut l := sync.new_lazy_lock[Resource](make_resource)
		a := l.get()
		b := l.get()
		println(a.id)
		println(b.id)
	}
	println('after')
}
"
		'lru_get':             r"import cache

" + resource + r"fn main() {
	{
		mut c := cache.new_lru[string, Resource](2)
		c.put('a', Resource{id: 7, ptr: unsafe { malloc(64) }})
		got := c.get('a') or { panic('missing') }
		println(got.id)
	}
	println('after')
}
"
		'ttl_get':             r"import cache
import time

" + resource + r"fn main() {
	{
		mut c := cache.new_ttl[string, Resource](time.second)
		c.set('a', Resource{id: 7, ptr: unsafe { malloc(64) }})
		got := c.get('a') or { panic('missing') }
		println(got.id)
	}
	println('after')
}
"
		'sync_map_load':       r"import sync

" + resource + r"fn main() {
	{
		mut m := sync.new_map[string, Resource]()
		m.store('a', Resource{id: 7, ptr: unsafe { malloc(64) }})
		got, _ := m.load('a')
		println(got.id)
	}
	println('after')
}
"
		'concurrent_map_load': r"import sync

" + resource + r"fn main() {
	{
		mut m := sync.new_concurrent_map[string, Resource]()
		m.store('a', Resource{id: 7, ptr: unsafe { malloc(64) }})
		a := m.load('a') or { panic('missing') }
		b := m.load('a') or { panic('missing') }
		println(a.id)
		println(b.id)
	}
	println('after')
}
"
		'refcell_try_borrow':  r"import cell

" + resource + r"fn main() {
	{
		mut c := cell.new_ref_cell(Resource{id: 7, ptr: unsafe { malloc(64) }})
		a := c.try_borrow() or { panic('borrowed') }
		b := c.try_borrow() or { panic('borrowed') }
		println(a.id)
		println(b.id)
	}
	println('after')
}
"
		'defaultmap_get':      r"import maps

" + resource + r"fn make_resource() Resource {
	return Resource{id: 7, ptr: unsafe { malloc(64) }}
}

fn main() {
	{
		mut m := maps.new_default_map[string, Resource](make_resource)
		got := m.get('a')
		println(got.id)
	}
	println('after')
}
"
		'defaultmap_get_opt':  r"import maps

" + resource + r"fn make_resource() Resource {
	return Resource{id: 0}
}

fn main() {
	{
		mut m := maps.new_default_map[string, Resource](make_resource)
		m.set('a', Resource{id: 7, ptr: unsafe { malloc(64) }})
		got := m.get_opt('a') or { panic('missing') }
		println(got.id)
	}
	println('after')
}
"
	}
	expected := {
		'user_slotmap_get':    '7\ndrop 7\nafter'
		'slotmap_get':         '7\ndrop 7\nafter'
		'ipq_priority':        '7\ndrop 7\nafter'
		'oncelock_get':        '7\n7\nafter'
		'lazylock_get':        '7\n7\nafter'
		'lru_get':             '7\ndrop 7\nafter'
		'ttl_get':             '7\ndrop 7\nafter'
		'sync_map_load':       '7\ndrop 7\nafter'
		'concurrent_map_load': '7\n7\nafter'
		'refcell_try_borrow':  '7\n7\nafter'
		'defaultmap_get':      '7\ndrop 7\nafter'
		'defaultmap_get_opt':  '7\ndrop 7\nafter'
	}
	names := cases.keys()
	results := parallel.amap(names, fn [cases] (name string) os.Result {
		return run_borrowed_accessor_program(borrowed_compiler, 'borrowed_accessor_${name}',
			cases[name])
	}, workers: 3)
	for i, result in results {
		assert result.exit_code == 0, '${names[i]}: ${result.output}'
		assert result.output.trim_space() == expected[names[i]], '${names[i]}: ${result.output}'
	}
}
