module fastc

import os
import v.cmdexec
import v.pref

// `for k, mut v in m` binds `v` to the map's own value slot. FastC iterated a
// copy from `map.values()`, so assigning to `v` was lost; the compiler's map
// clone helpers re-own their values that way, and a FastC-built compiler then
// read names from a released arena.
fn test_fastc_mutable_map_values_write_to_the_map() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_map_mut_value_iteration_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main
struct Point {
mut:
	x int
}
fn bump_all(mut values map[int]int) {
	for key, mut value in values {
		if key == 2 {
			continue
		}
		value += key
	}
}
fn main() {
	mut names := map[string]string{}
	names["a"] = "x"
	names["b"] = "y"
	for _, mut value in names {
		value = value + "!"
	}
	assert names["a"] == "x!" && names["b"] == "y!"
	mut ids := map[int]int{}
	ids[1] = 10
	ids[2] = 20
	ids[3] = 30
	bump_all(mut ids)
	assert ids[1] == 11 && ids[2] == 20 && ids[3] == 33
	mut points := map[string]Point{}
	points["p"] = Point{ x: 1 }
	for _, mut point in points {
		point.x = 7
	}
	assert points["p"].x == 7
	mut total := 0
	for key, value in ids {
		total += key + value
	}
	assert total == 70
	// Like cgen, a deleted entry is still visited, through its snapshot value.
	mut pending := map[int]int{}
	pending[1] = 1
	pending[2] = 2
	pending[3] = 3
	mut visited := 0
	for key, mut value in pending {
		if key == 1 {
			pending.delete(2)
		}
		visited++
		value *= 10
	}
	assert visited == 3 && pending.len == 2 && 2 !in pending
	assert pending[1] == 10 && pending[3] == 30
}
') or { panic(err) }
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	prefs.building_v = true
	prefs.enable_globals = true
	prefs.backend = 'fastc'
	prefs.ccompiler = 'clang'
	prefs.user_defines = ['gc_none', 'no_backtrace', 'v3_backend']
	c_source := generate_files([root], prefs) or { panic(err) }
	c_path := os.join_path(root, 'main.c')
	program := os.join_path(root, 'program')
	os.write_file(c_path, c_source) or { panic(err) }
	build := cmdexec.run('cc', ['-std=gnu11', '-pthread', '-Werror=incompatible-pointer-types',
		'-O2', '-o', program, c_path])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
}
