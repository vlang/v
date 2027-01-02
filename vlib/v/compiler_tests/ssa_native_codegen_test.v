import os
import v.cmdexec

const ssa_production_vlib_dir = os.dir(os.dir(os.dir(@FILE)))
const ssa_production_v_dir = os.dir(os.dir(@FILE))
const ssa_production_v_src = os.join_path(ssa_production_v_dir, 'v.v')

fn compile_ssa_production_fixture(root string, args []string) os.Result {
	if os.getenv('VFLAGS') == ''
		&& os.getenv('VTOOLS_NO_CACHE').trim_space().to_lower() !in ['1', 'true', 'yes', 'on'] {
		compile := cmdexec.run(@VEXE, args)
		if compile.exit_code == 0
			|| !compile.output.contains('ARM64 support is not compiled into this executable') {
			return compile
		}
	}
	// Standalone runs can build just the ARM64 backend for this fixture.
	v_bin := os.join_path(root, 'v3')
	build := cmdexec.run(@VEXE, ['-gc', 'none', '-compile-backend', 'arm64', '-path',
		'${ssa_production_vlib_dir}|@vlib|@vmodules', '-o', v_bin, ssa_production_v_src])
	assert build.exit_code == 0, build.output
	return cmdexec.run(v_bin, args)
}

fn test_production_native_pipeline_promotes_branch_and_loop_locals() {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'v_ssa_production_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root) or { panic(err) }
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path(root, 'main.v')
		os.write_file(source, 'fn choose(ok bool) int {
	mut value := 0
	if ok { value = 10 } else { value = 20 }
	return value
}

fn loop_sum(n int) int {
	mut total := 0
	mut i := 0
	for i < n {
		if i % 2 == 0 { total += i } else { total -= i }
		i++
	}
	return total
}

struct Index {
mut:
	files map[string]int
}

struct State {
mut:
	index Index
}

fn add_file(mut index Index) {
	index.files["main.v"] = 7
}

fn main() {
	println(int_str(choose(true)))
	println(int_str(choose(false)))
	println(int_str(loop_sum(10)))
	mut state := State{}
	add_file(mut state.index)
	println(int_str(state.index.files["main.v"]))
}
') or {
			panic(err)
		}
		output := os.join_path(root, 'program')
		// No `-gc none`: the ARM64 backend links no collector, so it must not use one.
		compile := compile_ssa_production_fixture(root, ['-prod', '-b', 'arm64', '-o', output,
			source])
		assert compile.exit_code == 0, compile.output
		run := cmdexec.run(output, [])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '10\n20\n-5\n7'
	} $else {
		assert true
	}
}

// Building function bodies in parallel must not change the program: the arm64
// output has to be the same for any thread count and any function order.
const program = "
interface Speaker {
	speak() int
}

struct Dog {
	age int
}

fn (d Dog) speak() int {
	return d.age + 1
}

struct Cat {
	lives int
}

fn (c Cat) speak() int {
	return c.lives * 2
}

struct Empty {}

const empty_value = Empty{}

struct Box[T] {
	item T
}

fn (b Box[T]) get() T {
	return b.item
}

fn maybe(n int) ?int {
	if n > 0 {
		return n
	}
	return none
}

fn pair(n int) (int, string) {
	return n * 2, n.str()
}

fn wide(a u64) u64 {
	x := u128(a) * u128(a)
	return u64(x >> 32)
}

fn sum(speakers []Speaker) int {
	mut total := 0
	for s in speakers {
		total += s.speak()
	}
	return total
}

fn main() {
	println(sum([Speaker(Dog{age: 2}), Cat{lives: 3}]))
	worker := spawn fn () int {
		return 5
	}()
	println(worker.wait())
	println(maybe(3) or { 0 })
	a, b := pair(4)
	println('\${a} \${b}')
	println(Box[string]{item: 'boxed'}.get())
	println(Box[int]{item: 9}.get())
	println(wide(0x1_0000_0001))
	_ := empty_value
	mut m := map[string]int{}
	m['k'] = 1
	println(m)
}
"

fn test_arm64_output_does_not_depend_on_parallel_schedule() {
	$if !macos || !arm64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'ssa_parallel_determinism_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'prog.v')
	os.write_file(source, program)!
	mut outputs := [][]u8{}
	for i, setting in ['V3_SSA_JOBS=1', 'V3_SSA_JOBS=2', 'V3_SSA_JOBS=64', 'V3_SSA_SHUFFLE=7',
		'V3_SSA_SHUFFLE=9001'] {
		dir := os.join_path(root, 'r${i}')
		os.mkdir_all(dir)!
		exe := os.join_path(dir, 'prog')
		name, value := setting.split_once('=') or { panic(setting) }
		os.setenv(name, value, true)
		compile := cmdexec.run(@VEXE, ['-b', 'arm64', '-o', exe, source])
		os.unsetenv(name)
		assert compile.exit_code == 0, compile.output
		run := cmdexec.run(exe, []string{})
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines() == ['9', '5', '3', '8 4', 'boxed', '9',
			'4294967298', "{'k': 1}"]
		outputs << os.read_bytes(exe)!
	}
	for i in 1 .. outputs.len {
		assert outputs[i] == outputs[0], 'schedule ${i} changed the binary'
	}
}

// A module that imports something under its own name keeps its full path, and so do the other
// modules with that last name.
fn test_native_constants_of_modules_with_one_last_name() {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'v_native_same_named_consts_${os.getpid()}')
		os.rmdir_all(root) or {}
		defer {
			os.rmdir_all(root) or {}
		}
		for path, source in {
			'v.mod':             "Module { name: 'same_named_consts' }\n"
			'other/zone/zone.v': 'module zone\n\npub const limit = 7\n'
			'lib/zone/zone.v':   'module zone\n\nimport other.zone\n\npub const limit = zone.limit + 30\n'
			'plain/area/area.v': 'module area\n\npub const limit = 5\n'
			'main.v':            'module main\n\nimport lib.zone\nimport other.zone as inner\nimport plain.area\n\nconst twice = zone.limit * 2\n\nfn main() {\n\tprintln(zone.limit)\n\tprintln(inner.limit)\n\tprintln(area.limit)\n\tprintln(twice)\n\tprintln([]u8{len: inner.limit}.len)\n}\n'
		} {
			file := os.join_path(root, path)
			os.mkdir_all(os.dir(file)) or { panic(err) }
			os.write_file(file, source) or { panic(err) }
		}
		output := os.join_path(root, 'out')
		build := compile_ssa_production_fixture(root, ['-gc', 'none', '-nocache', '-b', 'arm64',
			'-o', output, root])
		assert build.exit_code == 0, build.output
		run := cmdexec.run(output, [])
		assert run.exit_code == 0, run.output
		assert run.output.split_into_lines() == ['37', '7', '5', '74', '7'], run.output
	}
}
