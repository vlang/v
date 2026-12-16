import os
import v.tempname

fn numeric_array_literal_compact_c(c_code string) string {
	return c_code.replace(' ', '').replace('\t', '')
}

fn test_numeric_array_literals_keep_float_common_type() {
	root := os.join_path(os.vtmp_dir(), 'v3_numeric_array_literal_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'main.v')
	os.write_file(src, "
fn main() {
	xs := [-0.3, 0.0, 0.3, 0.6, 1.0, 1.5]
	mut sum := 0.0
	for x in xs {
		sum += x
	}
	assert sum > 3.09 && sum < 3.11

	ys := [1, 2, 3]
	mut isum := 0
	for y in ys {
		isum += y
	}
	assert isum == 6

	zs := [f32(1.25), f32(2.5)]
	mut zsum := f32(0)
	for z in zs {
		zsum += z
	}
	assert zsum > f32(3.74) && zsum < f32(3.76)

	ws := [f32(1.25), 2]
	mut wsum := f32(0)
	for w in ws {
		wsum += w
	}
	assert wsum > f32(3.24) && wsum < f32(3.26)

	fs := [f32(5.1), 3.1, 1.1, 9.1]
	mut fmin := fs[0]
	for f in fs {
		if f < fmin {
			fmin = f
		}
	}
	assert fmin == f32(1.1)

	gs := [1.0, f32(2.0)]
	mut gsum := f32(0)
	for g in gs {
		gsum += g
	}
	assert gsum > f32(2.99) && gsum < f32(3.01)

	hs := [f32(2.0), 1.0]
	mut hsum := f32(0)
	for h in hs {
		hsum += h
	}
	assert hsum > f32(2.99) && hsum < f32(3.01)

	deep := [f32(2.0), ((((((((((((((((((((1.0))))))))))))))))))))]
	mut deep_sum := f32(0)
	for deep_value in deep {
		deep_sum += deep_value
	}
	assert deep_sum == f32(3.0)

	ds := [1.0, 2.0]
	mut dsum := 0.0
	for d in ds {
		dsum += d
	}
	assert dsum > 2.99 && dsum < 3.01

	es := [f64(1.0), f32(2.0)]
	mut esum := 0.0
	for e in es {
		esum += e
	}
	assert esum > 2.99 && esum < 3.01

	alias_sum := add_all([MyAlias(5), MyAlias(7), MyAlias(3)])
	assert alias_sum == MyAlias((5 * 10 + 7 * 10) * 10 + 3 * 10)
	println('ok')
}

type MyAlias = i64

fn (a MyAlias) + (b MyAlias) MyAlias {
	return MyAlias(i64(a) * 10 + i64(b) * 10)
}

type UnusedAlias = i64

fn (a UnusedAlias) + (b UnusedAlias) UnusedAlias {
	return UnusedAlias(i64(a) + i64(b))
}

fn add_all[T](items []T) T {
	mut head := items[0]
	for item in items[1..] {
		head += item
	}
	return head
}
") or {
		panic(err)
	}

	for force_bounds in [false, true] {
		check_numeric_array_literals(src, os.join_path(root, 'program_${force_bounds}'), force_bounds)
	}
}

fn numeric_loop_load(typ string, name string, force_bounds bool) string {
	if force_bounds {
		return '(*(${typ}*)array_get(${name},'
	}
	return '(*((${typ}*)((${name}).data) + ('
}

fn check_numeric_array_literals(src string, bin string, force_bounds bool) {
	mut args := [@VEXE, '-b', 'c', '-o', bin]
	if force_bounds {
		args << '-force-bounds-checking'
	}
	args << src
	compile := os.exec(args)
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output

	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok'

	c_code := os.read_file(bin + '.c') or { panic(err) }
	c_compact := numeric_array_literal_compact_c(c_code)
	assert c_compact.contains('__new_array_noscan(0,6,sizeof(double))'), c_code
	assert c_code.contains('double x = ' + numeric_loop_load('double', 'xs', force_bounds)), c_code
	assert c_compact.contains('new_array_from_c_array(3,3,sizeof(i64)'), c_code
	assert !c_code.contains('i64 x = ' + numeric_loop_load('i64', 'xs', force_bounds)), c_code
	assert c_compact.contains('__new_array_noscan(0,2,sizeof(float))'), c_code
	assert c_code.contains('float z = ' + numeric_loop_load('float', 'zs', force_bounds)), c_code
	assert c_code.contains('float w = ' + numeric_loop_load('float', 'ws', force_bounds)), c_code
	assert c_compact.contains('__new_array_noscan(0,4,sizeof(float))'), c_code
	assert c_code.contains('float f = ' + numeric_loop_load('float', 'fs', force_bounds)), c_code
	assert c_code.contains('float g = ' + numeric_loop_load('float', 'gs', force_bounds)), c_code
	assert c_code.contains('float h = ' + numeric_loop_load('float', 'hs', force_bounds)), c_code
	assert c_code.contains('float deep_value = ' + numeric_loop_load('float', 'deep', force_bounds)), c_code
	assert c_code.contains('double d = ' + numeric_loop_load('double', 'ds', force_bounds)), c_code
	assert c_code.contains('double e = ' + numeric_loop_load('double', 'es', force_bounds)), c_code
	assert c_code.contains('add_all_T_MyAlias'), c_code
	assert !c_code.contains('add_all_T_i64'), c_code
	assert c_code.contains('__v3_internal_symbol_op_MyAlias__plus'), c_code
	assert c_code.contains('head = __v3_internal_symbol_op_MyAlias__plus(head, item);'), c_code
	assert !c_code.contains('head += item;'), c_code
	assert !c_code.contains('UnusedAlias__plus'), c_code
	assert !c_compact.contains('__new_array_noscan(0,4,sizeof(double))'), c_code
}
