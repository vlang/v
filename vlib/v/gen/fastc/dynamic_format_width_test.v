module fastc

import os
import v.cmdexec
import v.pref

// `${x:(width)}` pads by a width read at run time, as the C backend does: a negative width
// left-aligns, `-(width)` flips the alignment, and Unicode text pads by display width.
// v.eval's runtime formatter, which cmd/v always imports, uses it.
fn test_dynamic_interpolation_width_pads_at_run_time() {
	source := "module main

fn pad(name string, width int) string {
	return '|\${name:(width)}|\${name:-(width)}|\${name:(-width)}|'
}

fn main() {
	width := 7
	narrow := -4
	n := 42
	println(pad('FastC', width))
	println(pad('FastC', narrow))
	println('|\${n:(width)}|\${n:(narrow)}|\${'界':(width - 3)}|\${'👩🏽‍💻':(width - 3)}|')
}
"
	root := os.join_path(os.vtmp_dir(), 'fastc_dynamic_format_width_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	prefs := pref.new_preferences()
	c_source := generate(source, 'dynamic_format_width.v', prefs) or { panic(err) }
	c_file := os.join_path(root, 'program.c')
	bin_file := os.join_path(root, 'program')
	os.write_file(c_file, c_source) or { panic(err) }
	tcc := os.join_path(prefs.vroot, 'thirdparty', 'tcc', 'tcc.exe')
	compiled := cmdexec.run(tcc, ['-std=gnu11', '-o', bin_file, c_file])
	assert compiled.exit_code == 0, compiled.output
	run := cmdexec.run(bin_file, [])
	assert run.exit_code == 0, run.output
	assert run.output == '|  FastC|FastC  |FastC  |\n|FastC|FastC|FastC|\n|     42|42  |  界|  👩🏽‍💻|\n', run.output
}

// `${x:(width).(precision)f}` formats a float with a run-time precision and pads it by a
// run-time width; other values reject the form instead of dropping it.
fn test_dynamic_float_width_and_precision_use_the_fixed_formatter() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	c_source := generate("module main

fn fixed(value f64, width int, precision int) string {
	return '[\${value:(width).(precision)f}]'
}

fn main() {
	println(fixed(1.25, 6, 2))
}
",
		'dynamic_float_format.v', prefs) or { panic(err) }
	assert c_source.contains('v_fastc_f64_fixed(__vf_float, (int)(precision))'), c_source
	assert c_source.contains('int __vf_width = (int)(width);'), c_source
	if _ := generate("module main

fn fixed(value int, width int, precision int) string {
	return '[\${value:(width).(precision)f}]'
}

fn main() {
	println(fixed(1, 6, 2))
}
",
		'dynamic_integer_precision.v', prefs)
	{
		assert false, 'an integer accepted a run-time float precision'
	} else {
		assert err.msg().contains('interpolation format `*.*f` for `int`'), err.msg()
	}
}
