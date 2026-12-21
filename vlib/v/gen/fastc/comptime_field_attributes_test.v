module fastc

import os
import v.cmdexec

// `field.attributes` in `$for field in T.fields` lists the typed attributes of the field,
// as json2's decoder reads them; `value.attributes` in `$for value in E.values`, those
// of the enum value.
fn test_fastc_comptime_field_attributes() {
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_field_attributes_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'v.mod'), "Module {\n\tname: 'attributes'\n}\n")!
	os.write_file(os.join_path(root, 'main.v'), 'module main

struct Foo {
	a int    @[required]
	b string @[skip]
	c f64
}

enum Color {
	red   @[json: "Red"]
	green
}

fn main() {
	\$for value in Color.values {
		for attr in value.attributes {
			println(\'\${value.name} \${attr.name} \${attr.has_arg} \${attr.arg}\')
		}
	}
	\$for field in Foo.fields {
		mut names := []string{}
		for attr in field.attributes {
			names << attr.name
		}
		println(\'\${field.name} \${names} \${field.attributes.any(it.name == "skip")}\')
	}
}
')!
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root],
		os.real_path(os.join_path(@DIR, '../../../..')), {
			'VEXE':                   @VEXE
			'VFLAGS':                 ''
			'VOSARGS':                ''
			'V_MACOS_V3_NO_FALLBACK': '1'
		})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == ['red json true Red', "a ['required'] false",
		"b ['skip'] true", 'c [] false'], run.output
}
