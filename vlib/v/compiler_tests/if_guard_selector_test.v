import os
import v.tempname

const if_guard_selector_source = "struct Info {
	name string
}

fn maybe_info() ?Info {
	return Info{name: 'abc'}
}

fn check_if_guard() {
	if info := maybe_info() {
		name := info.name
		println(name)
	}
}

fn check_map_for_in() {
	mut m := map[string]int{}
	m['a'] = 1
	for name, _ in m {
		println(name)
	}
}

fn main() {
	match arguments()[1] {
		'if_guard' { check_if_guard() }
		'map_for_in' { check_map_for_in() }
		else { panic('unknown selector case') }
	}
}
"

fn test_if_guard_selector_keeps_payload_type() {
	root := os.join_path(os.vtmp_dir(), 'v_if_guard_selector_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	bin := os.join_path(root, 'app')
	src := os.join_path(root, 'main.v')
	os.write_file(src, if_guard_selector_source)!
	compile := os.exec([@VEXE, src, '-b', 'c', '-o', bin])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output

	for name, expected in {
		'if_guard':   'abc'
		'map_for_in': 'a'
	} {
		run := os.exec([bin, name])
		assert run.exit_code == 0, '${name}: ${run.output}'
		assert run.output.trim_space() == expected, '${name}: ${run.output}'
	}
}
