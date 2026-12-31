// vtest ownership
import os

// Under -autofree, a json2 hook of a main-module type is emitted as
// `main__Name_from_json_string`; a call from the json2 module must use that name.
const hook_source = 'import json2

struct Name {
mut:
	text string
}

fn (mut n Name) from_json_string(raw string) ! {
	n.text = raw.to_upper()
}

fn main() {
	n := json2.decode[Name](\'"ann"\')!
	println(n.text)
}
'

fn test_autofree_json2_hook_call() {
	dir := os.join_path(os.vtmp_dir(), 'autofree_json2_hook_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, hook_source)!
	bin := os.join_path(dir, 'main.exe')
	res := os.exec([@VEXE, '-autofree', '-o', bin, source])
	assert res.exit_code == 0, res.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ANN', run.output
}

fn test_autofree_does_not_redirect_module_calls_to_main() {
	dir := os.join_path(os.vtmp_dir(), 'autofree_module_call_${os.getpid()}')
	os.mkdir_all(os.join_path(dir, 'util'))!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'v.mod'), "Module { name: 'module_call' }\n")!
	os.write_file(os.join_path(dir, 'util', 'util.v'), 'module util\nimport os\npub fn pid() int { return os.getpid() }\n')!
	os.write_file(os.join_path(dir, 'main.v'), 'module main\nimport util\nfn os_getpid() int { return -123 }\nfn main() { assert os_getpid() == -123\n assert util.pid() > 0 }\n')!
	result := os.exec([@VEXE, '-autofree', '-gc', 'none', 'run', dir])
	assert result.exit_code == 0, result.output
}
