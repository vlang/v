import os

const unnecessary_source = 'fn compare(p &int) bool {\n\treturn p == unsafe { nil }\n}\n\nfn main() {\n\tx := 1\n\tprintln(compare(&x))\n}\n'

const needed_source = 'fn first(p &int) int {\n\treturn unsafe { p[0] }\n}\n\nfn main() {\n\tx := 1\n\tprintln(first(&x))\n}\n'

fn write_unsafe_case(name string, source string) !string {
	path := os.join_path(os.temp_dir(), 'vvet_unsafe_${name}_${os.getpid()}.v')
	os.write_file(path, source)!
	return path
}

fn test_unnecessary_unsafe_is_reported() {
	path := write_unsafe_case('unnecessary', unnecessary_source)!
	defer {
		os.rm(path) or {}
	}
	res := os.exec([os.getenv('VEXE'), 'vet', '-u', '-nocolor', path])
	assert res.exit_code == 0, res.output
	assert res.output.contains('unnecessary `unsafe` block'), res.output
}

fn test_needed_unsafe_is_not_reported() {
	path := write_unsafe_case('needed', needed_source)!
	defer {
		os.rm(path) or {}
	}
	res := os.exec([os.getenv('VEXE'), 'vet', '-u', '-nocolor', path])
	assert res.exit_code == 0, res.output
	assert !res.output.contains('unnecessary `unsafe` block'), res.output
}

fn test_unsafe_fix_removes_the_block() {
	path := write_unsafe_case('fix', unnecessary_source)!
	defer {
		os.rm(path) or {}
	}
	res := os.exec([os.getenv('VEXE'), 'vet', '-u', '-fix', '-nocolor', path])
	assert res.exit_code == 0, res.output
	fixed := os.read_file(path)!
	assert !fixed.contains('unsafe'), fixed
	assert fixed.contains('p == nil'), fixed
}

fn test_nested_needed_block_is_kept() {
	source := 'fn main() {\n\tx := 1\n\tp := &x\n\tunsafe {\n\t\tdefer {\n\t\t\tunsafe {\n\t\t\t\tprintln(p[0])\n\t\t\t}\n\t\t}\n\t}\n}\n'
	path := write_unsafe_case('nested', source)!
	defer {
		os.rm(path) or {}
	}
	res := os.exec([os.getenv('VEXE'), 'vet', '-u', '-fix', '-nocolor', path])
	assert res.exit_code == 0, res.output
	fixed := os.read_file(path)!
	// The inner wrapper goes away, the outer one still covers the pointer index.
	assert fixed.split('unsafe').len - 1 == 1, fixed
	check := os.exec([os.getenv('VEXE'), '-check', path])
	assert check.exit_code == 0, check.output
}

fn test_library_module_file_is_checked() {
	dir := os.join_path(os.temp_dir(), 'vvet_unsafe_${os.getpid()}', 'vvetlib')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(os.dir(dir)) or {}
	}
	path := os.join_path(dir, 'lib.v')
	os.write_file(path, 'module vvetlib\n\nfn compare(p &int) bool {\n\treturn p == unsafe { nil }\n}\n')!
	res := os.exec([os.getenv('VEXE'), 'vet', '-u', '-nocolor', path])
	assert res.exit_code == 0, res.output
	assert res.output.contains('unnecessary `unsafe` block'), res.output
}

fn test_module_file_uses_sibling_declarations() {
	root := os.join_path(os.temp_dir(), 'vvet_unsafe_module_${os.getpid()}')
	module_dir := os.join_path(root, 'vvetlib')
	os.mkdir_all(module_dir)!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(module_dir, 'types.v'), 'module vvetlib\n\npub struct Box {\n\tvalue int\n}\n')!
	path := os.join_path(module_dir, 'check.v')
	os.write_file(path, 'module vvetlib\n\nfn compare(p &int) bool {\n\treturn p == unsafe { nil }\n}\n\nfn make() Box {\n\treturn Box{ value: 1 }\n}\n')!
	res := os.exec([os.getenv('VEXE'), 'vet', '-u', '-module', '-nocolor', path])
	assert res.exit_code == 0, res.output
	assert res.output.contains('unnecessary `unsafe` block'), res.output
}

fn test_unsafe_in_inactive_comptime_branch_is_not_reported() {
	other := if os.user_os() == 'windows' { 'linux' } else { 'windows' }
	source := 'fn main() {\n\t$if ${other} {\n\t\tunsafe { println(1) }\n\t}\n}\n'
	path := write_unsafe_case('comptime', source)!
	defer {
		os.rm(path) or {}
	}
	res := os.exec([os.getenv('VEXE'), 'vet', '-u', '-nocolor', path])
	assert res.exit_code == 0, res.output
	assert !res.output.contains('unnecessary `unsafe` block'), res.output
}

fn test_unsafe_fix_preserves_expression_grouping() {
	source := 'fn main() {\n\ta := 3\n\tb := 5\n\tprintln(2 * unsafe { a + b })\n}\n'
	path := write_unsafe_case('precedence', source)!
	defer { os.rm(path) or {} }
	res := os.exec([os.getenv('VEXE'), 'vet', '-u', '-fix', '-nocolor', path])
	assert res.exit_code == 0, res.output
	assert os.read_file(path)! == source
}

fn test_module_check_never_restores_a_stale_backup() {
	dir := os.join_path(os.temp_dir(), 'vvet_module_backup_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	backup := path + '.vvet_backup'
	stale := 'fn main() {}\n'
	os.write_file(path, unnecessary_source)!
	os.write_file(backup, stale)!
	res := os.exec([os.getenv('VEXE'), 'vet', '-u', '-module', '-nocolor', path])
	assert res.exit_code == 0, res.output
	assert res.output.contains('unnecessary `unsafe` block'), res.output
	assert os.read_file(path)! == unnecessary_source
	assert os.read_file(backup)! == stale
}
