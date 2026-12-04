module types

import os

const unsafe_flag_declarations = '@[flag]
enum Mode {
	a
	b
}

struct Holder {
mut:
	flags Mode
}

const constant_flags = Mode.a
const optional_flags = ?Mode(Mode.a)

fn make_flags() Mode {
	return .a
}
'

fn test_flag_enum_mutators_allow_unsafe_reference_fields() {
	root := os.join_path(os.vtmp_dir(), 'unsafe_flag_mutators_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, unsafe_flag_declarations + '
fn (holder &Holder) change() {
	unsafe { holder.flags.set(.b) }
	assert holder.flags == Mode.a | Mode.b
	unsafe { holder.flags.clear(.a) }
	assert holder.flags == Mode.b
	unsafe { holder.flags.toggle(.a) }
	assert holder.flags == Mode.a | Mode.b
	unsafe { holder.flags.clear_all() }
	assert holder.flags == Mode.zero()
	unsafe { holder.flags.set_all() }
	assert holder.flags == Mode.a | Mode.b
}

fn change_optional() ? {
	optional := ?Mode(Mode.a)
	unsafe { optional?.set(.b) }
	assert optional? == Mode.a | Mode.b
}

fn main() {
	holder := Holder{flags: .a}
	holder.change()
	assert holder.flags == Mode.a | Mode.b
	flags := Mode.a
	unsafe { flags.set(.b) }
	assert flags == Mode.a | Mode.b
	change_optional() or { panic("unexpected none") }
}
')!
	result := os.exec([@VEXE, '-no-retry-compilation', '-cc', @CCOMPILER, 'run', source])
	assert result.exit_code == 0, result.output
}

fn test_flag_enum_mutators_keep_safe_immutability_and_reject_rvalues_and_constants() {
	root := os.join_path(os.vtmp_dir(), 'unsafe_flag_mutators_bad_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	methods := ['set(.b)', 'clear(.a)', 'toggle(.b)', 'set_all()', 'clear_all()']
	method_names := methods.map(it.all_before('('))
	calls := method_names.map('check_${it}()')
	os.write_file(source, unsafe_flag_declarations + '
fn main() { ${calls.join('; ')} }
')!
	for receiver, use_unsafe in {
		'flags':          false
		'holder.flags':   false
		'make_flags()':   true
		'constant_flags': true
	} {
		for i, method in methods {
			call := '${receiver}.${method}'
			body := if use_unsafe { 'unsafe { ${call} }' } else { call }
			name := method_names[i]
			os.write_file(os.join_path(root, 'case_${name}.v'), 'fn check_${name}() {
	flags := Mode.a
	holder := Holder{flags: .a}
	${body}
}
')!
		}
		result := os.exec([@VEXE, '-no-retry-compilation', '-check', root])
		assert result.exit_code != 0, result.output
		diagnostics := result.output.split_into_lines().filter(it.contains(': error: '))
		for name in method_names {
			message := 'flag enum method `${name}` requires a mutable receiver'
			assert diagnostics.any(it.contains('case_${name}.v:') && it.contains(message)), '${receiver}.${name}: ${result.output}'
		}
	}
	for name in method_names {
		os.rm(os.join_path(root, 'case_${name}.v'))!
	}
	os.write_file(source, unsafe_flag_declarations + '
fn change() ? {
	unsafe { optional_flags?.set(.b) }
}
fn main() { change() or {} }
')!
	result := os.exec([@VEXE, '-no-retry-compilation', '-check', source])
	assert result.exit_code != 0, result.output
	assert result.output.contains('flag enum method `set` requires a mutable receiver'), result.output
}

fn test_unsafe_flag_mutators_reject_imported_constants_and_allow_local_shadows() {
	root := os.join_path(os.vtmp_dir(), 'unsafe_flag_imports_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'flags'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'unsafe_flag_imports' }\n")!
	os.write_file(os.join_path(root, 'flags', 'flags.v'), 'module flags
@[flag]
pub enum Mode {
	a
	b
}
pub const constant_flags = Mode.a
pub const optional_flags = ?Mode(Mode.a)
')!
	source := os.join_path(root, 'main.v')
	mut expected := map[string]string{}
	for method in ['set(.b)', 'clear(.a)', 'toggle(.b)', 'set_all()', 'clear_all()'] {
		method_name := method.all_before('(')
		for i, receiver in ['flags.constant_flags', '(flags.constant_flags)'] {
			name := '${method_name}_${i}'
			os.write_file(os.join_path(root, 'case_${name}.v'), 'import flags
fn check_${name}() {
	unsafe { ${receiver}.${method} }
}
')!
			expected[name] = method_name
		}
	}
	os.write_file(os.join_path(root, 'case_optional.v'), 'import flags
fn change() ? {
	unsafe { flags.optional_flags?.set(.b) }
}
fn check_optional() { change() or {} }
')!
	expected['optional'] = 'set'
	calls := expected.keys().map('check_${it}()')
	os.write_file(source, 'fn main() { ${calls.join('; ')} }\n')!
	rejected := os.exec([@VEXE, '-no-retry-compilation', '-message-limit', '10000', '-check', root])
	assert rejected.exit_code != 0, rejected.output
	diagnostics := rejected.output.split_into_lines().filter(it.contains(': error: '))
	for name, method in expected {
		assert diagnostics.any(it.contains('case_${name}.v:')
			&& it.contains('flag enum method `${method}` requires a mutable receiver')), '${name}: ${rejected.output}'
	}
	for name in expected.keys() {
		os.rm(os.join_path(root, 'case_${name}.v'))!
	}
	os.write_file(source, 'import flags as flaglib
struct Holder {
mut:
	constant_flags flaglib.Mode
}
fn main() {
	flags := Holder{constant_flags: .a}
	unsafe { flags.constant_flags.set(.b) }
	assert flags.constant_flags.has(.b)
}
')!
	result := os.exec([@VEXE, '-no-retry-compilation', '-cc', @CCOMPILER, 'run', root])
	assert result.exit_code == 0, result.output
}
