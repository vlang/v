module main

import os
import time

struct PrivateReturnCase {
	name     string
	provider string
	body     string
}

const private_return_cases = [
	PrivateReturnCase{
		name:     'missing_str'
		provider: 'module opaque\nstruct Record { secret int }\npub fn make_record() Record { return Record{secret: 7} }\n'
		body:     ' println(opaque.make_record().str()) '
	},
	PrivateReturnCase{
		name:     'private_str'
		provider: 'module opaque\nstruct Record { secret int }\npub fn make_record() Record { return Record{secret: 7} }\nfn (r Record) str() string { return "record" }\n'
		body:     ' println(opaque.make_record().str()) '
	},
	PrivateReturnCase{
		name:     'embedded_str'
		provider: 'module opaque\nstruct Inner {}\npub fn (i Inner) str() string { return "inner" }\nstruct Outer { Inner; secret int }\npub fn make_outer() Outer { return Outer{secret: 7} }\n'
		body:     ' println(opaque.make_outer().str()) '
	},
	PrivateReturnCase{
		name:     'alias_double_pointer'
		provider: 'module opaque\npub struct Record {}\npub type Alias = Record\nfn (r Record) hidden() int { return 1 }\npub fn make_alias() Alias { return Alias(Record{}) }\n'
		body:     '\n value := opaque.make_alias()\n p := &value\n pp := &p\n callback := pp.hidden\n println(callback())\n'
	},
	PrivateReturnCase{
		name:     'method_value'
		provider: 'module opaque
struct Record {}
pub fn make_record() Record { return Record{} }
fn (r Record) private_method() int { return 1 }
'
		body:     '
 callback := opaque.make_record().private_method
 println(callback())
'
	},
	PrivateReturnCase{
		name:     'generic_method_value'
		provider: 'module opaque
struct Record[T] { value T }
pub fn make_record[T](value T) Record[T] { return Record[T]{value: value} }
fn (r Record[T]) private_method() T { return r.value }
'
		body:     '\n callback := opaque.make_record[int](1).private_method\n println(callback())\n'
	},
	PrivateReturnCase{
		name:     'double_pointer_method'
		provider: 'module opaque\nstruct Record {}\npub fn make_record() Record { return Record{} }\nfn (r Record) private_method() int { return 1 }\n'
		body:     '\n record := opaque.make_record()\n p := &record\n pp := &p\n callback := pp.private_method\n println(callback())\n'
	},
	PrivateReturnCase{
		name:     'embedded_method'
		provider: 'module opaque\nstruct Inner {}\nfn (i Inner) private_method() int { return 1 }\nstruct Outer { Inner }\npub fn make_outer() Outer { return Outer{} }\n'
		body:     ' println(opaque.make_outer().private_method()) '
	},
	PrivateReturnCase{
		name:     'direct_shadow'
		provider: 'module opaque\npub struct Inner {}\npub fn (i Inner) value() int { return 1 }\nstruct Outer { Inner }\nfn (o Outer) value() int { return 2 }\npub fn make_outer() Outer { return Outer{} }\n'
		body:     ' println(opaque.make_outer().value()) '
	},
	PrivateReturnCase{
		name:     'alias_shadow'
		provider: 'module opaque\npub struct Inner {}\npub fn (i Inner) value() int { return 1 }\npub struct Outer { Inner }\npub type Alias = Outer\nfn (a Alias) value() int { return 2 }\npub fn make_alias() Alias { return Alias(Outer{}) }\n'
		body:     ' println(opaque.make_alias().value()) '
	},
	PrivateReturnCase{
		name:     'generic_shadow'
		provider: 'module opaque\npub struct Inner {}\npub fn (i Inner) value() int { return 1 }\nstruct Outer[T] {\n Inner\n item T\n}\nfn (o Outer[T]) value() T { return o.item }\npub fn make_outer[T](item T) Outer[T] { return Outer[T]{item: item} }\n'
		body:     ' println(opaque.make_outer[int](2).value()) '
	},
]

const private_return_batch_root = os.join_path(os.vtmp_dir(),
	'v3_private_return_batch_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(private_return_batch_root) or {}
}

fn private_return_diagnostics() ![]string {
	root := private_return_batch_root
	diagnostics := os.join_path(root, 'diagnostics.txt')
	if !os.is_file(diagnostics) {
		mut calls := []string{cap: private_return_cases.len}
		for probe in private_return_cases {
			// Every case imports a different provider with the original opaque
			// module name. A failed check must identify its own source file.
			provider := os.join_path(root, probe.name, 'opaque')
			os.mkdir_all(provider)!
			os.write_file(os.join_path(provider, 'opaque.v'), probe.provider)!
			name := 'check_${probe.name}'
			os.write_file(os.join_path(root, 'case_${probe.name}.v'), 'import ${probe.name}.opaque\nfn ${name}() {${probe.body}}\n')!
			calls << '${name}()'
		}
		os.write_file(os.join_path(root, 'main.v'), 'fn main() { ${calls.join('; ')} }\n')!
		result := os.exec([@VEXE, '-message-limit', '10000', '-check', root])
		assert result.exit_code != 0, result.output
		os.write_file(diagnostics, result.output)!
	}
	return os.read_lines(diagnostics)!
}

fn assert_private_return_diagnostic(name string, message string) ! {
	diagnostics := private_return_diagnostics()!
	assert diagnostics.any(it.contains('case_${name}.v:') && it.contains(': error: ')
		&& it.contains(message)), '${name}: ${diagnostics.join('\n')}'
}

fn test_private_return_type_still_hides_private_fields_and_its_name() {
	root := os.join_path(os.vtmp_dir(), 'v3_private_return_fields_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'opaque'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'opaque', 'opaque.v'), 'module opaque
struct Record {
 secret int
pub:
 value int
}

pub fn make_record() Record { return Record{secret: 1, value: 2} }
')!
	path := os.join_path(root, 'main.v')
	os.write_file(path, 'import opaque
fn main() {
 value := opaque.make_record()
 println(value.secret)
 _ := opaque.Record{}
}
')!
	result := os.exec([@VEXE, '-check', path])
	assert result.exit_code != 0, result.output
	assert result.output.contains('private'), result.output
	assert result.output.contains('value.secret'), result.output
	assert result.output.contains('opaque.Record'), result.output
}

fn test_private_return_type_requires_explicit_str() {
	assert_private_return_diagnostic('missing_str', 'cannot stringify private type')!
	assert_private_return_diagnostic('private_str', 'str` is private')!
	root := os.join_path(os.vtmp_dir(), 'v3_private_return_str_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'opaque'))!
	defer { os.rmdir_all(root) or {} }
	module_path := os.join_path(root, 'opaque', 'opaque.v')
	os.write_file(module_path, 'module opaque\nstruct Record { secret int }\npub fn make_record() Record { return Record{secret: 7} }\npub fn (r Record) str() string { return "record" }\n')!
	path := os.join_path(root, 'main.v')
	os.write_file(path, 'import opaque\nfn main() { println(opaque.make_record().str()) }\n')!
	result_with_method := os.exec([@VEXE, '-check', path])
	assert result_with_method.exit_code == 0, result_with_method.output
}

fn test_public_outer_implicit_str_over_embedded_private_str() {
	root := os.join_path(os.vtmp_dir(), 'v3_embedded_private_str_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'opaque'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'opaque', 'opaque.v'), 'module opaque\nstruct Inner {}\nfn (i Inner) str() string { return "inner" }\npub struct Outer { Inner }\n')!
	path := os.join_path(root, 'main.v')
	os.write_file(path, 'import opaque\nfn main() { println(opaque.Outer{}.str()) }\n')!
	result := os.exec([@VEXE, '-check', path])
	assert result.exit_code == 0, result.output
}

fn test_private_return_type_rejects_embedded_str_override() {
	assert_private_return_diagnostic('embedded_str', 'cannot stringify private type')!
}

fn test_private_alias_method_value_through_double_pointer_is_rejected() {
	assert_private_return_diagnostic('alias_double_pointer', 'hidden` is private')!
}

fn test_private_method_value_on_private_return_type_is_rejected() {
	assert_private_return_diagnostic('method_value', 'Record.private_method` is private')!
}

fn test_private_generic_method_value_on_private_return_type_is_rejected() {
	assert_private_return_diagnostic('generic_method_value', 'Record[int].private_method` is private')!
}

fn test_private_method_value_through_double_pointer_is_rejected() {
	assert_private_return_diagnostic('double_pointer_method', 'Record.private_method` is private')!
}

fn test_private_embedded_method_on_private_return_type_is_rejected() {
	assert_private_return_diagnostic('embedded_method', 'private_method` is private')!
}

fn test_direct_private_method_wins_over_public_embedded_namesake() {
	assert_private_return_diagnostic('direct_shadow', 'value` is private')!
}

fn test_alias_private_method_wins_over_public_embedded_namesake() {
	assert_private_return_diagnostic('alias_shadow', 'value` is private')!
}

fn test_private_generic_method_wins_over_public_embedded_namesake() {
	assert_private_return_diagnostic('generic_shadow', 'value` is private')!
}
