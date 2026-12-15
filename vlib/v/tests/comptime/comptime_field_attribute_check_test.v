import os

fn check_field_attribute_errors(body string, field_type string, full_build bool) os.Result {
	root := os.join_path(os.vtmp_dir(), 'field_attribute_check_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'main.v')
	os.write_file(path, '@[attribute]
struct CheckOpt { text string }
@[attribute]
struct UnrelatedOpt {}
struct Plain {
	unmarked []int
	unrelated []int @[UnrelatedOpt]
	marked ${field_type} @[CheckOpt: "marked"]
}
fn check_attributes[T](x T) {
	\$for field in T.fields {
		\$for attr in field.attributes {
			${body}
		}
	}
}
fn main() { check_attributes(Plain{}) }
') or { panic(err) }
	flags := if full_build {
		['-o', os.join_path(root, 'program')]
	} else {
		['-no-builtin', '-check']
	}
	return os.exec([@VEXE, '-nocolor', ...flags, path])
}

fn test_check_reports_compile_errors_in_generic_field_attributes() {
	bodies := [
		'$if attr is CheckOpt { $if field.typ !is string { $compile_error("attribute field requires string") } }',
		'$if attr is CheckOpt && field.typ !is string { $compile_error("attribute field requires string") }',
		'$if attr !is CheckOpt {} $else { $if field.typ !is string { $compile_error("attribute field requires string") } }',
		'$if attr.name == "CheckOpt" { $if field.typ !is string { $compile_error("attribute field requires string") } }',
		'$if attr !is CheckOpt || field.typ is string {} $else { $compile_error("attribute field requires string") }',
	]
	for body in bodies {
		invalid := check_field_attribute_errors(body, '[]int', false)
		assert invalid.exit_code != 0, '${body}\n${invalid.output}'
		assert invalid.output.contains('compile-time error: attribute field requires string'), invalid.output
		valid := check_field_attribute_errors(body, 'string', false)
		assert valid.exit_code == 0, '${body}\n${valid.output}'
	}
	invalid_build := check_field_attribute_errors(bodies[0], '[]int', true)
	assert invalid_build.exit_code != 0, invalid_build.output
	assert invalid_build.output.contains('compile-time error: attribute field requires string'), invalid_build.output
	valid_build := check_field_attribute_errors(bodies[0], 'string', true)
	assert valid_build.exit_code == 0, valid_build.output
}
