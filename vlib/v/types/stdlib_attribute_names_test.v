module main

import os

fn test_veb_metadata_names_are_known_and_case_sensitive() {
	root := os.join_path(os.vtmp_dir(), 'veb_attribute_names_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'main.v')
	source := 'struct Payload {
		name string @[description: \'A name\'; example: \'"V"\']
	}
	@[connect]
	fn connect_route() {}
	@[trace]
	fn trace_route() {}
	fn main() {
		println(Payload{})
		connect_route()
		trace_route()
	}'
	os.write_file(path, source) or { panic(err) }
	mut compiler := [@VEXE]
	$if linux && glibc ? {
		job := os.getenv('GITHUB_JOB')
		if job == 'sanitize-memory-clang' {
			compiler << ['-d', 'glibc']
		} else if job == 'sanitize-address-clang-without-gc' {
			compiler << '-glibc'
		}
	}
	accepted := os.exec([...compiler, '-W', '-check', path])
	assert accepted.exit_code == 0, accepted.output
	for name, fixture in {
		'description': 'struct DescriptionPayload {
	name string @[Description: \'A name\'; example: \'"V"\']
}
'
		'example':     'struct ExamplePayload {
	name string @[description: \'A name\'; Example: \'"V"\']
}
'
		'connect':     '@[Connect]\nfn connect_route() {}\n'
		'trace':       '@[Trace]\nfn trace_route() {}\n'
	} {
		os.write_file(os.join_path(root, '${name}.v'), 'module main\n' + fixture)!
	}
	os.write_file(path, 'fn main() {
	println(DescriptionPayload{})
	println(ExamplePayload{})
	connect_route()
	trace_route()
}
')!
	rejected := os.exec([...compiler, '-nocolor', '-W', '-check', root])
	assert rejected.exit_code != 0, rejected.output
	errors := rejected.output.split_into_lines().filter(it.contains(': error: '))
	for name in ['description', 'example', 'connect', 'trace'] {
		assert errors.any(it.contains('${name}.v:')
			&& it.contains('unknown attribute `${name.capitalize()}`')), rejected.output
	}
}
