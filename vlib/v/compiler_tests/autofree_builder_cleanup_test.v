import os

const autofree_builder_cleanup_source = 'import strings

fn simple() {
	mut builder := strings.new_builder(8)
	builder.write_string("ab")
	value := builder.str()
	assert value == "ab"
}

fn empty() {
	mut builder := strings.new_builder(8)
	value := builder.str()
	assert value == ""
	assert builder.len == 0
}

fn reuse() {
	mut builder := strings.new_builder(16)
	builder.write_string("first")
	first := builder.str()
	assert builder.len == 0
	builder.write_string("second")
	second := builder.str()
	assert first == "first"
	assert second == "second"
}

fn make_builder() strings.Builder {
	return strings.new_builder(16)
}

fn make_text() string {
	mut builder := make_builder()
	builder.write_string("returned")
	return builder.str()
}

fn returned() {
	value := make_text()
	assert value == "returned"
}

fn main() {
	eprintln("BEGIN simple")
	simple()
	eprintln("END simple")
	eprintln("BEGIN empty")
	empty()
	eprintln("END empty")
	eprintln("BEGIN reuse")
	reuse()
	eprintln("END reuse")
	eprintln("BEGIN returned")
	returned()
	eprintln("END returned")
}
'

fn test_autofree_releases_builder_and_independent_str_results() {
	root := os.join_path(os.vtmp_dir(), 'autofree_builder_cleanup_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_builder_cleanup_source)!
	mut extra_args := []string{}
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		extra_args << ['-cflags', '-fsanitize=address -g']
	}
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', ...mode, ...extra_args, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'simple':   2
			'empty':    2
			'reuse':    3
			'returned': 2
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}
