module main

import os
import rand

fn test_posix_stat_buffers_stay_on_the_stack_with_gc_none() {
	$if !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'stat-stack-${rand.ulid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	output := os.join_path(root, 'output.c')
	os.write_file(source, "import os
fn main() {
	_ := os.stat('.') or { return }
	_ := os.lstat('.') or { return }
}
")!
	result := os.exec([@VEXE, '-nocache', '-gc', 'none', '-o', output, source])
	assert result.exit_code == 0, result.output
	generated := os.read_file(output)!
	for name in ['os__stat', 'os__lstat'] {
		body := stat_storage_function_body(generated, name)
		assert body.len > 0, name
		assert body.contains('struct stat s = '), body
		assert !body.contains('v3_aligned_memdup'), body
	}
}

fn stat_storage_function_body(generated string, name string) string {
	mut body := generated
	for body.contains(' ${name}(') {
		body = body.all_after(' ${name}(')
		if body.all_before('\n').ends_with(') {') {
			return body.all_after('{\n').all_before('\n}')
		}
	}
	return ''
}
