import os

fn test_shared_map_parameter_iteration_inside_lock() {
	root := os.join_path(os.vtmp_dir(), 'shared_map_parameter_iteration_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'program.v')
	os.write_file(source, 'enum Status { off on }
fn worker(shared values map[string]Status) {
	lock values {
		mut count := 0
		for key, value in values {
			assert key == "a"
			assert value == .on
			count++
		}
		assert count == 1
	}
	rlock values {
		mut count := 0
		for key, value in values {
			assert key == "a"
			assert value == .on
			count++
		}
		assert count == 1
	}
}
fn main() {
	shared values := map[string]Status{}
	lock values { values["a"] = .on }
	task := spawn worker(shared values)
	task.wait()
	println("ok")
}
')!
	mut flags := []string{}
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			flags << ['-gc', 'none']
			$if glibc ? {
				flags << '-glibc'
			}
		}
	}
	result := os.exec([@VEXE, ...flags, 'run', source])
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == 'ok', result.output
}
