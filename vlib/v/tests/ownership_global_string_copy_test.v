import os

const ownership_global_string_copy_source = "__global current string

fn get() string {
	return current
}

fn main() {
	n := 1
	current = 'a\${n}'
	old := get()
	current = 'b\${n}'
	println(old)
	println(current)
}
"

const ownership_global_string_literal_source = "import os

__global shared string

fn tags() int {
	t := [shared]
	return t.len
}

fn names() int {
	m := {
		'a': shared
	}
	return m.len
}

fn main() {
	shared = 'g'.repeat(os.args.len + 20)
	mut total := 0
	for _ in 0 .. 3 {
		total += tags()
	}
	total += names()
	println(total - 1)
	println(shared)
}
"

fn test_ownership_global_string_reads_are_copied() {
	root := os.join_path(os.vtmp_dir(), 'ownership_global_string_copy_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	cases := {
		'copy':    ownership_global_string_copy_source
		'literal': ownership_global_string_literal_source
	}
	for name, source in cases {
		path := os.join_path(root, '${name}.v')
		os.write_file(path, source)!
		for flag in ['-autofree'] {
			mut args := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-enable-globals',
				'-gc', 'none', flag]
			$if windows {
				args << '-cc'
				args << 'gcc'
			}
			args << 'run'
			args << path
			out := os.exec(args)
			assert out.exit_code == 0, '${name} ${flag}: ${out.output}'
			lines := out.output.trim_space().split_into_lines()
			if name == 'copy' {
				assert lines == ['a1', 'b1'], '${flag}: ${out.output}'
			} else {
				assert (lines.len == 2) && (lines[0] == '3'), '${flag}: ${out.output}'
				assert (lines[1].len > 20) && (lines[1] == 'g'.repeat(lines[1].len)), '${flag}: ${out.output}'
			}
		}
	}
}
