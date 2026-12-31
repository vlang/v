import os

const ownership_global_drop_source = "struct Conn implements Drop {
	id int
}

fn (mut c Conn) drop() {
	println('close \${c.id}')
}

__global active Conn

fn open(id int) {
	active = Conn{id}
}

fn main() {
	open(1)
	println('use \${active.id}')
}
"

const ownership_static_drop_source = '@[unsafe]
fn count(n int) int {
	mut static seen := []int{}
	seen << n
	return seen.len
}

fn main() {
	for i in 0 .. 3 {
		println(unsafe { count(i) })
	}
}
'

fn test_ownership_global_assignment_keeps_value_after_call() {
	root := os.join_path(os.vtmp_dir(), 'ownership_global_static_lifetime_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	cases := {
		'global': ownership_global_drop_source
		'static': ownership_static_drop_source
	}
	expected := {
		'global': 'close 0\nuse 1'
		'static': '1\n2\n3'
	}
	for name, source in cases {
		path := os.join_path(root, '${name}.v')
		os.write_file(path, source)!
		mut args := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-ownership']
		if name == 'global' {
			args << '-enable-globals'
		}
		args << 'run'
		args << path
		out := os.exec(args)
		assert out.exit_code == 0, '${name}: ${out.output}'
		assert out.output.trim_space() == expected[name], '${name}: ${out.output}'
	}
}
