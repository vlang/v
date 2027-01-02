import os

// `C.free` is a C function, and not a method of a V struct with the name `C`.
const autofree_struct_named_c_source = "import os

struct C {
	text string
	flag bool
}

fn (c C) twice() string {
	return c.text + c.text
}

struct Box {
	c C
}

fn update(list []C) []C {
	mut updated := []C{}
	for c in list {
		copy := C{
			...c
			flag: true
		}
		updated << copy
		updated << C{
			...c
			text: c.text + '!'
		}
	}
	return updated
}

fn check(n int) {
	text := 'a'.repeat(n)
	list := [C{
		text: text
	}]
	updated := update(list)
	assert updated.len == 2
	assert updated[0].text == text && updated[0].flag
	assert updated[1].text == text + '!' && !updated[1].flag
	assert list[0].text == text && !list[0].flag
	box := Box{
		c: updated[0]
	}
	assert box.c.twice() == text + text
}

fn main() {
	n := os.args.len + 3
	for _ in 0 .. 3 {
		check(n)
	}
	println('ok')
}
"

fn test_autofree_struct_named_c() {
	root := os.join_path(os.vtmp_dir(), 'autofree_struct_named_c_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_struct_named_c_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
			'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
	}
}
