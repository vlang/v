// vtest ownership
import os

// Reassigning a pointer to a fresh struct that moves a field of the old value
// is not a cyclic local-storage alias.
const reassigned_pointer_source = 'struct Event {
mut:
	code int
	text string
}

fn single(n int) &Event {
	mut event := &Event{
		code: n
		text: "a \${n}"
	}
	match n {
		1...8 {
			event = &Event{
				code: n + 1
				text: event.text
			}
		}
		else {}
	}
	return event
}

fn main() {
	println(single(3).code)
}
'

fn test_ownership_reassigned_pointer_field_return() {
	dir := os.join_path(os.vtmp_dir(), 'ownership_reassigned_ptr_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, reassigned_pointer_source)!
	flags := ['-ownership', '-autofree']
	binaries := flags.map(os.join_path(dir, 'main${it}.exe'))
	mut builds := []thread os.Result{}
	for i, flag in flags {
		builds << spawn os.exec([@VEXE, flag, '-o', binaries[i], source])
	}
	for i, res in builds.wait() {
		flag := flags[i]
		assert res.exit_code == 0, '${flag}: ${res.output}'
		run := os.exec([binaries[i]])
		assert run.exit_code == 0, '${flag}: ${run.output}'
		assert run.output.trim_space() == '4', '${flag}: ${run.output}'
	}
}
