import os
import v.tempname

const ierror_free_payload_source = 'struct CustomErr {
	Error
	detail string
}

fn (e CustomErr) msg() string {
	return e.detail
}

fn note_cleanup() {
	eprintln("custom cleanup")
}

@[unsafe]
fn (mut e CustomErr) free() {
	note_cleanup()
	unsafe { e.detail.free() }
}

struct WrappedErr {
	CustomErr
}

struct EmptyErrorHolder {
	err IError
}

fn fail_custom() !int {
	return IError(&CustomErr{
		detail: "owned detail".clone()
	})
}

fn main() {
	eprintln("BEGIN pointer")
	_ := fail_custom() or {
		unsafe {
			err.free()
			err.free()
		}
		0
	}
	eprintln("END pointer")
	eprintln("BEGIN value")
	value := IError(CustomErr{detail: "boxed detail".clone()})
	unsafe { value.free() }
	eprintln("END value")
	eprintln("BEGIN promoted")
	promoted := IError(&WrappedErr{CustomErr{detail: "embedded detail".clone()}})
	unsafe { promoted.free() }
	eprintln("END promoted")
	eprintln("BEGIN message")
	message := error("allocated message".clone())
	unsafe { message.free() }
	eprintln("END message")
	eprintln("BEGIN plain")
	plain := IError(Error{})
	unsafe { plain.free() }
	eprintln("END plain")
	eprintln("BEGIN sentinels")
	sentinel := error_sentinel
	unsafe { sentinel.free() }
	assert sentinel.msg() == "error"
	empty := EmptyErrorHolder{}.err
	unsafe { empty.free() }
	eprintln("END sentinels")
	eprintln("BEGIN none")
	none_error := IError(none)
	unsafe { none_error.free() }
	eprintln("END none")
}
'

fn test_ierror_free_calls_concrete_cleanup_before_freeing_the_object() {
	root := os.join_path(os.vtmp_dir(), 'ierror_free_payload_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	binary := os.join_path(root, 'main')
	os.write_file(source, ierror_free_payload_source)!
	// Repeated cached builds exercise dispatch generation beside the entry program.
	for mode in [[]string{}, []string{}, ['-nocache'], ['-nocache', '-no-parallel']] {
		compile := os.exec([@VEXE, '-b', 'c', '-gc', 'none', '-d', 'trace_free', '-no-retry-compilation',
			...mode, '-o', binary, source])
		assert compile.exit_code == 0, '${mode}: ${compile.output}'
		result := os.exec([binary])
		assert result.exit_code == 0, '${mode}: ${result.output}'
		assert result.output.count('custom cleanup') == 3, '${mode}: ${result.output}'
		for region, expected in {
			'pointer':   2
			'value':     2
			'promoted':  2
			'message':   2
			'plain':     1
			'sentinels': 0
			'none':      1
		} {
			trace := result.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${result.output}'
		}
	}
}
