// vtest ownership
// vtest vflags: -ownership
module main

import os

fn test_owned_process_never_starts_on_drop() {
	for i in 0 .. 5 {
		name := 'unused-program-${i}'
		owner := os.new_owned_process(name.clone())
		assert *owner.filename() == name
	}
}

fn test_owned_process_wait_and_release() {
	mut owner := os.new_owned_process(@VEXE)
	owner.set_args(['unused'.to_owned()])
	owner.set_args(['-version'.to_owned()])
	first := owner.wait()
	again := owner.wait()
	assert first == 0
	assert again == first
	owner.drop()
	owner.drop()
}

fn test_owned_process_preserves_argument_slice_source() {
	args := ['first'.to_owned(), 'second'.to_owned()]
	{
		mut owner := os.new_owned_process('unused')
		owner.set_args(args[1..])
	}
	assert args[1] == 'second'
}
