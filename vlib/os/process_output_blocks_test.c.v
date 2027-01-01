import os

#flag -I @VEXEROOT/vlib/os/testdata
#include "process_output_block_malloc.h"

fn C.deny_process_output_block()
fn C.process_output_blocks_taken() int
fn C.process_output_blocks_given_back() int

const child_arg = 'process_output_blocks_child'
// More than three blocks of the output of a process.
const big_size = 200000

// run_as_child is what this test program does when it is started as its own child:
// `hi` and `big` print a text; `read` and `deny` read the output of a `hi` child, and with
// `deny` the C library first stops giving blocks of the size that an output is read into.
fn run_as_child(mode string) {
	match mode {
		'hi' {
			println('hi')
		}
		'big' {
			print('x'.repeat(big_size))
		}
		else {
			if mode == 'deny' {
				C.deny_process_output_block()
			}
			result := os.exec([os.executable(), child_arg, 'hi'])
			println('output=${result.output.trim_space()}')
		}
	}
	exit(0)
}

fn testsuite_begin() {
	if os.args.len == 3 && os.args[1] == child_arg {
		run_as_child(os.args[2])
	}
}

// child starts this test program as the child, and returns its exit code, output and errors.
fn child(mode string) (int, string, string) {
	mut p := os.new_process(os.executable())
	p.set_args([child_arg, mode])
	p.set_redirect_stdio()
	p.run()
	output := p.stdout_slurp()
	errors := p.stderr_slurp()
	p.wait()
	code := p.code
	p.close()
	return code, output, errors
}

fn test_the_child_reads_the_output_when_it_gets_its_block() {
	code, output, errors := child('read')
	assert code == 0, errors
	assert output.trim_space() == 'output=hi'
}

fn test_reading_an_output_stops_the_program_when_there_is_no_memory_for_a_block() {
	// Without a block there is nowhere to read into. Going on would return an empty output, as if
	// the command had printed nothing.
	code, output, errors := child('deny')
	assert code != 0, output
	assert !output.contains('output='), output
	assert errors.contains('os: no memory for a block of the output of a process'), errors
}

fn test_exec_gives_back_every_block_that_it_takes() {
	taken := C.process_output_blocks_taken()
	given_back := C.process_output_blocks_given_back()
	result := os.exec([os.executable(), child_arg, 'big'])
	assert result.output.len == big_size
	now_taken := C.process_output_blocks_taken() - taken
	now_given_back := C.process_output_blocks_given_back() - given_back
	println('os.exec: ${now_taken} blocks taken, ${now_given_back} given back')
	assert now_taken > 0
	assert now_given_back == now_taken
}

fn test_the_slurps_of_a_process_give_back_every_block_that_they_take() {
	taken := C.process_output_blocks_taken()
	given_back := C.process_output_blocks_given_back()
	code, output, errors := child('big')
	assert code == 0, errors
	assert output.len == big_size, errors
	now_taken := C.process_output_blocks_taken() - taken
	now_given_back := C.process_output_blocks_given_back() - given_back
	println('slurps: ${now_taken} blocks taken, ${now_given_back} given back')
	assert now_taken > 0
	assert now_given_back == now_taken
}
