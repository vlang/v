import os
import time

const source_run_poll_interval = 5 * time.millisecond
const source_run_timeout = 30 * time.second

struct SourceRunResult {
	code   int
	output string
}

fn run_lock_probe(executable_path string, mode string) !SourceRunResult {
	mut p := os.new_process(executable_path)
	p.set_args([mode])
	p.set_redirect_stdio()
	// Kill the whole process group on timeout before draining its pipes, so a
	// descendant cannot keep stdout_slurp() waiting for EOF.
	p.use_pgroup = true
	p.run()
	watch := time.new_stopwatch()
	for p.is_alive() && watch.elapsed() < source_run_timeout {
		time.sleep(source_run_poll_interval)
	}
	if p.is_alive() {
		p.signal_pgkill()
		p.wait()
		stdout := p.stdout_slurp()
		stderr := p.stderr_slurp()
		p.close()
		return error('${mode} lock probe timed out\nstdout:\n${stdout}\nstderr:\n${stderr}')
	}
	p.wait()
	stdout := p.stdout_slurp()
	stderr := p.stderr_slurp()
	code := p.code
	p.close()
	return SourceRunResult{
		code:   code
		output: stdout + stderr
	}
}

const shared_lock_program = r'module main

import os

$if !windows {
	fn check_nested_lock() {
		shared connections := []int{}
		lock_function(shared connections)
		lock connections {
			println("unreachable")
		}
	}

	fn lock_function(shared connections []int) {
		nested_lock_function := fn [shared connections] () {
			lock connections {
				println("unreachable nested")
			}
		}
		lock connections {
			nested_lock_function()
		}
	}
}

@[heap]
struct Topic[T] {
mut:
	list List[T]
}

@[heap]
struct List[T] {
mut:
	node ?&Node[T]
}

@[heap]
struct Node[T] {
mut:
	data T
	next ?&Node[T]
}

fn Topic.new[T]() Topic[T] {
	return Topic[T]{}
}

fn (mut l List[T]) push(val T) {
	mut node := Node[T]{
		data: val
	}
	l.node = &node
}

fn (shared t Topic[T]) add(mut data T) {
	lock t {
		t.list.push(data)
	}
}

fn check_generic_heap_method() {
	shared topic := Topic.new[string]()
	mut data := "something"
	topic.add(mut data)
	println("done")
}

fn main() {
	match os.args[1] {
		"nested" {
			$if !windows {
				check_nested_lock()
			}
		}
		"generic" { check_generic_heap_method() }
		else { panic("unknown lock probe") }
	}
}
'

fn test_shared_lock_runtime() ! {
	base_dir := os.join_path(os.vtmp_dir(), 'shared_lock_runtime_${os.getpid()}')
	os.mkdir_all(base_dir)!
	defer { os.rmdir_all(base_dir) or {} }
	source_path := os.join_path(base_dir, 'main.v')
	executable_path := os.join_path(base_dir, 'program' + $if windows { '.exe' } $else { '' })
	os.write_file(source_path, shared_lock_program)!
	mut flags := []string{}
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-memory-clang', 'sanitize-address-clang-without-gc'] {
			// Share the shard's no-GC module cache for these lock probes.
			flags << ['-gc', 'none', '-glibc']
		}
	}
	// Compile before starting the watchdog for either child.
	compiled := os.exec([@VEXE, ...flags, '-o', executable_path, source_path])
	assert compiled.exit_code == 0, compiled.output

	$if !windows {
		nested := run_lock_probe(executable_path, 'nested')!
		assert nested.code != 0, 'expected nested shared lock failure, got output:\n${nested.output}'
		assert nested.output.contains('Resource deadlock avoided'), nested.output
	}
	generic := run_lock_probe(executable_path, 'generic')!
	assert generic.code == 0, generic.output
	assert generic.output.contains('done'), generic.output
}
