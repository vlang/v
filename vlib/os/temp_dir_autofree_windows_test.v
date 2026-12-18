import os

const temp_dir_autofree_source = 'import os

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_live_count() int

// live_after_calls counts the blocks of `size` bytes that 20 calls of temp_dir leave, next to their results.
fn live_after_calls(size int) int {
	C.rename_heap_watch(u64(size))
	for _ in 0 .. 20 {
		dir := os.temp_dir()
		unsafe { dir.free() }
	}
	return C.rename_heap_live_count()
}

fn main() {
	expected := os.args[1]
	if os.args[2] == \'live\' {
		// The buffer that getenv makes has room for 3 bytes per character, a copy has one.
		// With a `~` in the name, get_long_path makes a UTF-16 copy too.
		sizes := [expected.len * 3 + 1, expected.len + 1, (expected.len + 1) * 2]
		println(sizes.map(live_after_calls(it)))
		return
	}
	mut other := []string{}
	for i in 0 .. 20 {
		dir := if os.args[2] == \'temp\' { os.temp_dir() } else { os.vtmp_dir() }
		// New strings of the same size take the place of one that was freed too early.
		for _ in 0 .. 50 {
			other << \'x\'.repeat(dir.len)
		}
		if dir != expected {
			eprintln(\'call \${i}: `\${dir}` is not `\${expected}`\')
			exit(3)
		}
	}
	println(other.len)
}
'

// With `-autofree -gc none`, temp_dir freed the folder name that it returned. With and without
// autofree, it must not leave the name that it replaces allocated either.
fn test_temp_dir_owns_its_result() ! {
	check_temp_dir_build('-autofree')!
	check_temp_dir_build('')!
}

fn check_temp_dir_build(mode string) ! {
	folder := os.join_path(os.vtmp_dir(), 'temp_dir_autofree_${os.getpid()}')
	os.mkdir_all(folder)!
	// temp_dir gives long names, so the expected paths may not hold a short one.
	work := os.real_path(folder)
	defer { os.rmdir_all(work) or {} }
	source := os.join_path(work, 'probe.c.v')
	executable := os.join_path(work, 'probe.exe')
	os.write_file(source, temp_dir_autofree_source)!
	mut command := [@VEXE, '-gc', 'none', '-d', 'track_heap', '-nocache', '-o', executable]
	if mode != '' {
		command << mode
	}
	command << source
	build := os.exec(command)
	assert build.exit_code == 0, build.output

	mut env := os.environ()
	for name in ['TMPDIR', 'TEMP', 'TMP', 'VTMP'] {
		for key in env.keys() {
			if key.to_upper() == name {
				env.delete(key)
			}
		}
	}
	plain := os.join_path(work, 'a folder for temporary files')
	// Its long name can't be read, so temp_dir keeps it as it is.
	missing := os.join_path(work, 'a missing~1 folder for temporary files')
	existing := os.join_path(work, 'an existing~1 folder for temporary files')
	os.mkdir(existing)!
	user_dir := os.join_path(plain, 'v_${os.getuid()}')
	probe := TempDirProbe{executable, env, mode}
	probe.check('TMPDIR', plain, 'temp', plain, '1000')
	probe.check('TEMP', plain, 'temp', plain, '1000')
	probe.check('TMP', plain, 'temp', plain, '1000')
	probe.check('TEMP', missing, 'temp', missing, '1000')
	probe.check('TEMP', existing, 'temp', existing, '1000')
	probe.check('TEMP', plain, 'vtmp', user_dir, '1000')
	probe.check('VTMP', plain, 'vtmp', plain, '1000')
	probe.check('UNRELATED', plain, 'temp', 'C:/tmp', '1000')
	probe.check('TMPDIR', plain, 'live', plain, '[0, 0, 0]')
	// Not the missing folder: the error for it can leave blocks of a watched size.
	probe.check('TMPDIR', existing, 'live', existing, '[0, 0, 0]')
}

struct TempDirProbe {
	executable string
	env        map[string]string
	mode       string
}

// check runs the probe with the variable `name` set to `value`, and compares what it prints.
fn (probe TempDirProbe) check(name string, value string, what string, expected string, want string) {
	mut env := probe.env.clone()
	env[name] = value
	mut p := os.new_process(probe.executable)
	p.set_args([expected, what])
	p.set_environment(env)
	p.set_redirect_stdio()
	p.wait()
	output := p.stdout_slurp() + p.stderr_slurp()
	code := p.code
	p.close()
	label := '[${probe.mode}] ${what} with ${name}=${value}'
	assert code == 0, '${label}: exit code ${code}, ${output}'
	assert output.trim_space() == want, '${label}: ${output}'
}
