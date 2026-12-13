import os
import v.cmdexec

const darwin_x64_guard = '#if defined(__APPLE__) && defined(__x86_64__)'

// darwin_x64_program_symbols are the SDK-renamed functions reached by the
// standalone C bindings in darwin_x64_symbols_project.
const darwin_x64_program_symbols = {
	'fdopendir': '_fdopendir$INODE64'
	'fstat':     '_fstat$INODE64'
	'lstat':     '_lstat$INODE64'
	'opendir':   '_opendir$INODE64'
	'readdir':   '_readdir$INODE64'
	'realpath':  '_realpath$DARWIN_EXTSN'
	'select':    '_select$1050'
	'stat':      '_stat$INODE64'
}

fn darwin_x64_symbols_project() !string {
	root := os.join_path(os.vtmp_dir(), 'darwin_x64_symbols_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	// Importing os brings in fd_poll.h, which lets the SDK own libc declarations.
	// Keep these bindings standalone so the test exercises V's generated prototypes.
	os.write_file(os.join_path(root, 'main.c.v'), '@[typedef]
struct C.DIR {}
struct C.dirent {}
struct C.stat {}
@[typedef]
struct C.fd_set {}
struct C.timeval {}

fn C.fdopendir(fd i32) &C.DIR
fn C.fstat(fd i32, buf &C.stat) i32
fn C.lstat(const_path &char, buf &C.stat) i32
fn C.opendir(const_path &char) &C.DIR
fn C.readdir(dir &C.DIR) &C.dirent
fn C.realpath(const_path &char, resolved &char) &char
fn C.select(nfds i32, readfds &C.fd_set, writefds &C.fd_set, exceptfds &C.fd_set, timeout &C.timeval) i32
fn C.stat(const_path &char, buf &C.stat) i32

fn main() {
	// Only compiled to objects; null arguments avoid depending on SDK struct layouts.
	C.fdopendir(-1)
	C.fstat(0, unsafe { nil })
	C.lstat(c".", unsafe { nil })
	C.opendir(c".")
	C.readdir(unsafe { nil })
	C.realpath(c".", unsafe { nil })
	C.select(0, unsafe { nil }, unsafe { nil }, unsafe { nil }, unsafe { nil })
	C.stat(c".", unsafe { nil })
}
')!
	return root
}

fn generate_darwin_x64_symbols_c(root string, target_os string) ![]string {
	c_source := os.join_path(root, '${target_os}.c')
	// MSVC cannot generate the macOS and Linux C requested by this probe.
	environment := if os.getenv('VFLAGS').contains('msvc') {
		{
			'VFLAGS': ''
		}
	} else {
		map[string]string{}
	}
	result := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-os', target_os, '-gc', 'none',
		'-o', c_source, os.join_path(root, 'main.c.v')], '', environment)
	assert result.exit_code == 0, result.output
	return os.read_lines(c_source)!
}

fn undefined_symbols(object string) []string {
	result := cmdexec.run('nm', ['-u', object])
	assert result.exit_code == 0, result.output
	return result.output.split_into_lines().map(it.trim_space())
}

fn test_macos_prototypes_link_the_x86_64_sdk_symbols() {
	root := darwin_x64_symbols_project()!
	defer { os.rmdir_all(root) or {} }
	lines := generate_darwin_x64_symbols_c(root, 'macos')!
	assert lines.all(!it.starts_with('#include') || it == '#include "${os.join_path(@VEXEROOT, 'vlib', 'builtin', 'track_heap_checks.h').replace('\\', '/')}"'), 'macOS output is expected to be headerless'
	for name, symbol in darwin_x64_program_symbols {
		label := ' __asm__("${symbol}");'
		mut idx := -1
		for i, line in lines {
			if line.ends_with(label) && line.contains(' ${name}(') {
				idx = i
				break
			}
		}
		assert idx > 0, 'no x86_64 SDK symbol for `${name}`'
		assert lines[idx - 1] == darwin_x64_guard, name
		assert lines[idx + 1] == '#else', name
		assert lines[idx + 2] == lines[idx].all_before(label) + ';', name
		assert lines[idx + 3] == '#endif', name
	}
	linux_lines := generate_darwin_x64_symbols_c(root, 'linux')!
	assert !linux_lines.any(it.contains('__asm__("_stat$INODE64")'))
	$if !macos {
		return
	}
	// Compile the same C for both macOS architectures with the SDK's compiler and
	// check what it links: Intel gets the 64-bit inode variants, arm64 the plain names.
	for arch in ['x86_64', 'arm64'] {
		object := os.join_path(root, '${arch}.o')
		build := cmdexec.run('cc', ['-arch', arch, '-w', '-c', '-o', object,
			os.join_path(root, 'macos.c')])
		assert build.exit_code == 0, build.output
		symbols := undefined_symbols(object)
		for name, symbol in darwin_x64_program_symbols {
			if arch == 'x86_64' {
				assert symbol in symbols, '${arch}: ${symbols}'
				assert '_${name}' !in symbols, '${arch}: ${symbols}'
			} else {
				assert '_${name}' in symbols, '${arch}: ${symbols}'
				assert !symbols.any(it.contains('$')), '${arch}: ${symbols}'
			}
		}
	}
}

const block_value_root = os.join_path(os.vtmp_dir(), 'line_directive_block_value_${os.getpid()}')

// The value of `unsafe { m[1] }` follows several lowered C statements without V positions.
const block_value_source = 'struct Big {
	values [64]int
}

fn read_unsafe(m map[int]Big) Big {
	value := unsafe { m[1] }
	return value
}

fn later(m map[int]Big) Big {
	value := m[1] or { Big{} }
	return value
}

fn main() {
	m := map[int]Big{}
	println(read_unsafe(m).values[0] + later(m).values[0])
}
'

fn testsuite_end() {
	os.rmdir_all(block_value_root) or {}
}

// c_line_positions maps each line of a C file to the V line that its `#line`
// directives give it, as the C preprocessor counts them (0 without a V line).
fn c_line_positions(c_source string, v_file string) []int {
	mut positions := []int{}
	mut current := 0
	for line in c_source.split_into_lines() {
		if line.starts_with('#line ') {
			fields := line.fields()
			current = if fields.len >= 3 && fields[2].trim('"').ends_with(v_file) {
				fields[1].int() - 1
			} else {
				0
			}
			positions << 0
			continue
		}
		if current > 0 {
			current++
		}
		positions << current
	}
	return positions
}

fn test_statement_expression_values_keep_their_statement_line() {
	os.mkdir_all(block_value_root)!
	source := os.join_path(block_value_root, 'block_value.v')
	output := os.join_path(block_value_root, 'block_value.c')
	os.write_file(source, block_value_source)!
	// `-race` supports Linux, macOS, FreeBSD/amd64 and NetBSD/amd64 hosts, not Windows.
	flags := $if windows { ['-g'] } $else { ['-g', '-race'] }
	for flag in flags {
		res := cmdexec.run(@VEXE, [flag, '-nocache', '-o', output, source])
		assert res.exit_code == 0, res.output
		c_source := os.read_file(output)!
		lines := c_source.split_into_lines()
		positions := c_line_positions(c_source, 'block_value.v')
		start := lines.index('main__Big read_unsafe(map m) {')
		assert start >= 0, c_source
		mut checked := 0
		for i in start + 1 .. lines.len {
			if lines[i] == '}' {
				break
			}
			if lines[i].starts_with('#') {
				continue
			}
			// The whole body of `read_unsafe` is on V lines 5 to 8.
			assert positions[i] in [5, 6, 7, 8], '${flag}: `${lines[i]}` is on V line ${positions[i]}'
			checked++
		}
		assert checked > 0
	}
}
