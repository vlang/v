import os
import v.cmdexec

const empty_embed_zero_init_source = 'struct Empty {}

struct S {
	Empty
	x     int
	codes [3]int
}

struct W {
	S
	y int
}

struct DetailError {
	Error
	codes [3]int
}

fn f() ! {
	return DetailError{
		codes: [1, 2, 3]!
	}
}

fn mk() &S {
	return &S{
		codes: [4, 5, 6]!
	}
}

fn main() {
	s := S{}
	t := S{
		x:     2
		codes: [7, 8, 9]!
	}
	w := W{}
	fixed := [2]S{}
	f() or {
		if err is DetailError {
			println(err.codes[1])
		}
	}
	println("\${s.x} \${t.codes[1]} \${w.y} \${fixed[1].x} \${mk().codes[2]}")
}
'

// A struct whose first member is an empty struct (like an embedded `Error`) has
// no scalar for `(T){0}` to initialize, which clang rejects. Its zero values use
// an empty initializer instead.
fn test_struct_with_leading_empty_member_compiles_with_gcc_and_clang() {
	test_dir := os.join_path(os.vtmp_dir(), 'compiler_empty_embed_zero_init_${os.getpid()}')
	os.mkdir_all(test_dir)!
	defer {
		os.rmdir_all(test_dir) or {}
	}
	source := os.join_path(test_dir, 'main.v')
	os.write_file(source, empty_embed_zero_init_source)!
	mut names := []string{}
	mut builds := []thread os.Result{}
	for name in ['gcc', 'clang'] {
		compiler := os.find_abs_path_of_executable(name) or { continue }
		binary := os.join_path(test_dir, name)
		names << name
		builds << spawn cmdexec.run(@VEXE, ['-nocache', '-gc', 'none', '-cc', compiler, '-o', binary,
			source])
	}
	for i, compiled in builds.wait() {
		name := names[i]
		assert compiled.exit_code == 0, '${name}: ${compiled.output}'
		executed := cmdexec.run(os.join_path(test_dir, name), [])
		assert executed.exit_code == 0, executed.output
		assert executed.output == '2\n0 8 0 0 6\n', executed.output
	}
}

// The C++ and MSVC outputs are checked as text, so this runs without either
// compiler installed. In both, the members left out of an initializer are
// zero-initialized.
fn test_struct_with_leading_empty_member_cpp_and_msvc_output() {
	test_dir := os.join_path(os.vtmp_dir(), 'compiler_empty_embed_zero_init_out_${os.getpid()}')
	os.mkdir_all(test_dir)!
	defer {
		os.rmdir_all(test_dir) or {}
	}
	source := os.join_path(test_dir, 'main.v')
	os.write_file(source, empty_embed_zero_init_source)!

	cpp_c := os.join_path(test_dir, 'cpp.c')
	cpp_job := spawn cmdexec.run(@VEXE, ['-nocache', '-gc', 'none', '-cc', 'g++', '-o', cpp_c,
		source])
	msvc_c := os.join_path(test_dir, 'msvc.c')
	msvc := cmdexec.run(@VEXE, ['-nocache', '-gc', 'none', '-os', 'windows', '-cc', 'msvc', '-o',
		msvc_c, source])
	cpp := cpp_job.wait()

	// C++ output keeps the empty initializer, which value-initializes every member.
	assert cpp.exit_code == 0, cpp.output
	cpp_out := os.read_file(cpp_c)!
	for want in ['main__S s = (main__S){};', 'main__W w = (main__W){};',
		'(main__S[2]){(main__S){}, (main__S){}}', '= (main__DetailError){};', '= (main__S){.x = 2};'] {
		assert cpp_out.contains(want), 'C++ output is missing `${want}`'
	}
	for unwanted in ['(main__S){0}', '(main__W){0}', '(main__DetailError){0}'] {
		assert !cpp_out.contains(unwanted), 'C++ output has `${unwanted}`'
	}

	// MSVC pads empty structs (E_STRUCT_DECL), so the leading slot is a real
	// byte: the MSVC compatibility pass turns `{}` into `{0}`, which sets the
	// pad and zero-initializes the remaining fields.
	assert msvc.exit_code == 0, msvc.output
	msvc_out := os.read_file(msvc_c)!
	assert msvc_out.contains('#if defined(__TINYC__) || defined(_MSC_VER)\n#define E_STRUCT_DECL unsigned char _dummy_pad'), 'MSVC output does not pad empty structs'
	for want in ['main__S s = (main__S){0};', 'main__W w = (main__W){0};',
		'(main__S[2]){(main__S){0}, (main__S){0}}', '= (main__DetailError){0};', '= (main__S){.x = 2};'] {
		assert msvc_out.contains(want), 'MSVC output is missing `${want}`'
	}
	for unwanted in ['(main__S){}', '(main__W){}', '(main__DetailError){}'] {
		assert !msvc_out.contains(unwanted), 'MSVC output has `${unwanted}`'
	}
}

// Opaque C types and interfaces lack V fields but still have C storage.
fn test_zero_init_distinguishes_opaque_and_zero_length_members() {
	dir := os.join_path(os.vtmp_dir(), 'compiler_opaque_zero_init_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.c.v')
	os.write_file(source, 'struct C.Opaque {}
struct Holder {
	value C.Opaque
}
struct Zero {
	items [0]int
	count int
}
interface Decoder {
	decode() int
}
fn main() {
	h := Holder{}
	z := Zero{}
	mut decoders := map[string]Decoder{}
	d := decoders["x"]
	println(d.decode() + z.count)
	_ = h
}
')!
	out := os.join_path(dir, 'main.c')
	res := cmdexec.run(@VEXE, ['-nocache', '-gc', 'none', '-cc', 'clang', '-o', out, source])
	assert res.exit_code == 0, res.output
	code := os.read_file(out)!
	assert code.contains('(main__Holder){0}')
	assert code.contains('(Decoder){0}')
	assert code.contains('(main__Zero){}')
}
