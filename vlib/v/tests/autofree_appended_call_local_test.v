import os

// With -autofree, a function that appended a local set from a call
// (`x := f()` or `a, b := f()`) to a local array and returned the array was not
// recorded as returning a fresh array, so the caller never freed it. The append
// clones the local (or moves it out of it), so the array owns its elements.
const autofree_appended_call_local_source = "struct Obj {
	key []u8
}

struct Page {
	data []u8
}

fn parse(data []u8) (int, Obj) {
	return 1, Obj{data[..1].clone()}
}

fn parse_one(data []u8) Obj {
	return Obj{data[..1].clone()}
}

// objects appends a local set from a multi-return call.
fn (p Page) objects() []Obj {
	mut objects := []Obj{}
	mut n := 0
	for n < p.data.len {
		m, object := parse(p.data[n..])
		objects << object
		n += m
	}
	return objects
}

// keys appends a local set from a call.
fn (p Page) keys() []Obj {
	mut keys := []Obj{}
	for n in 0 .. p.data.len {
		key := parse_one(p.data[n..])
		keys << key
	}
	return keys
}

fn sum(objects []Obj) int {
	mut total := 0
	for o in objects {
		total += o.key[0]
	}
	return total
}

fn count_objects(p Page) int {
	objects := p.objects()
	return sum(objects)
}

fn count_keys(p Page) int {
	keys := p.keys()
	return sum(keys)
}

fn main() {
	p := Page{[u8(1), 2, 3]}
	mut total := 0
	eprintln('BEGIN multi')
	for _ in 0 .. 3 {
		total += count_objects(p)
	}
	eprintln('END multi')
	eprintln('BEGIN single')
	for _ in 0 .. 3 {
		total += count_keys(p)
	}
	eprintln('END single')
	println(total)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_appended_call_local() {
	root := os.join_path(os.vtmp_dir(), 'autofree_appended_call_local_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_appended_call_local_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['multi', 'single'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

// An append shares the storage of an element that the default clone cannot copy: an
// interface, or a struct with a custom `free()` and no `clone()`. When the local is also
// stored elsewhere, or appended twice, the caller must not free the returned array. The
// callers come before the functions they call, so the prescan decides.
const autofree_appended_shared_local_source = "struct Holder {
mut:
	toks   []Tok
	shapes []Shape
	res    []Res
}

fn main() {
	mut h := Holder{}
	mut total := 0
	for _ in 0 .. 3 {
		total += use_append_then_store(mut h)
		total += use_store_then_append(mut h)
		total += use_append_twice()
		total += use_multi_return(mut h)
		total += use_interface(mut h)
		total += use_custom_free(mut h)
	}
	println(total)
	mut kept := []string{}
	for t in h.toks {
		kept << '\${t.lit}\${t.c[0].name}'
	}
	for s in h.shapes {
		kept << '\${s.name}'
	}
	for r in h.res {
		kept << '\${r.name}'
	}
	println(kept.join(' '))
}

fn use_append_then_store(mut h Holder) int {
	v := append_then_store(mut h)
	return tok_len(v)
}

fn use_store_then_append(mut h Holder) int {
	v := store_then_append(mut h)
	return tok_len(v)
}

fn use_append_twice() int {
	v := append_twice()
	return tok_len(v)
}

fn use_multi_return(mut h Holder) int {
	v := append_multi_return(mut h)
	return tok_len(v)
}

fn use_interface(mut h Holder) int {
	v := append_interface(mut h)
	return v[0].name.len + v[1].area()
}

fn use_custom_free(mut h Holder) int {
	v := append_custom_free(mut h)
	return v[0].name.len + v[1].name.len
}

interface Shape {
	name string
	area() int
}

struct Sq {
	name string
	tags []string
}

fn (s Sq) area() int {
	return s.tags[0].len
}

struct Tok {
	lit string
	c   []Shape
}

struct Res {
	name string
	id   &int
}

fn (mut r Res) free() {
	unsafe { r.name.free() }
}

fn tok_len(toks []Tok) int {
	mut n := 0
	for t in toks {
		n += t.lit.len + t.c[0].name.len + t.c[0].area()
	}
	return n
}

fn new_shape(i int) Shape {
	return Sq{'s\${i}', ['t\${i}']}
}

fn new_tok(i int) Tok {
	return Tok{'k\${i}', [new_shape(i)]}
}

fn new_tok_pair(i int) (int, Tok) {
	return i, Tok{'m\${i}', [new_shape(i)]}
}

fn new_res(i int) Res {
	return Res{'r\${i}', unsafe { nil }}
}

fn append_then_store(mut h Holder) []Tok {
	mut l := []Tok{}
	for i in 0 .. 2 {
		t := new_tok(i)
		l << t
		h.toks << t
	}
	return l
}

fn store_then_append(mut h Holder) []Tok {
	mut l := []Tok{}
	for i in 2 .. 4 {
		t := new_tok(i)
		h.toks << t
		l << t
	}
	return l
}

fn append_twice() []Tok {
	mut l := []Tok{}
	for i in 0 .. 2 {
		t := new_tok(i)
		l << t
		l << t
	}
	return l
}

fn append_multi_return(mut h Holder) []Tok {
	mut l := []Tok{}
	for i in 0 .. 2 {
		_, t := new_tok_pair(i)
		l << t
		h.toks << t
	}
	return l
}

fn append_interface(mut h Holder) []Shape {
	mut l := []Shape{}
	for i in 4 .. 6 {
		s := new_shape(i)
		l << s
		h.shapes << s
	}
	return l
}

fn append_custom_free(mut h Holder) []Res {
	mut l := []Res{}
	for i in 0 .. 2 {
		r := new_res(i)
		l << r
		h.res << r
	}
	return l
}
"

// sanitizer_works reports whether this machine can build and run a program with the address
// sanitizer of clang.
fn sanitizer_works(root string) bool {
	clang := os.find_abs_path_of_executable('clang') or { return false }
	source := os.join_path(root, 'probe.c')
	exe := os.join_path(root, 'probe.exe')
	os.write_file(source, 'int main(void) { return 0; }\n') or { return false }
	return os.exec([clang, '-fsanitize=address', '-o', exe, source]).exit_code == 0
		&& os.exec([exe]).exit_code == 0
}

fn test_autofree_appended_call_local_with_shared_storage() {
	root := os.join_path(os.vtmp_dir(), 'autofree_appended_shared_local_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_appended_shared_local_source) or { panic(err) }
	mut toks := []string{}
	mut shapes := []string{}
	mut res := []string{}
	for _ in 0 .. 3 {
		toks << ['k0s0', 'k1s1', 'k2s2', 'k3s3', 'm0s0', 'm1s1']
		shapes << ['s4', 's5']
		res << ['r0', 'r1']
	}
	// Per pass: 10 tokens of 6 bytes, 4 bytes from the shapes and 4 from the structs.
	expected := ['204', '${toks.join(' ')} ${shapes.join(' ')} ${res.join(' ')}']
	mut sanitizers := [[]string{}]
	if sanitizer_works(root) {
		sanitizers << ['-cc', 'clang', '-cflags', '-fsanitize=address']
	} else {
		eprintln('skipping the address sanitizer build')
	}
	os.setenv('ASAN_OPTIONS', 'detect_leaks=0', true)
	exe := os.join_path(root, 'main.exe')
	for flags in sanitizers {
		mut args := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none']
		args << flags
		args << ['-o', exe, source]
		build := os.exec(args)
		assert build.exit_code == 0, build.output
		run := os.exec([exe])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines() == expected, run.output
	}
}
