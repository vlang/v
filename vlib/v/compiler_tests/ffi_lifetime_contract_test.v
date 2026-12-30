import arrays.parallel
import os

struct FfiLifetimeCase {
	name     string
	batch    string
	accepted bool
	source   string
}

fn test_ffi_lifetime_contracts_in_build_and_check() {
	root := os.join_path(os.vtmp_dir(), 'ffi_lifetime_contracts_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	cases := [
		FfiLifetimeCase{
			name:     'valid_pointer_args'
			batch:    'valid_pointers'
			accepted: true
			source:   "@[nonnull: 'p']\nfn C.check_ptr(p &u8) int\nfn main() { s := 'hello'\n\tn := C.check_ptr(s.str)\n\tprintln(n) }\n"
		}
		FfiLifetimeCase{
			name:     'checked_optional'
			batch:    'valid_pointers'
			accepted: true
			source:   "@[nonnull: 'p']\nfn C.check_optional_ptr(p ?&u8) int\nfn maybe() ?&u8 {\n\treturn none\n}\nfn main() { s := 'hi'\n\tval := maybe()\n\tn := C.check_optional_ptr(val or { s.str })\n\tprintln(n) }\n"
		}
		FfiLifetimeCase{
			name:     'unknown_unannotated'
			accepted: true
			source:   'fn C.other(p &u8) int\nfn main() { m := unsafe { C.other(nil) }\n\tprintln(m) }\n'
		}
		FfiLifetimeCase{
			name:     'unannotated_program'
			accepted: true
			source:   "fn main() { println('ok') }\n"
		}
		FfiLifetimeCase{
			name:     'callstyle'
			batch:    'valid_pointers'
			accepted: true
			source:   "@[nonnull('p')]\nfn C.check_callstyle(p &u8) int\nfn main() { s := 'hi'\n\tn := C.check_callstyle(s.str)\n\tprintln(n) }\n"
		}
		FfiLifetimeCase{
			name:     'comma_list'
			batch:    'valid_pointers'
			accepted: true
			source:   "@[nonnull: 'a, b']\nfn C.two(a &u8, b &u8) int\nfn main() { s := 'hi'\n\tn := C.two(s.str, s.str)\n\tprintln(n) }\n"
		}
		FfiLifetimeCase{
			name:     'len_of_valid'
			batch:    'valid_pointers'
			accepted: true
			source:   "@[len_of: 'buf=n']\nfn C.copy_data(buf &u8, n int) int\nfn main() { println(1) }\n"
		}
		FfiLifetimeCase{
			name:     'returns_owned_valid'
			batch:    'valid_pointers'
			accepted: true
			source:   "fn my_free(p voidptr) {\n\tunsafe { C.free(p) }\n}\n@[returns_owned: 'my_free']\nfn C.my_alloc(n int) voidptr\nfn main() { println(1) }\n"
		}
		FfiLifetimeCase{
			name:     'returns_borrowed_valid'
			batch:    'valid_pointers'
			accepted: true
			source:   "@[returns_borrowed: 'p']\nfn C.get_str(p &u8) &u8\nfn main() { println(1) }\n"
		}
		FfiLifetimeCase{
			name:     'method_valid'
			batch:    'valid_pointers'
			accepted: true
			source:   "struct Buf {\n\tmut:\n\t\tn int\n}\n@[nonnull: 'p']\nfn (b &Buf) write(p &u8) int {\n\treturn 0\n}\nfn main() { mut b := Buf{}\n\ts := 'hi'\n\tprintln(b.write(s.str)) }\n"
		}
		FfiLifetimeCase{
			name:     'nil_literal'
			batch:    'invalid_calls'
			accepted: false
			source:   "@[nonnull: 'p']\nfn C.check_ptr(p &u8) int\nfn main() { val := unsafe { C.check_ptr(nil) }\n\tprintln(val) }\n"
		}
		FfiLifetimeCase{
			name:     'unsafe_nil'
			batch:    'invalid_calls'
			accepted: false
			source:   "@[nonnull: 'p']\nfn C.check_unsafe_nil(p &u8) int\nfn main() { n := C.check_unsafe_nil(unsafe { nil })\n\tprintln(n) }\n"
		}
		FfiLifetimeCase{
			name:     'unchecked_optional'
			batch:    'invalid_calls'
			accepted: false
			source:   "@[nonnull: 'p']\nfn C.check_optional_ptr(p ?&u8) int\nfn maybe() ?&u8 {\n\treturn none\n}\nfn main() { val := maybe()\n\tn := C.check_optional_ptr(val)\n\tprintln(n) }\n"
		}
		FfiLifetimeCase{
			name:     'unknown_param'
			batch:    'invalid_declarations'
			accepted: false
			source:   "@[nonnull: 'q']\nfn C.check_ptr(p &u8) int\nfn main() { println(1) }\n"
		}
		FfiLifetimeCase{
			name:     'bad_len_of'
			batch:    'invalid_declarations'
			accepted: false
			source:   "@[len_of: 'buf']\nfn C.copy_data(buf &u8, n int) int\nfn main() { println(1) }\n"
		}
		FfiLifetimeCase{
			name:     'unknown_releaser'
			batch:    'invalid_declarations'
			accepted: false
			source:   "@[returns_owned: 'C.free_value']\nfn C.my_alloc(n int) voidptr\nfn main() { println(1) }\n"
		}
		FfiLifetimeCase{
			name:     'noescape_nil'
			batch:    'valid_pointers'
			accepted: true
			source:   "@[noescape: 'p']\nfn C.use_ptr(p &u8) int\nfn main() { m := unsafe { C.use_ptr(nil) }\n\tprintln(m) }\n"
		}
		FfiLifetimeCase{
			name:     'noescape_optional'
			batch:    'valid_pointers'
			accepted: true
			source:   "@[noescape: 'p']\nfn use_optional_ptr(p ?&u8) int {\n\treturn if p == none { 0 } else { 1 }\n}\nfn main() {\n\tprintln(use_optional_ptr(none))\n\tp := ?&u8(none)\n\tprintln(use_optional_ptr(p))\n}\n"
		}
		FfiLifetimeCase{
			name:     'noescape_nonnull_nil'
			batch:    'invalid_calls'
			accepted: false
			source:   "@[noescape: 'p']\n@[nonnull: 'p']\nfn C.use_ptr(p &u8) int\nfn main() { println(unsafe { C.use_ptr(nil) }) }\n"
		}
		FfiLifetimeCase{
			name:     'noescape_unknown_param'
			batch:    'invalid_declarations'
			accepted: false
			source:   "@[noescape: 'missing']\nfn C.use_ptr(p &u8) int\nfn main() { println(1) }\n"
		}
		FfiLifetimeCase{
			name:     'closure_shadows_annotated_function'
			batch:    'valid_pointers'
			accepted: true
			source:   "@[nonnull: 'p']\nfn callback(p ?&u8) int { return 1 }\nfn main() {\n\tcallback := fn (p ?&u8) int { return if p == none { 0 } else { 1 } }\n\tprintln(callback(none))\n}\n"
		}
		FfiLifetimeCase{
			name:     'parameter_shadows_annotated_function'
			batch:    'valid_pointers'
			accepted: true
			source:   "@[nonnull: 'p']\nfn param_callback(p ?&u8) int { return 1 }\nfn invoke(param_callback fn (?&u8) int) int { return param_callback(none) }\nfn main() {\n\tprintln(invoke(fn (p ?&u8) int { return if p == none { 0 } else { 1 } }))\n}\n"
		}
		FfiLifetimeCase{
			name:     'direct_annotated_function_none'
			batch:    'invalid_calls'
			accepted: false
			source:   "@[nonnull: 'p']\nfn callback(p ?&u8) int { _ = p; return 1 }\nfn main() { println(callback(none)) }\n"
		}
		FfiLifetimeCase{
			name:     'generic_annotated_function_none'
			batch:    'invalid_calls'
			accepted: false
			source:   "@[nonnull: 'p']\nfn generic_callback[T](p ?&u8, value T) int { _ = p; _ = value; return 1 }\nfn main() { println(generic_callback[int](none, 1)) }\n"
		}
		FfiLifetimeCase{
			name:     'non_fn_target'
			batch:    'invalid_declarations'
			accepted: false
			source:   "@[nonnull: 'p']\nstruct Foo {\n\tn int\n}\nfn main() { println(1) }\n"
		}
		FfiLifetimeCase{
			name:     'unknown_capability'
			batch:    'invalid_declarations'
			accepted: false
			source:   "@[nonnull_extra: 'p']\nfn C.check_capability(p &u8) int\nfn main() { println(1) }\n"
		}
		FfiLifetimeCase{
			name:     'method_nil'
			batch:    'invalid_calls'
			accepted: false
			source:   "struct Buf {\n\tmut:\n\t\tn int\n}\n@[nonnull: 'p']\nfn (b &Buf) write(p &u8) int {\n\t_ = p\n\treturn 0\n}\nfn main() { mut b := Buf{}\n\tm := unsafe { b.write(nil) }\n\tprintln(m) }\n"
		}
	]
	// The standalone FastC parser must reject contracts it cannot check.
	fastc_source := os.join_path(root, 'fastc.v')
	os.write_file(fastc_source, "@[nonnull: 'p']\nfn handler(p &u8) int {\n\treturn 0\n}\nfn main() { s := 'hi'\n\tprintln(handler(s.str)) }\n") or {
		panic(err)
	}
	fastc_result := os.exec([@VEXE, '-b', 'fastc', '-o', os.join_path(root, 'fastc.c'), fastc_source])
	if !fastc_result.output.contains('fastc support is not compiled') {
		assert fastc_result.exit_code != 0 && fastc_result.output.contains('ffi'), fastc_result.output
	}

	// Only group compatible declarations. Keep the unannotated programs independent.
	// Custom flags may limit diagnostics or change how a directory is compiled.
	batch := os.getenv('VFLAGS').trim_space() in ['', '-gc none']
	mut groups := map[string][]FfiLifetimeCase{}
	for case in cases {
		name := if batch && case.batch != '' { case.batch } else { case.name }
		groups[name] << case
	}
	names := groups.keys()
	mut sources := []string{}
	for name in names {
		sources << write_ffi_lifetime_cases(root, name, groups[name])!
	}
	for mode in ['build', 'check'] {
		results := parallel.amap(sources, fn [mode] (source string) os.Result {
			if mode == 'check' {
				return os.exec([@VEXE, '-gc', 'none', '-check', source])
			}
			return os.exec([@VEXE, '-gc', 'none', '-o', source + '.c', source])
		}, workers: 4)
		for i, result in results {
			group := groups[names[i]]
			diagnostics := result.output.split_into_lines().filter(it.contains('@[ffi]'))
			for case in group {
				assert (result.exit_code == 0) == case.accepted, '${names[i]} ${mode}: ${result.output}'
				if !case.accepted {
					// A rejection in another file must not satisfy this case.
					assert diagnostics.any(group.len == 1 || it.contains('${case.name}.c.v:')), '${case.name} ${mode}: ${result.output}'
				}
			}
		}
	}
}

fn write_ffi_lifetime_cases(root string, name string, cases []FfiLifetimeCase) !string {
	if cases.len == 1 {
		path := os.join_path(root, '${name}.c.v')
		os.write_file(path, cases[0].source)!
		return path
	}
	dir := os.join_path(root, name)
	os.mkdir_all(dir)!
	mut calls := []string{}
	for case in cases {
		source := case.source.replace('fn main()', 'fn ${case.name}()')
		os.write_file(os.join_path(dir, '${case.name}.c.v'), 'module main\n${source}')!
		calls << '\t${case.name}()'
	}
	os.write_file(os.join_path(dir, 'main.v'), 'module main\nfn main() {\n${calls.join('\n')}\n}\n')!
	return dir
}

fn check_ffi_lifetime_modes(label string, flags []string, source string, output string) {
	build_job := spawn os.exec([@VEXE, ...flags, '-o', output, source])
	checked := os.exec([@VEXE, ...flags, '-check', source])
	built := build_job.wait()
	assert built.exit_code == 0, '${label} build: ${built.output}'
	assert checked.exit_code == 0, '${label} check: ${checked.output}'
}

fn test_ffi_lifetime_contracts_with_autofree() {
	root := os.join_path(os.vtmp_dir(), 'ffi_lifetime_autofree_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, "@[nonnull: 'p']
fn C.review_count(p &u8) int

@[nonnull: 'p']
fn handler(p &u8) int {
	return 0
}

fn main() {
	text := 'hello'
	println(C.review_count(text.str))
	s := 'hi'
	println(handler(s.str))
}
") or { panic(err) }
	check_ffi_lifetime_modes('autofree', ['-autofree'], source, os.join_path(root, 'autofree.c'))
}

fn test_ffi_lifetime_returns_owned_resolves_own_module() {
	root := os.join_path(os.vtmp_dir(), 'ffi_lifetime_owned_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'resource')) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'resource', 'resource.v'), "module resource

@[returns_owned: 'release']
pub fn acquire() voidptr {
	return unsafe { nil }
}

@[returns_owned: 'resource.release']
pub fn acquire_qualified() voidptr {
	return unsafe { nil }
}

pub fn release(p voidptr) {}
") or { panic(err) }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import resource

fn main() {
	p := resource.acquire()
	resource.release(p)
	q := resource.acquire_qualified()
	resource.release(q)
	println(1)
}
') or { panic(err) }
	check_ffi_lifetime_modes('releaser', ['-gc', 'none'], source, os.join_path(root, 'owned.c'))
}

fn test_ffi_lifetime_cannot_reuse_an_unsafe_cached_dependency() {
	root := os.join_path(os.vtmp_dir(), 'ffi_lifetime_cached_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'ffidep')) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'ffidep', 'ffidep.v'),
		"module ffidep\n@[nonnull: 'p']\npub fn C.check_ptr(p &u8) int\npub fn tag() string {\n\treturn 'ffidep'\n}\n") or {
		panic(err)
	}
	source := os.join_path(root, 'main.v')
	program := 'import ffidep\nfn main() {\n\tprintln(ffidep.tag())\n}\n'
	os.write_file(source, program) or { panic(err) }
	command := [@VEXE, '-gc', 'none', '-o', os.join_path(root, 'program.c'), source]
	warmup := os.exec(command)
	assert warmup.exit_code == 0, warmup.output
	os.write_file(source, program.replace('println(ffidep.tag())',
		'println(ffidep.tag())\n\tval := unsafe { C.check_ptr(nil) }\n\tprintln(val)')) or {
		panic(err)
	}
	for _ in 0 .. 2 {
		result := os.exec(command)
		assert result.exit_code != 0 && result.output.contains('ffi'), result.output
	}
}

fn test_c_noescape_preserves_stack_storage_only_for_borrowed_arguments() {
	root := os.join_path(os.vtmp_dir(), 'ffi_noescape_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.c.v')
	output := os.join_path(root, 'main.c')
	source := "module main
@[noescape: 'p']
fn C.borrow(p &i32)
@[noescape: 'first, last']
fn C.mixed(first &i32, other &i32, last &i32)
fn C.unknown(p &i32)
@[noescape: 'p']
@[returns_borrowed: 'p']
fn C.alias_of(p &i32) &i32

struct Owner {
mut:
	value i32
}

fn (mut o Owner) destroy() {
	C.borrow(&o.value)
}

fn (mut o Owner) retain() {
	C.unknown(&o.value)
}

fn read() !u8 { return 7 }

fn main() {
	mut wrapped := Owner{}
	wrapped.destroy()
	mut retained := Owner{}
	retained.retain()
	mut a := Owner{}
	mut b := Owner{}
	mut c := Owner{}
	C.mixed(&a.value, &b.value, &c.value)
	mut shared_owner := Owner{}
	C.mixed(&shared_owner.value, &shared_owner.value, &c.value)
	mut returned := Owner{}
	C.alias_of(&returned.value)
	assert read()! == 7
}
"
	os.write_file(path, source) or { panic(err) }
	result := os.exec([@VEXE, '-nocache', '-gc', 'none', '-o', output, path])
	assert result.exit_code == 0, result.output
	code := os.read_file(output) or { panic(err) }
	assert code.contains('Owner__destroy(&wrapped)')
	assert code.contains('Owner__retain(retained)')
	assert code.contains('mixed(&a.value, &b->value, &c.value)')
	assert code.contains('mixed(&shared_owner->value, &shared_owner->value, &c.value)')
	assert code.contains('alias_of(&returned->value)')
}
