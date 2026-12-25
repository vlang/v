// vtest ownership
import os

// A returned array literal owns a local or a parameter that it names: it takes the value or
// clones it, so the caller frees the array. It stores a global without a clone, and a
// resource that cannot be cloned is shared by `[r, r]`, so those arrays are not freed.
const array_literal_elements_source = "module main

import shadowing

__global shared_text = ''

struct Val {
	s string
}

struct Res {
mut:
	p &u8 = unsafe { nil }
}

fn (mut r Res) free() {
	unsafe { free(r.p) }
	r.p = unsafe { nil }
}

fn new_val(s string) Val {
	return Val{s.clone()}
}

fn local_and_fresh(name string) []Val {
	none_val := new_val('')
	return [new_val(name), none_val]
}

fn param_and_fresh(p string) []string {
	return ['a'.repeat(9), p]
}

fn local_twice(n int) []string {
	x := 'x'.repeat(n)
	return [x, x]
}

fn nested(values []string) [][]string {
	return [values]
}

fn global_alone() []string {
	return [shared_text]
}

fn global_and_fresh() []string {
	return ['a'.repeat(2), shared_text]
}

fn nested_global() [][]string {
	return [[shared_text]]
}

fn assigned_global(s string) []string {
	shared_text = s + '!'
	return [shared_text]
}

fn resource_twice() []Res {
	r := Res{
		p: unsafe { malloc(8) }
	}
	return [r, r]
}

fn C.v_prealloc_test_heap_counts(allocs &int, frees &int) int

fn live() int {
	mut a := 0
	mut f := 0
	C.v_prealloc_test_heap_counts(&a, &f)
	return a - f
}

fn check_owned() {
	text := 'text'.repeat(5)
	values := ['v'.repeat(20)]
	before := live()
	for _ in 0 .. 50 {
		vals := local_and_fresh(text)
		assert vals[0].s == text
		with_param := param_and_fresh(text)
		assert with_param[1] == text
		twice := local_twice(20)
		assert twice[0] == twice[1]
		wrapped := nested(values)
		assert wrapped[0][0] == values[0]
		shadowed_param := shadowing.param(text)
		assert shadowed_param[0] == text
		shadowed_local := shadowing.local(text)
		assert shadowed_local[0].len == 40
	}
	assert live() == before, 'a returned array literal leaks'
	assert text == 'text'.repeat(5)
	assert values[0] == 'v'.repeat(20)
}

// check_global allocates blocks of the size of the global after each call, so a freed
// global gets other contents.
fn check_global(read fn () string) {
	for i in 0 .. 3 {
		want := 'global' + i.str().repeat(24)
		shared_text = 'global' + i.str().repeat(24)
		for _ in 0 .. 3 {
			assert read() == want
			mut junk := []string{}
			for _ in 0 .. 20 {
				junk << 'z'.repeat(30)
			}
			assert shared_text == want
			assert junk.len == 20
		}
	}
}

fn main() {
	check_owned()
	check_global(fn () string {
		r := global_alone()
		return r[0].clone()
	})
	check_global(fn () string {
		r := global_and_fresh()
		return r[1].clone()
	})
	check_global(fn () string {
		r := nested_global()
		return r[0][0].clone()
	})
	for _ in 0 .. 3 {
		r := assigned_global('assigned'.repeat(3))
		assert r[0] == 'assigned'.repeat(3) + '!'
	}
	assert shared_text == 'assigned'.repeat(3) + '!'
	shadowing.set('module'.repeat(4))
	for _ in 0 .. 3 {
		r := shadowing.after_inner('q'.repeat(24))
		assert r[0] == 'module'.repeat(4)
		z := 'z'.repeat(24)
		assert shadowing.get() == 'module'.repeat(4)
		assert z.len == 24
	}
	for _ in 0 .. 3 {
		r := resource_twice()
		assert r.len == 2
	}
	println('ok')
}
"

// Dependencies may shadow a global, which is an error in the project itself.
const array_literal_shadowing_source = "module shadowing

__global mod_text = ''

pub fn set(s string) {
	mod_text = s.clone()
}

pub fn get() string {
	return mod_text
}

pub fn param(mod_text string) []string {
	return [mod_text]
}

pub fn local(s string) []string {
	mod_text := s.repeat(2)
	return [mod_text]
}

// after_inner returns the global: the local of the same name is out of scope.
pub fn after_inner(s string) []string {
	if s.len > 0 {
		mod_text := s.repeat(2)
		assert mod_text.len == 48
	}
	return [mod_text]
}
"

fn test_autofree_returned_array_literal_owns_only_what_it_clones() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_literal_elements_${os.getpid()}')
	project := os.join_path(root, 'project')
	modules := os.join_path(root, 'modules')
	os.mkdir_all(project)!
	os.mkdir_all(os.join_path(modules, 'shadowing'))!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(project, 'main.v')
	os.write_file(source, array_literal_elements_source)!
	os.write_file(os.join_path(modules, 'shadowing', 'shadowing.v'), array_literal_shadowing_source)!
	os.setenv('VMODULES', modules, true)
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache',
			'-enable-globals', '-autofree', '-gc', 'none', '-d', 'track_heap', '-d',
			'track_heap_test_stub', '-o', os.join_path(root, 'program_${jobs}'), 'run', source])
		assert out.exit_code == 0, 'VJOBS=${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
	}
}
