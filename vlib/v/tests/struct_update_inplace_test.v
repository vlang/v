import os

struct InplacePoint {
	x int
	y int
}

struct InplaceFields {
	text  string
	list  []int
	fixed [3]int
	n     int
}

struct MutBasePoint {
mut:
	x int
	y int
}

fn bump_mut_base(mut p MutBasePoint) int {
	p.y = 99
	return 1
}

fn test_field_value_mutating_target_keeps_whole_assignment_semantics() {
	mut p := MutBasePoint{ x: 1, y: 2 }
	p = MutBasePoint{ ...p, x: bump_mut_base(mut p) }
	// The whole-struct temporary discards the mutation of `p` made while
	// evaluating the field value; the in-place form must not keep it.
	assert p.x == 1
	assert p.y == 2
}

struct AliasHolder {
mut:
	p &MutBasePoint
}

fn (mut h AliasHolder) touch() int {
	h.p.y = 42
	return 5
}

fn write_through_alias(mut q MutBasePoint) int {
	q.y = 42
	return 5
}

fn test_field_value_mutating_target_through_holder_pointer() {
	mut p := MutBasePoint{ x: 1, y: 2 }
	mut h := AliasHolder{ p: &p }
	p = MutBasePoint{ ...p, x: h.touch() }
	// The call writes `p.y` through `h.p`; the whole-struct copy discards it.
	assert p.x == 5
	assert p.y == 2
}

fn test_field_value_mutating_target_through_alias() {
	mut p := MutBasePoint{ x: 1, y: 1 }
	mut q := &p
	p = MutBasePoint{ ...p, x: write_through_alias(mut q) }
	assert p.x == 5
	assert p.y == 1
}

fn record_field(mut order []string, name string) int {
	order << name
	return order.len
}

fn test_simple_field_override() {
	mut p := InplacePoint{ x: 1, y: 2 }
	p = InplacePoint{ ...p, x: 3 }
	assert p.x == 3
	assert p.y == 2
}

fn test_override_value_reads_target() {
	mut p := InplacePoint{ x: 1, y: 2 }
	p = InplacePoint{ ...p, y: p.x + 1 }
	assert p == InplacePoint{ x: 1, y: 2 }
}

fn test_later_override_reads_earlier_old_field() {
	mut p := InplacePoint{ x: 1, y: 2 }
	p = InplacePoint{ ...p, x: 10, y: p.x }
	assert p.x == 10
	assert p.y == 1
}

fn test_zero_overrides() {
	mut p := InplacePoint{ x: 4, y: 5 }
	p = InplacePoint{ ...p }
	assert p == InplacePoint{ x: 4, y: 5 }
}

fn test_override_values_evaluate_in_field_order() {
	mut order := []string{}
	mut p := InplacePoint{}
	p = InplacePoint{
		...p
		x: record_field(mut order, 'x')
		y: record_field(mut order, 'y')
	}
	assert order == ['x', 'y']
	assert p == InplacePoint{ x: 1, y: 2 }
}

fn bump_point(mut p InplacePoint) {
	p = InplacePoint{ ...p, x: p.x + 10 }
}

fn test_mut_param_target() {
	mut p := InplacePoint{ x: 1, y: 2 }
	bump_point(mut p)
	assert p == InplacePoint{ x: 11, y: 2 }
}

fn test_other_target_still_copies() {
	mut source := InplacePoint{ x: 1, y: 2 }
	mut target := InplacePoint{ x: 8, y: 9 }
	target = InplacePoint{ ...source, x: 3 }
	assert target == InplacePoint{ x: 3, y: 2 }
	assert source == InplacePoint{ x: 1, y: 2 }
}

fn test_replace_string_array_and_fixed_array_fields() {
	mut s := InplaceFields{
		text:  'old'
		list:  [1, 2]
		fixed: [1, 2, 3]!
		n:     10
	}
	old_text := s.text
	s = InplaceFields{
		...s
		text:  'new'
		list:  [3, 4, 5]
		fixed: [7, 8, 9]!
		n:     s.n + 5
	}
	assert s.text == 'new'
	assert s.list == [3, 4, 5]
	assert s.fixed == [7, 8, 9]!
	assert s.n == 15
	assert old_text == 'old'
}

fn test_later_field_reads_old_string() {
	mut s := InplaceFields{ text: 'first', n: 1 }
	s = InplaceFields{ ...s, text: 'second', list: [s.text.len] }
	assert s.text == 'second'
	assert s.list == [5]
}

fn test_struct_update_inplace_lowering_in_generated_c() {
	path := os.join_path(os.vtmp_dir(), 'struct_update_inplace_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	os.write_file(path, 'struct Point {
	x int
	y int
}

fn main() {
	mut p := Point{x: 1, y: 2}
	p = Point{...p, x: 3}
	println(p)
}
')!
	old_vflags := os.getenv_opt('VFLAGS') or { '' }
	os.unsetenv('VFLAGS')
	res := os.exec([@VEXE, '-o', '-', path])
	os.setenv('VFLAGS', old_vflags, true)
	assert res.exit_code == 0, res.output
	csrc := res.output
	lines := csrc.split_into_lines()
	assert lines.any(it.contains('p.x = ')), csrc
	// The target keeps its storage: no whole-struct temporary is copied from it.
	assert !lines.any(it.trim_space().starts_with('main__Point __assoc')), csrc
}
