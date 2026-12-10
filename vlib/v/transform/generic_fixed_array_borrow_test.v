module transform

import os
import v.parser
import v.pref
import v.types

const generic_fixed_array_borrow_source = 'module main
struct Item { value int }
struct Box[T] { mut: buf [8]T count int }
fn (mut b Box[T]) push(value T) { b.buf[0] = value b.count++ }
fn (mut b Box[T]) add(value T) { b.buf[0] += value }
fn (mut b Box[T]) view(value T) []T { b.buf[0] = value return b.buf[..] }
fn (mut b Box[T]) first(value T) &T { b.buf[0] = value return &b.buf[0] }
fn (mut b Box[T]) retain(value T, mut output []T) { b.buf[0] = value output = b.buf[..] }
fn exercise() { mut b := Box[Item]{} b.push(Item{value: 7}) assert b.count == 1 }
fn escaping() []Item { mut b := Box[Item]{} return b.view(Item{value: 9}) }
fn main() { exercise() view := escaping() assert view[0].value == 9 }
'

fn test_generic_fixed_array_mut_receiver_borrows() {
	path := os.join_path(os.vtmp_dir(), 'generic_fixed_array_borrow_${os.getpid()}.v')
	os.write_file(path, generic_fixed_array_borrow_source)!
	defer { os.rm(path) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.skip_generics = true
	t.cur_module = 'main'
	t.cur_file = path
	t.transformed_fns = []bool{len: a.nodes.len}
	t.prepare()
	mut checked := 0
	for i, node in a.nodes {
		if node.kind != .fn_decl || !node.value.starts_with('Box[T].') { continue }
		summary := t.fixed_array_borrow_params[i] or { []bool{} }
		if node.value.ends_with('.push') {
			assert summary.len == 2 && summary[0], '${node.value}: ${summary}'
		} else {
			assert summary.len == 0 || !summary[0], '${node.value}: ${summary}'
		}
		checked++
	}
	assert checked == 5
}

fn test_generic_fixed_array_mut_receiver_storage() {
	root := os.join_path(os.vtmp_dir(), 'generic_fixed_array_storage_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	generated := os.join_path(root, 'main.c')
	os.write_file(source, generic_fixed_array_borrow_source)!
	compiled := os.exec([@VEXE, '-no-retry-compilation', '-gc', 'none', '-o', generated, source])
	assert compiled.exit_code == 0, compiled.output
	code := os.read_file(generated)!
	assert code.contains('void exercise(void) {')
	exercise := code.all_after_last('void exercise(void) {').all_before('\n}')
	assert !exercise.contains('memdup('), exercise
	assert code.contains(' escaping(void) {')
	escaping := code.all_after_last(' escaping(void) {').all_before('\n}')
	assert escaping.contains('memdup('), escaping
	ran := os.exec([@VEXE, '-no-retry-compilation', '-gc', 'none', 'run', source])
	assert ran.exit_code == 0, ran.output
}
