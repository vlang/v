import os

const cleanup_modes = [['-no-parallel'], []string{}]
const aggregate_flags = ['-no-memory-limit', '-ownership', '-cc', 'clang']

const aggregate_root = os.join_path(os.vtmp_dir(), 'ownership_aggregate_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir(aggregate_root) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(aggregate_root) or {}
}

fn run_cleanup_modes(source string, flags []string, run_args ...string) []os.Result {
	mut jobs := []thread os.Result{cap: cleanup_modes.len}
	for mode in cleanup_modes {
		name := if mode.len == 0 { 'parallel' } else { 'serial' }
		output := os.join_path(os.dir(source), name + $if windows { '.exe' } $else { '' })
		// Share the aggregate build per mode, keeping each free trace in its own process.
		command := if run_args.len > 0 && os.is_file(output) {
			[output, ...run_args]
		} else {
			[@VEXE, '-no-retry-compilation', '-nocache', '-gc', 'none', '-d', 'trace_free', ...flags,
				...mode, '-o', output, 'run', source, ...run_args]
		}
		jobs << spawn os.exec(command)
	}
	return jobs.wait()
}

const autofree_map_result_source = "struct Person {
	name string
}

fn same(s string) string {
	return s
}

fn names(nums []int) int {
	strs := nums.map(it.str())
	return strs.len
}

fn make_names(nums []int) []string {
	return nums.map(it.str())
}

fn returned(nums []int) {
	strs := make_names(nums)
	assert strs.len == 3 && strs[0] == '1' && strs[2] == '3'
}

fn interpolated(nums []int) {
	strs := nums.map('n\${it}')
	assert strs[2] == 'n3'
}

fn borrowed(words []string) {
	copies := words.map(it)
	assert copies[0] == 'ab' && copies[1] == 'cd'
}

fn passthrough(words []string) {
	copies := words.map(same(it))
	assert copies[0] == 'ab' && copies[1] == 'cd'
}

fn fields(people []Person) {
	got := people.map(it.name)
	assert got[0] == 'ann' && got[1] == 'bob'
}

fn captured(nums []int, word string) {
	got := nums.map(word)
	assert got.len == 3 && got[2] == 'w'
}

fn interpolated_borrow(nums []int, word string) {
	got := nums.map('\${word}')
	assert got.len == 3 && got[0] == 'borrowed' && got[2] == 'borrowed'
}

fn mapped_bytes(words []string) {
	got := words.map(it.bytes())
	assert got.len == 2
	assert got[0].len == 2 && got[0][0] == 97 && got[1][1] == 100
}

fn lengths(nums []int) int {
	sizes := nums.map(it.str()).map(it.len)
	return sizes.len
}

fn main() {
	nums := [1, 2, 3]
	eprintln('BEGIN names')
	n := names(nums)
	eprintln('END names')
	assert n == 3
	eprintln('BEGIN returned')
	returned(nums)
	eprintln('END returned')
	eprintln('BEGIN interpolated')
	interpolated(nums)
	eprintln('END interpolated')
	words := ['ab'.clone(), 'cd'.clone()]
	eprintln('BEGIN borrowed')
	borrowed(words)
	eprintln('END borrowed')
	eprintln('BEGIN passthrough')
	passthrough(words)
	eprintln('END passthrough')
	eprintln('BEGIN mapped_bytes')
	mapped_bytes(words)
	eprintln('END mapped_bytes')
	people := [Person{'ann'.clone()}, Person{'bob'.clone()}]
	eprintln('BEGIN fields')
	fields(people)
	eprintln('END fields')
	word := 'w'.repeat(1)
	eprintln('BEGIN captured')
	captured(nums, word)
	eprintln('END captured')
	shared_word := 'borrowed'.clone()
	eprintln('BEGIN interpolated_borrow')
	interpolated_borrow(nums, shared_word)
	eprintln('END interpolated_borrow')
	assert shared_word == 'borrowed'
	eprintln('BEGIN lengths')
	l := lengths(nums)
	eprintln('END lengths')
	assert l == 3
	assert words[0] == 'ab' && words[1] == 'cd'
	assert people[1].name == 'bob'
	assert word == 'w'
}
"

const autofree_allocation_prefixes = ['_v_malloc ', 'malloc_noscan ', 'malloc_uncollectable ',
	'vcalloc ', 'vcalloc_noscan ']

fn autofree_map_allocations(trace string) int {
	mut count := 0
	for line in trace.split_into_lines() {
		for prefix in autofree_allocation_prefixes {
			if line.starts_with(prefix) {
				count++
				break
			}
		}
	}
	return count
}

// A fresh mapped value is pushed without a clone, a borrowed one is cloned, and
// the result is released with its elements, so every region frees what it allocates.
fn test_autofree_releases_map_results_and_fresh_mapped_values() {
	root := os.join_path(os.vtmp_dir(), 'autofree_map_result_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_map_result_source)!
	for i, out in run_cleanup_modes(source, ['-autofree', '-d', 'trace_malloc']) {
		mode := cleanup_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'names':               4
			'returned':            4
			'interpolated':        4
			'borrowed':            3
			'passthrough':         3
			'mapped_bytes':        3
			'fields':              3
			'captured':            4
			'interpolated_borrow': 4
			'lengths':             5
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
			assert autofree_map_allocations(trace) == expected, '${mode} ${region}: ${out.output}'
		}
	}
}

fn run_aggregate_modes(name string) ![]os.Result {
	source := os.join_path(aggregate_root, 'main.v')
	if !os.is_file(source) {
		os.write_file(source, ownership_aggregate_scope_drop_source + '\n' +
			ownership_aggregate_escape_source + "
fn main() {
	match arguments()[1] {
		'scope_drop' { check_scope_drop() }
		'escapes' { check_escapes() }
		else { panic('unknown aggregate case') }
	}
}
")!
	}
	return run_cleanup_modes(source, aggregate_flags, name)
}

// Strict ownership releases owning struct and array locals at scope exit, except for
// fields that were moved out before (issue #33009).
fn test_ownership_owning_struct_and_array_locals_are_dropped_once() {
	for i, out in run_aggregate_modes('scope_drop')! {
		mode := cleanup_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			// Three iterations, two owned fields each.
			'struct':            6
			// `consume` releases the moved field; the scope releases only the other one.
			'field_move':        2
			'nested_field_move': 4
			// A struct moved to another local is released once, by its new owner.
			'whole_move':        2
			// A field passed on is never released by the scope, so neither the moved value nor
			// its replacement is freed twice; the replacement is left to leak.
			'reassign':          2
			// Two elements and the array buffer.
			'array':             3
			// An array whose element is used as a value is not released by the scope.
			'element_move':      1
			'loop_exit':         4
			'returns':           6
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}

const ownership_aggregate_scope_drop_source = "struct Box {
mut:
	name  string
	label string
}

struct Outer {
	id    int
	inner Box
	tags  []string
}

fn consume(value string) int {
	return value.len
}

fn returned_field() string {
	b := Box{
		name:  'abc'.to_owned()
		label: 'def'.to_owned()
	}
	return b.name
}

fn early_return(flag bool) int {
	b := Box{
		name:  'abc'.to_owned()
		label: 'def'.to_owned()
	}
	if flag {
		return b.name.len
	}
	return b.label.len
}

fn check_scope_drop() {
	eprintln('BEGIN struct')
	for _ in 0 .. 3 {
		b := Box{
			name:  'abc'.to_owned()
			label: 'def'.to_owned()
		}
		assert b.name.len == 3
	}
	eprintln('END struct')
	eprintln('BEGIN field_move')
	{
		b := Box{
			name:  'abc'.to_owned()
			label: 'def'.to_owned()
		}
		assert consume(b.name) == 3
	}
	eprintln('END field_move')
	eprintln('BEGIN nested_field_move')
	{
		o := Outer{
			id:    1
			inner: Box{
				name:  'abc'.to_owned()
				label: 'def'.to_owned()
			}
			tags:  ['x'.to_owned()]
		}
		assert consume(o.inner.name) == 3
	}
	eprintln('END nested_field_move')
	eprintln('BEGIN whole_move')
	{
		b := Box{
			name:  'abc'.to_owned()
			label: 'def'.to_owned()
		}
		moved := b
		assert moved.name.len == 3
	}
	eprintln('END whole_move')
	eprintln('BEGIN reassign')
	{
		mut b := Box{
			name:  'abc'.to_owned()
			label: 'def'.to_owned()
		}
		assert consume(b.name) == 3
		b.name = 'ghi'.to_owned()
		assert b.name.len == 3
	}
	eprintln('END reassign')
	eprintln('BEGIN array')
	{
		arr := ['x'.to_owned(), 'y'.to_owned()]
		assert arr.len == 2
	}
	eprintln('END array')
	eprintln('BEGIN element_move')
	{
		arr := ['x'.to_owned(), 'y'.to_owned()]
		assert consume(arr[0]) == 1
	}
	eprintln('END element_move')
	eprintln('BEGIN loop_exit')
	for i in 0 .. 3 {
		b := Box{
			name:  'abc'.to_owned()
			label: 'def'.to_owned()
		}
		if i == 0 {
			continue
		}
		if i == 1 {
			break
		}
		assert b.name.len == 3
	}
	eprintln('END loop_exit')
	eprintln('BEGIN returns')
	{
		name := returned_field()
		assert name == 'abc'
		assert early_return(true) == 3
		assert early_return(false) == 3
	}
	eprintln('END returns')
}
"

// A field or element used as a value leaves the local even where no move is recorded
// (branches, `or` blocks, array fields, struct literals, stored addresses). The scope exit
// must not release it; each region counts only the frees inside the called function.
fn test_ownership_escaped_projections_are_not_dropped() {
	for i, out in run_aggregate_modes('escapes')! {
		mode := cleanup_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			// `new_box` owns name, label, two tags plus the tags buffer, and two fixed elements.
			'array_field_return':  4
			'array_field_local':   4
			'array_field_literal': 4
			'fixed_field_return':  5
			'multi_return':        3
			'branch_returns':      5
			'if_value':            5
			'match_value':         5
			'or_return':           6
			'push_branches':       5
			'store_field':         4
			// `'${b.name}'` is `b.name` itself, and `rfill` copies even a long-enough receiver.
			'sole_interpolation':  6
			'receiver_fill':       7
			// The stored address keeps the field and the heap-promoted local alive.
			'store_address':       6
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}

const ownership_aggregate_escape_source = "struct EscapeBox {
	name  string
	label string
	tags  []string
	fixed [2]string
}

struct Holder {
mut:
	tags []string
	p    &string = unsafe { nil }
}

fn new_box() EscapeBox {
	return EscapeBox{
		name:  'abc'.to_owned()
		label: 'def'.to_owned()
		tags:  ['x'.to_owned(), 'y'.to_owned()]
		fixed: ['f'.to_owned(), 'g'.to_owned()]!
	}
}

fn maybe(ok bool) ?string {
	if ok {
		return 'v'.to_owned()
	}
	return none
}

fn returned_array_field() []string {
	b := new_box()
	return b.tags
}

fn array_field_local() []string {
	b := new_box()
	t := b.tags
	return t
}

fn array_field_literal() Holder {
	b := new_box()
	return Holder{
		tags: b.tags
	}
}

fn returned_fixed_field() [2]string {
	b := new_box()
	return b.fixed
}

fn multi_return() (string, []string) {
	b := new_box()
	return b.label, b.tags
}

fn branch_returns(first bool) string {
	b := new_box()
	if first {
		return b.name
	} else {
		return b.label
	}
}

fn if_value(first bool) string {
	b := new_box()
	s := if first { b.name } else { b.label }
	return s
}

fn match_value(n int) string {
	b := new_box()
	s := match n {
		1 { b.name }
		else { b.label }
	}
	return s
}

fn or_return(ok bool) string {
	b := new_box()
	x := maybe(ok) or { return b.label }
	return x + b.name
}

fn push_branches(first bool) []string {
	mut out := []string{}
	b := new_box()
	if first {
		out << b.name
	} else {
		out << b.label
	}
	return out
}

fn store_field(mut h Holder) {
	b := new_box()
	h.tags = b.tags
}

fn sole_interpolation() string {
	b := new_box()
	s := '\${b.name}'
	return s
}

fn receiver_fill() string {
	b := new_box()
	return b.label.rfill(`-`, 2)
}

// Builtin methods that would return their receiver unchanged return a copy instead.
fn fill_copies() {
	text := 'def'.to_owned()
	right := text.rfill(`-`, 2)
	left := text.lfill(`-`, 2)
	one := 'x'.to_owned()
	single := one.snake_to_camel()
	assert unsafe { right.str != text.str && left.str != text.str && single.str != one.str }
	assert right == 'def' && left == 'def' && single == 'x'
}

fn store_address(mut h Holder) {
	b := new_box()
	h.p = &b.name
}

fn check_escapes() {
	{
		eprintln('BEGIN array_field_return')
		t := returned_array_field()
		eprintln('END array_field_return')
		assert t == ['x', 'y']
	}
	{
		eprintln('BEGIN array_field_local')
		t := array_field_local()
		eprintln('END array_field_local')
		assert t == ['x', 'y']
	}
	{
		eprintln('BEGIN array_field_literal')
		h := array_field_literal()
		eprintln('END array_field_literal')
		assert h.tags == ['x', 'y']
	}
	{
		eprintln('BEGIN fixed_field_return')
		f := returned_fixed_field()
		eprintln('END fixed_field_return')
		assert f[1] == 'g'
	}
	{
		eprintln('BEGIN multi_return')
		l, t := multi_return()
		eprintln('END multi_return')
		assert l == 'def' && t == ['x', 'y']
	}
	{
		eprintln('BEGIN branch_returns')
		s := branch_returns(false)
		eprintln('END branch_returns')
		assert s == 'def'
	}
	{
		eprintln('BEGIN if_value')
		s := if_value(true)
		eprintln('END if_value')
		assert s == 'abc'
	}
	{
		eprintln('BEGIN match_value')
		s := match_value(2)
		eprintln('END match_value')
		assert s == 'def'
	}
	{
		eprintln('BEGIN or_return')
		s := or_return(false)
		eprintln('END or_return')
		assert s == 'def'
	}
	{
		eprintln('BEGIN push_branches')
		out := push_branches(true)
		eprintln('END push_branches')
		assert out == ['abc']
	}
	{
		mut h := Holder{}
		eprintln('BEGIN store_field')
		store_field(mut h)
		eprintln('END store_field')
		assert h.tags == ['x', 'y']
	}
	{
		eprintln('BEGIN sole_interpolation')
		s := sole_interpolation()
		eprintln('END sole_interpolation')
		assert s == 'abc'
	}
	{
		eprintln('BEGIN receiver_fill')
		s := receiver_fill()
		eprintln('END receiver_fill')
		assert s == 'def'
	}
	fill_copies()
	{
		mut h := Holder{}
		eprintln('BEGIN store_address')
		store_address(mut h)
		eprintln('END store_address')
		assert *h.p == 'abc'
	}
}
"
