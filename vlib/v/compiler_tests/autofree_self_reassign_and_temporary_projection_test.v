import os

const autofree_self_reassign_call_source = r"struct Entry {
	text string
}

fn one(a Entry) Entry { return a }
fn pair(a Entry, b Entry) (Entry, Entry) { return b, a }
fn copied(a Entry) Entry { return Entry{a.text.clone()} }
fn copied_pair(a Entry, b Entry) (Entry, Entry) {
	return Entry{b.text.clone()}, Entry{a.text.clone()}
}
fn (a Entry) copied() Entry { return Entry{a.text.clone()} }

fn single() {
	for i in 0 .. 3 {
		mut a := Entry{'a'.repeat(i + 3)}
		a = one(a)
		assert a.text.len == i + 3 && a.text[0] == `a`
	}
}

fn multiple() {
	for i in 0 .. 3 {
		mut a := Entry{'a'.repeat(i + 3)}
		mut b := Entry{'b'.repeat(i + 3)}
		a, b = pair(a, b)
		assert a.text.len == i + 3 && a.text[0] == `b`
		assert b.text.len == i + 3 && b.text[0] == `a`
	}
}

fn method() {
	mut a := Entry{'method'.clone()}
	a = a.copied()
	assert a.text == 'method'
}

fn fresh_single() {
	mut a := Entry{'fresh'.clone()}
	a = copied(a)
	assert a.text == 'fresh'
}

fn fresh_multiple() {
	mut a := Entry{'left'.clone()}
	mut b := Entry{'right'.clone()}
	a, b = copied_pair(a, b)
	assert a.text == 'right' && b.text == 'left'
}

fn plain_multiple() {
	mut a := Entry{'left'.clone()}
	mut b := Entry{'right'.clone()}
	a, b = copied(b), copied(a)
	assert a.text == 'right' && b.text == 'left'
}

fn nested() {
	mut a := Entry{'nested'.clone()}
	a = copied(copied(a))
	assert a.text == 'nested'
}

// Regression for #33535: the tuple call borrows the old array-owning value.
struct Num {
	digits []u64
}

fn (a Num) halve() (Num, Num) {
	return Num{digits: [a.digits[0] / 2]}, Num{digits: [a.digits[0] % 2]}
}

fn halve(a Num) (Num, Num) {
	return Num{digits: [a.digits[0] / 2]}, Num{digits: [a.digits[0] % 2]}
}

fn array_tuple_method() {
	mut cur := Num{digits: [u64(9)]}
	mut bit := Num{digits: [u64(0)]}
	for cur.digits[0] > 0 {
		cur, bit = cur.halve()
	}
	assert cur.digits[0] == 0
	assert bit.digits[0] == 1
}

fn array_tuple_function() {
	mut cur := Num{digits: [u64(9)]}
	mut bit := Num{digits: [u64(0)]}
	for cur.digits[0] > 0 {
		cur, bit = halve(cur)
	}
	assert cur.digits[0] == 0
	assert bit.digits[0] == 1
}

struct Bag {
mut:
	values []int
}

fn (mut b Bag) free() {
	unsafe { b.values.free() }
}

fn grow(mut b Bag) Bag {
	b.values << 2
	return b
}

fn mutable_alias() {
	mut b := Bag{values: []int{cap: 8}}
	b.values << 1
	b = grow(mut b)
	assert b.values.len == 2
	assert b.values[0] == 1 && b.values[1] == 2
}

fn replace_alias(b Bag) Bag { return Bag{values: b.values.clone()} }
fn preserve_alias(b Bag) Bag { return b }

fn callback_shadow(replace_alias fn (Bag) Bag) {
	mut b := Bag{values: [1, 2]}
	b = replace_alias(b)
	assert b.values.len == 2
	assert b.values[0] == 1 && b.values[1] == 2
}

@[manualfree]
fn manual_single() {
	mut a := Entry{'left'.clone()}
	old := a
	a = copied(a)
	assert old.text == 'left' && a.text == 'left'
	unsafe {
		old.text.free()
		a.text.free()
	}
}

@[manualfree]
fn manual_multiple() {
	mut a := Entry{'left'.clone()}
	mut b := Entry{'right'.clone()}
	old_a := a
	old_b := b
	a, b = copied_pair(a, b)
	assert old_a.text == 'left' && old_b.text == 'right'
	assert a.text == 'right' && b.text == 'left'
	unsafe {
		old_a.text.free()
		old_b.text.free()
		a.text.free()
		b.text.free()
	}
}

@[manualfree]
fn manual_plain_multiple() {
	mut a := Entry{'left'.clone()}
	mut b := Entry{'right'.clone()}
	old_a := a
	old_b := b
	a, b = copied(b), copied(a)
	assert old_a.text == 'left' && old_b.text == 'right'
	assert a.text == 'right' && b.text == 'left'
	unsafe {
		old_a.text.free()
		old_b.text.free()
		a.text.free()
		b.text.free()
	}
}

fn main() {
	eprintln('BEGIN single')
	single()
	eprintln('END single')
	eprintln('BEGIN multiple')
	multiple()
	eprintln('END multiple')
	eprintln('BEGIN method')
	method()
	eprintln('END method')
	eprintln('BEGIN fresh_single')
	fresh_single()
	eprintln('END fresh_single')
	eprintln('BEGIN fresh_multiple')
	fresh_multiple()
	eprintln('END fresh_multiple')
	eprintln('BEGIN plain_multiple')
	plain_multiple()
	eprintln('END plain_multiple')
	eprintln('BEGIN nested')
	nested()
	eprintln('END nested')
	eprintln('BEGIN array_tuple_method')
	array_tuple_method()
	eprintln('END array_tuple_method')
	eprintln('BEGIN array_tuple_function')
	array_tuple_function()
	eprintln('END array_tuple_function')
	eprintln('BEGIN mutable_alias')
	mutable_alias()
	eprintln('END mutable_alias')
	eprintln('BEGIN callback_shadow')
	callback_shadow(preserve_alias)
	eprintln('END callback_shadow')
	eprintln('BEGIN manual_single')
	manual_single()
	eprintln('END manual_single')
	eprintln('BEGIN manual_multiple')
	manual_multiple()
	eprintln('END manual_multiple')
	eprintln('BEGIN manual_plain_multiple')
	manual_plain_multiple()
	eprintln('END manual_plain_multiple')
}
"

fn test_autofree_releases_values_replaced_by_calls_using_their_old_values() {
	root := os.join_path(os.vtmp_dir(), 'autofree_self_reassign_call_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_self_reassign_call_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'single':                6
			'multiple':              6
			'method':                2
			'fresh_single':          2
			'fresh_multiple':        4
			'plain_multiple':        4
			'nested':                3
			'array_tuple_method':    10
			'array_tuple_function':  10
			'mutable_alias':         2 // the old array and its copy in the result of `grow`
			'callback_shadow':       1
			'manual_single':         2
			'manual_multiple':       4
			'manual_plain_multiple': 4
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}

const autofree_temporary_projection_source = '@[has_globals]
module main

__global projection_shared string
__global projection_compared string

struct Row {
 name string
 vals []int
}
fn make_array(n int) []int { return []int{len: n, init: 7} }
fn make_row(n int) Row {
 return Row{name: "r".repeat(n), vals: make_array(n)}
}
fn (r Row) total() int { return r.name.len + r.vals.len }
fn result_row(n int) !Row { return make_row(n) }
fn option_row(n int) ?Row { return make_row(n) }
fn result_array(n int) ![]int { return make_array(n) }
fn option_array(n int) ?[]int { return make_array(n) }
struct GenericRow[T] { values []T }
fn make_generic_row[T]() GenericRow[T] {
 return GenericRow[T]{values: []T{len: 2}}
}
fn (row GenericRow[T]) size() int { return row.values.len }
fn borrow_generic_row[T](row GenericRow[T]) GenericRow[T] { return row }
fn generic_temporary() {
 assert make_generic_row[int]().values.len == 2
 assert make_generic_row[int]().size() == 2
 row := GenericRow[int]{values: [1, 2]}
 assert borrow_generic_row[int](row).values.len == 2
 assert row.values[1] == 2
}
struct GenericLabel[T] {
 value T
 text string
}
fn make_label[T](value T) GenericLabel[T] {
 return GenericLabel[T]{value: value, text: "label".clone()}
}
fn (label GenericLabel[T]) size() int { return label.text.len }
fn generic_scalar() {
 assert make_label[int](1).text.len == 5
 assert make_label[int](2).size() == 5
}
fn array_length() { assert make_array(3).len == 3 }
fn receiver() { assert make_row(3).total() == 6 }
fn nested_field() { assert make_row(3).name.len == 3 }
fn compared_field() { assert make_row(3).name == "rrr" }
struct ComparedValue { name string }
fn (value ComparedValue) clone() ComparedValue {
 return ComparedValue{name: value.name.clone()}
}
fn (value ComparedValue) == (other ComparedValue) bool {
 unsafe { projection_compared = value.name }
 return value.name == other.name
}
struct ComparedOwner { value ComparedValue }
fn (mut owner ComparedOwner) free() {
 eprintln("COMPARISON OWNER DROP")
 unsafe { owner.value.name.free() }
}
fn make_compared_owner() ComparedOwner {
 return ComparedOwner{value: ComparedValue{name: "compared".clone()}}
}
fn overloaded_comparison() {
 assert make_compared_owner().value == ComparedValue{name: "compared"}
 assert projection_compared == "compared"
}
fn string_length(value string) int { return value.len }
fn borrowed_field_argument() {
 assert string_length(make_row(3).name) == 3
 eprintln(make_row(3).name)
}
fn cloned_field_receiver() {
 name := make_row(3).name.clone()
 assert name == "rrr"
}
fn kept_string() {
 name := make_row(3).name
 assert name == "rrr"
}
fn kept_array() {
 mut values := make_row(3).vals
 values[0] = 9
 assert values.len == 3
 assert values[0] == 9
 assert values[1] == 7
}
fn kept_parenthesized_string() {
 name := ((make_row(3).name))
 assert name == "rrr"
}
fn kept_parenthesized_array() {
 mut values := ((make_row(3).vals))
 values[0] = 9
 assert values.len == 3
 assert values[0] == 9
 assert values[1] == 7
}
fn propagated_result() !int {
 return result_row(3)!.name.len + result_array(3)!.len
}
fn propagated_option() ?int {
 return option_row(3)?.vals.len + option_array(3)?.len
}
fn kept_result() !int {
 name := result_row(3)!.name
 assert name == "rrr"
 return name.len
}
fn kept_option() ?int {
 values := option_row(3)?.vals
 assert values[0] == 7
 return values.len
}
fn unwrapped() {
 assert propagated_result() or { panic(err) } == 6
 assert propagated_option() or { panic("missing") } == 6
}
fn kept_unwrapped() {
 assert kept_result() or { panic(err) } == 3
 assert kept_option() or { panic("missing") } == 3
}
fn handled() {
 assert (result_row(3) or { panic(err) }).name.len == 3
 assert (option_row(3) or { panic("missing") }).vals.len == 3
}
fn result_receiver() !int { return result_row(3)!.total() }
fn option_receiver() ?int { return option_row(3)?.total() }
fn unwrapped_receivers() {
 assert result_receiver() or { panic(err) } == 6
 assert option_receiver() or { panic("missing") } == 6
}
fn left() int { eprintln("LEFT"); return 1 }
fn right() Row { eprintln("RIGHT"); return make_row(3) }
fn combine(a int, b int) int { return a + b }
fn ordered() {
 assert combine(left(), right().name.len) == 4
 assert left() + right().total() == 7
}
fn loop_condition() {
 mut iterations := 0
 for make_row(3).name.len == 3 {
  row := make_row(3)
  assert row.name == "rrr"
  iterations++
  if iterations == 2 { break }
 }
 assert iterations == 2
 for make_row(3).name.len == 0 {
  row := make_row(3)
  assert row.name == "rrr"
  break
 }
}
fn skipped(enabled bool) {
 if enabled && right().name.len == 3 { assert false }
 if !enabled || right().total() == 6 { return }
 assert false
}
fn named() {
 row := make_row(3)
 assert row.name.len == 3
 assert row.total() == 6
 assert row.name == "rrr"
}
fn borrow(row Row) Row { return row }
fn borrowed() {
 row := make_row(3)
 assert borrow(row).name.len == 3
 assert borrow(row).total() == 6
 assert row.name == "rrr"
}
fn mixed_global_row() Row {
 return Row{name: projection_shared, vals: make_array(3)}
}
fn mixed_parameter_row(name string) Row {
 return Row{name: name, vals: make_array(3)}
}
fn row_length(row Row) int { return row.name.len }
fn mixed_global() {
 mixed_global_row()
 assert row_length(mixed_global_row()) == 6
 assert mixed_global_row().name.len == 6
 assert mixed_global_row().total() == 9
 assert projection_shared == "global"
}
fn mixed_parameter() {
 name := "local".clone()
 assert mixed_parameter_row(name).name.len == 5
 assert mixed_parameter_row(name).total() == 8
 assert name == "local"
}
fn project_callback(row Row) Row {
 return Row{name: row.name.clone(), vals: row.vals.clone()}
}
fn dynamic_callback(project_callback fn (Row) Row) {
 row := make_row(3)
 assert project_callback(row).name.len == 3
 assert project_callback(row).total() == 6
 assert row.name == "rrr"
 assert row.vals[0] == 7
}
struct NamedProbe { name string }
fn (mut probe NamedProbe) free() {
 eprintln("NAME OWNER DROP")
 unsafe { probe.name.free() }
}
fn make_named_probe() NamedProbe { return NamedProbe{name: "borrowed".clone()} }
fn (probe NamedProbe) label() string { return probe.name }
fn borrowed_method_field() {
 name := make_named_probe().label()
 assert name == "borrowed"
}
struct Probe { live bool }
fn (mut probe Probe) free() {
 assert probe.live
 eprintln("PROBE DROP")
}
fn make_probe() Probe { return Probe{live: true} }
fn (probe Probe) read() bool { return probe.live }
fn (probe Probe) read_arg(value bool) bool { return probe.live && value }
fn (probe Probe) identity() Probe { return probe }
fn probe_projection() { assert make_probe().live }
fn probe_receiver() { assert make_probe().read() }
fn make_generic_probe[T](value T) Probe { return Probe{live: true} }
fn generic_probe_temporaries() {
 assert make_generic_probe[int](1).live
 assert make_generic_probe(true).read()
}
fn result_argument(ok bool) !bool {
 if !ok { return error("argument failed") }
 return true
}
fn option_argument(ok bool) ?bool {
 if !ok { return none }
 return true
}
fn result_receiver_argument(ok bool) !bool {
 return make_probe().read_arg(result_argument(ok)!)
}
fn option_receiver_argument(ok bool) ?bool {
 return make_probe().read_arg(option_argument(ok)?)
}
fn receiver_arguments() {
 assert result_receiver_argument(true) or { panic(err) }
 assert option_receiver_argument(true) or { panic("missing") }
 result_receiver_argument(false) or { assert err.msg() == "argument failed" }
 option_receiver_argument(false) or { return }
 assert false
}
struct EncodedProbe { address uint }
fn (mut probe EncodedProbe) free() { eprintln("ADDRESS OWNER DROP") }
fn make_encoded_probe() EncodedProbe { return EncodedProbe{address: 123} }
fn encoded_field() {
 address := make_encoded_probe().address
 assert address == 123
}
@[manualfree]
fn manual() {
 assert make_probe().live
 assert make_probe().read()
}
fn returned() {
 probe := make_probe().identity()
 assert probe.live
 eprintln("RECEIVER ALIVE")
}
struct Holder { mut: probe Probe }
fn (probe Probe) retain(mut holder Holder) {
 unsafe { holder.probe = probe }
}
fn retained() {
 mut holder := Holder{}
 make_probe().retain(mut holder)
 assert holder.probe.live
 eprintln("RECEIVER ALIVE")
}
fn main() {
 projection_shared = "global".clone()
 eprintln("BEGIN generic_temporary")
 generic_temporary()
 eprintln("END generic_temporary")
 eprintln("BEGIN generic_scalar")
 generic_scalar()
 eprintln("END generic_scalar")
 eprintln("BEGIN array_length")
 array_length()
 eprintln("END array_length")
 eprintln("BEGIN receiver")
 receiver()
 eprintln("END receiver")
 eprintln("BEGIN nested_field")
 nested_field()
 eprintln("END nested_field")
 eprintln("BEGIN compared_field")
 compared_field()
 eprintln("END compared_field")
 eprintln("BEGIN overloaded_comparison")
 overloaded_comparison()
 eprintln("END overloaded_comparison")
 eprintln("BEGIN borrowed_field_argument")
 borrowed_field_argument()
 eprintln("END borrowed_field_argument")
 eprintln("BEGIN cloned_field_receiver")
 cloned_field_receiver()
 eprintln("END cloned_field_receiver")
 eprintln("BEGIN kept_string")
 kept_string()
 eprintln("END kept_string")
 eprintln("BEGIN kept_array")
 kept_array()
 eprintln("END kept_array")
 eprintln("BEGIN kept_parenthesized_string")
 kept_parenthesized_string()
 eprintln("END kept_parenthesized_string")
 eprintln("BEGIN kept_parenthesized_array")
 kept_parenthesized_array()
 eprintln("END kept_parenthesized_array")
 eprintln("BEGIN unwrapped")
 unwrapped()
 eprintln("END unwrapped")
 eprintln("BEGIN kept_unwrapped")
 kept_unwrapped()
 eprintln("END kept_unwrapped")
 eprintln("BEGIN handled")
 handled()
 eprintln("END handled")
 eprintln("BEGIN unwrapped_receivers")
 unwrapped_receivers()
 eprintln("END unwrapped_receivers")
 eprintln("BEGIN ordered")
 ordered()
 eprintln("END ordered")
 eprintln("BEGIN loop_condition")
 loop_condition()
 eprintln("END loop_condition")
 eprintln("BEGIN skipped")
 skipped(false)
 eprintln("END skipped")
 eprintln("BEGIN named")
 named()
 eprintln("END named")
 eprintln("BEGIN borrowed")
 borrowed()
 eprintln("END borrowed")
 eprintln("BEGIN mixed_global")
 mixed_global()
 eprintln("END mixed_global")
 eprintln("BEGIN mixed_parameter")
 mixed_parameter()
 eprintln("END mixed_parameter")
 eprintln("BEGIN dynamic_callback")
 dynamic_callback(borrow)
 eprintln("END dynamic_callback")
 eprintln("BEGIN borrowed_method_field")
 borrowed_method_field()
 eprintln("END borrowed_method_field")
 eprintln("BEGIN probe_projection")
 probe_projection()
 eprintln("END probe_projection")
 eprintln("BEGIN probe_receiver")
 probe_receiver()
 eprintln("END probe_receiver")
 eprintln("BEGIN generic_probe_temporaries")
 generic_probe_temporaries()
 eprintln("END generic_probe_temporaries")
 eprintln("BEGIN receiver_arguments")
 receiver_arguments()
 eprintln("END receiver_arguments")
 eprintln("BEGIN encoded_field")
 encoded_field()
 eprintln("END encoded_field")
 eprintln("BEGIN manual")
 manual()
 eprintln("END manual")
 eprintln("BEGIN returned")
 returned()
 eprintln("END returned")
 eprintln("BEGIN retained")
 retained()
 eprintln("END retained")
}
'

fn test_autofree_releases_temporary_projection_owners() {
	root := os.join_path(os.vtmp_dir(), 'autofree_temporary_projection_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_temporary_projection_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-b', 'c', '-nocache', '-autofree', '-gc',
			'none', '-d', 'trace_free', '-d', 'trace_malloc', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert !out.output.contains('double string.free() detected'), '${mode}: ${out.output}'
		for region, expected in {
			'generic_temporary':         3
			'generic_scalar':            2
			'array_length':              1
			'receiver':                  2
			'nested_field':              2
			'compared_field':            2
			'borrowed_field_argument':   4
			'cloned_field_receiver':     3
			'kept_string':               3
			'kept_array':                3
			'kept_parenthesized_string': 3
			'kept_parenthesized_array':  3
			'unwrapped':                 6
			'kept_unwrapped':            6
			'handled':                   4
			'unwrapped_receivers':       4
			'ordered':                   4
			'loop_condition':            10
			'skipped':                   0
			'named':                     2
			'borrowed':                  2
			// Each returned row owns a copy of the global string and its array.
			'mixed_global':              8
			// Each returned row owns a cloned name and its array; the caller frees its name too.
			'mixed_parameter':           5
			'dynamic_callback':          2
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
			if region == 'ordered' {
				assert trace.count('LEFT\nRIGHT\n') == 2, '${mode}: ${out.output}'
			}
			if region == 'skipped' {
				assert !trace.contains('RIGHT'), '${mode}: ${out.output}'
			}
		}
		for kind in ['string', 'array'] {
			plain := out.output.all_after('BEGIN kept_${kind}\n').all_before('END kept_${kind}\n')
			parenthesized := out.output.all_after('BEGIN kept_parenthesized_${kind}\n').all_before('END kept_parenthesized_${kind}\n')
			plain_allocations := plain.split_into_lines().filter(it.starts_with('malloc_noscan ') || it.starts_with('_v_')).len
			parenthesized_allocations := parenthesized.split_into_lines().filter(it.starts_with('malloc_noscan ') || it.starts_with('_v_')).len
			assert parenthesized_allocations == plain_allocations, '${mode} ${kind}: ${out.output}'
		}
		borrowed_field_trace := out.output.all_after('BEGIN borrowed_method_field\n').all_before('END borrowed_method_field\n')
		// label returns a checked string copy, so the temporary receiver can release its field.
		assert borrowed_field_trace.count('NAME OWNER DROP') == 1, '${mode}: ${out.output}'
		assert borrowed_field_trace.count('free ptr:') == 2, '${mode}: ${out.output}'
		encoded_field_trace := out.output.all_after('BEGIN encoded_field\n').all_before('END encoded_field\n')
		assert !encoded_field_trace.contains('ADDRESS OWNER DROP'), '${mode}: ${out.output}'
		comparison_trace := out.output.all_after('BEGIN overloaded_comparison\n').all_before('END overloaded_comparison\n')
		assert !comparison_trace.contains('COMPARISON OWNER DROP'), '${mode}: ${out.output}'
		for region, expected in {
			'probe_projection':          1
			'probe_receiver':            1
			'generic_probe_temporaries': 2
			'receiver_arguments':        4
			'manual':                    0
			'returned':                  1
			'retained':                  1
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('PROBE DROP') == expected, '${mode} ${region}: ${out.output}'
			if region in ['returned', 'retained'] {
				assert trace.contains('RECEIVER ALIVE\nPROBE DROP'), '${mode}: ${out.output}'
			}
		}
	}
}
