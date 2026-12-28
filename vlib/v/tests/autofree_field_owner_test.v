import os

// Each value that an assignment to `Slot.text` replaces is freed, also when a program passes
// other values of the type `Val` around.
const autofree_field_owner_source = "struct Val {
mut:
	s string
	n int
}

fn (v Val) clone() Val {
	return Val{v.s.clone(), v.n}
}

fn (mut v Val) free() {
	unsafe { v.s.free() }
}

fn new_val(c string, n int) Val {
	return Val{c.repeat(n), n}
}

@[heap]
struct Slot {
mut:
	text Val
	refs int
}

struct Let {
	slot &Slot
}

struct Other {
	id int
}

type Data = Let | Other

enum Kind {
	small
	large
}

// A loop in a manualfree function shares the elements of the array, so the assignment to a field
// of the type Val needs a proof for the field.
@[manualfree]
fn sizes(items []Val) int {
	mut n := 0
	for item in items {
		n += item.n
	}
	return n
}

fn set(d Data, n int) int {
	mut slot := (d as Let).slot
	slot.text = new_val('b', n)
	return slot.text.s.len
}

fn read(d Data) Val {
	return (d as Let).slot.text
}

fn checked(d Data) ?int {
	if (d as Let).slot.text.n > 4 {
		return none
	}
	return (d as Let).slot.text.s.len
}

// The field gets a value while the call runs, and then its previous value again.
fn with_value(d Data, n int) ?int {
	mut slot := (d as Let).slot
	value := new_val('v', n)
	previous := slot.text
	slot.text = value
	result := checked(d) or {
		slot.text = previous
		return none
	}
	slot.text = previous
	return result + value.n
}

// \$for bodies and generic functions are templates.
fn kinds() int {
	mut n := 0
	\$for kind in Kind.values {
		n += int(kind.value) + 1
	}
	return n
}

fn first[T](items []T) T {
	return items[0]
}

fn release(mut slot Slot) {
	slot.refs--
	if slot.refs < 0 {
		unsafe {
			slot.text.free()
			free(slot)
		}
	}
}

fn run(n int) int {
	mut slot := &Slot{
		text: new_val('a', n)
	}
	d := Data(Let{slot})
	nums := [n, 2]
	mut total := set(d, n) + set(d, n + 1) + kinds() + first(nums)
	total += with_value(d, 3) or { 100 }
	total += with_value(d, 7) or { 100 }
	kept := read(d)
	slot.text = if n > 2 { new_val('c', 3) } else { slot.text }
	part := slot.text.s
	slot.text = Val{slot.text.s + 'x', 2}
	assert kept.s == 'b'.repeat(n + 1)
	assert slot.text.s == part + 'x'
	total += kept.n + part.len + slot.text.s.len
	release(mut slot)
	return total
}

fn main() {
	eprintln('BEGIN')
	mut total := 0
	for n in 1 .. 6 {
		total += run(n) + sizes([]Val{})
	}
	eprintln('END')
	assert total == 648
	println('ok')
}
"

const autofree_field_owner_common_source = "struct Val {
mut:
	s string
}

fn (v Val) clone() Val {
	return Val{v.s.clone()}
}

// free makes a later use of the value, or a second free, fail.
fn (mut v Val) free() {
	unsafe {
		if v.s.str[0] == `-` {
			panic('second free')
		}
		for i in 0 .. v.s.len {
			v.s.str[i] = `-`
		}
		C.free(v.s.str)
	}
}

fn val(c string, n int) Val {
	return Val{c.repeat(n)}
}

"

const autofree_field_owner_main_source = "
// This loop blocks the type Val, so only the proof for the field can free a previous value.
@[manualfree]
fn sizes(items []Val) int {
	mut n := 0
	for item in items {
		n += item.s.len
	}
	return n
}

fn main() {
	mut other := 'x'.repeat(3)
	eprintln('BEGIN')
	run()
	eprintln('END')
	println('kept ' + (sizes([val('z', 2)]) + other.len).str())
}
"

// Something else can use the value of the field in these programs, so an assignment must not
// free it.
const autofree_field_owner_shared_sources = {
	'by_argument': "@[heap]
struct Slot {
mut:
	text Val
}

fn use(v Val, mut slot Slot) {
	slot.text = val('n', 4)
	assert v.s == 'aaaa'
}

fn run() {
	mut slot := &Slot{val('a', 4)}
	use(slot.text, mut slot)
}
"
	'by_copy':     "@[heap]
struct Slot {
mut:
	text Val
}

fn (mut slot Slot) set() {
	slot.text = val('n', 4)
}

fn copied[T](slot &T) T {
	return *slot
}

fn run() {
	mut slot := &Slot{val('a', 4)}
	mut a := *slot
	b := copied(slot)
	a.set()
	slot.set()
	assert b.text.s == 'aaaa' && a.text.s == 'nnnn' && slot.text.s == 'nnnn'
}
"
	'by_name':     "@[heap]
struct Slot {
mut:
	text Val
}

fn text_of[T](x &T) string {
	return x.text.s
}

fn run() {
	mut slot := &Slot{val('a', 4)}
	old := text_of(slot)
	slot.text = val('n', 4)
	assert old == 'aaaa'
}
"
	'by_hand':     "@[heap]
struct Slot {
mut:
	text Val
}

fn (mut slot Slot) free() {
	unsafe { slot.text.free() }
}

fn run() {
	mut slot := &Slot{val('a', 4)}
	unsafe { slot.free() }
	slot.text = val('n', 4)
	assert slot.text.s == 'nnnn'
}
"
}

fn autofree_field_owner_run(source string, jobs string) os.Result {
	os.setenv('VJOBS', jobs, true)
	return os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
		source])
}

fn test_autofree_frees_the_previous_value_of_a_field_with_one_owner() {
	root := os.join_path(os.vtmp_dir(), 'autofree_field_owner_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_field_owner_source) or { panic(err) }
	for jobs in ['1', '4'] {
		out := autofree_field_owner_run(source, jobs)
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		lines := out.output.all_after('BEGIN').all_before('END').split_into_lines()
		allocations := lines.filter(it.starts_with('_v_malloc') || it.starts_with('malloc_noscan')
			|| it.starts_with('vcalloc ')).len
		frees := lines.filter(it.contains('free ptr:')).len
		assert allocations > 0, '${jobs}: ${out.output}'
		assert frees == allocations, '${jobs}: ${frees} of ${allocations} freed'
	}
}

fn test_autofree_counts_both_fields_of_one_owner() ! {
	root := os.join_path(os.vtmp_dir(), 'autofree_two_fields_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	c_file := os.join_path(root, 'main.c')
	for use_slot, expected in {
		'slot.set()':                                                              2
		'old := *slot\n\tslot.set()\n\tprintln(old.left.s.len + old.right.s.len)': 0
	} {
		body := "@[heap]
struct Slot {
mut:
	left Val
	right Val
}

fn (mut slot Slot) set() {
	slot.left = val('x', 2)
	slot.right = val('y', 2)
}

fn run() {
	mut slot := &Slot{val('a', 4), val('b', 4)}
	${use_slot}
}
"
		os.write_file(source, autofree_field_owner_common_source + body +
			autofree_field_owner_main_source)!
		out := os.exec([@VEXE, '-nocache', '-autofree', '-gc', 'none', '-o', c_file, source])
		assert out.exit_code == 0, out.output
		generated := os.read_file(c_file)!
		signature := 'void main__Slot_set('
		assert generated.contains(signature)
		setter := generated.all_after_last(signature).all_before('\n}')
		assert setter.contains('main__val('), setter
		assert setter.count('main__Val_free(') == expected, setter
	}
}

fn test_autofree_keeps_the_previous_value_of_a_field_with_another_user() {
	root := os.join_path(os.vtmp_dir(), 'autofree_field_shared_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	for name, body in autofree_field_owner_shared_sources {
		source := os.join_path(root, name + '.v')
		os.write_file(source, autofree_field_owner_common_source + body +
			autofree_field_owner_main_source) or { panic(err) }
		out := autofree_field_owner_run(source, '1')
		assert out.exit_code == 0, '${name}: ${out.output}'
		assert out.output.contains('kept 5'), '${name}: ${out.output}'
	}
}
