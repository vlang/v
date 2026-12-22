import os

// A method with an immutable `&` receiver that returns an array field returns a
// clone, so the caller owns the result and frees it. That includes an alias of
// the array type, and elements with a `?&` field (shared, never dropped) and a
// field with a handwritten clone().
const autofree_pointer_receiver_field_return_source = "struct Column {
	name string
}

type Columns = []Column

struct Op {
	cols []Column
}

fn (o &Op) columns() []Column {
	return o.cols
}

fn (o &Op) aliased() Columns {
	return o.cols
}

fn cols_len(op &Op) int {
	c := op.columns()
	return c.len
}

fn alias_len(op &Op) int {
	c := op.aliased()
	return c.len
}

struct Inner {
	s string
}

struct Value {
	s string
}

fn (v Value) clone() Value {
	return Value{v.s.clone()}
}

struct RefColumn {
	name  string
	ref   ?&Inner
	value Value
}

struct RefOp {
	cols []RefColumn
}

fn (o &RefOp) columns() []RefColumn {
	return o.cols
}

fn ref_len(op &RefOp) int {
	c := op.columns()
	return c.len
}

fn main() {
	op := Op{[Column{'a'.repeat(3)}]}
	inner := &Inner{'x'.repeat(2)}
	rop := RefOp{[RefColumn{'r'.repeat(3), inner, Value{'v'.repeat(2)}}]}
	eprintln('BEGIN cols')
	assert cols_len(op) == 1
	eprintln('END cols')
	eprintln('BEGIN alias')
	assert alias_len(op) == 1
	eprintln('END alias')
	eprintln('BEGIN ref')
	assert ref_len(rop) == 1
	eprintln('END ref')
	assert op.cols[0].name == 'aaa'
	assert inner.s == 'xx'
	assert rop.cols[0].value.s == 'vv'
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn run_traced(name string, src string) []string {
	root := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, src) or { panic(err) }
	mut outputs := []string{}
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		outputs << out.output
	}
	return outputs
}

fn test_autofree_frees_array_field_of_pointer_receiver() {
	for output in run_traced('autofree_pointer_receiver_field_return', autofree_pointer_receiver_field_return_source) {
		for name in ['cols', 'alias', 'ref'] {
			r := region(output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan')).len
			assert allocs > 0, output
			assert r.count('free ptr:') == allocs, '${name}: ${output}'
		}
	}
}

// A copy of the field would share the `&T` field that the element's handwritten
// free() releases. Since #35248, -autofree rejects copying a value with a custom
// free() but no clone() out of borrowed storage (as strict ownership does),
// instead of keeping such a copy undropped.
const autofree_receiver_field_custom_free_source = r"struct Res {
mut:
	freed &int = unsafe { nil }
	n     string
}

@[unsafe]
fn (mut r Res) free() {
	unsafe {
		(*r.freed)++
	}
}

struct RCol {
	r Res
}

struct Op {
	rcols []RCol
}

fn (o &Op) ref_columns() []RCol {
	return o.rcols
}

fn (o Op) value_columns() []RCol {
	return o.rcols
}

fn main() {
	freed := &int(unsafe { malloc(sizeof(int)) })
	unsafe {
		*freed = 0
	}
	op := &Op{[RCol{Res{freed, 'n'.repeat(2)}}]}
	for _ in 0 .. 3 {
		r := op.ref_columns()
		println(r.len)
	}
	for _ in 0 .. 3 {
		v := op.value_columns()
		println(v.len)
	}
	println('freed: ${*freed}')
	println(op.rcols[0].r.n)
}
"

fn test_autofree_rejects_receiver_field_copy_with_custom_free() {
	root := os.join_path(os.vtmp_dir(), 'autofree_receiver_field_custom_free_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_receiver_field_custom_free_source) or { panic(err) }
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', 'run', source])
	assert out.exit_code != 0, out.output
	assert out.output.contains('cannot copy borrowed `[]RCol` value: `Res` requires ownership destruction but has no compatible `clone()` method'), out.output
}
