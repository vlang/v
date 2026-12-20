import os

// The prescan proves that each of these methods returns a new array, so the caller
// frees it: a method of an array element (`ops[i].columns()`), through an interface;
// an array literal that copies a field of the receiver that owns no storage; a local
// array of struct literals built from the fields of a loop binding or of a local, also
// as a struct update; and a local array that is declared through a cast to its alias.
const autofree_returned_columns_fresh_source = "module main

struct Typ {
	size int
}

struct Ident {
	name string
}

struct Col {
	name Ident
	typ  Typ
}

type Cols = []Col

interface Op {
	columns() Cols
}

fn element(ops []Op) int {
	cols := last_columns(ops)
	return cols.len
}

fn last_columns(ops []Op) Cols {
	cols := ops[ops.len - 1].columns()
	return cols
}

struct FieldOp {
	cols Cols
}

fn (o &FieldOp) columns() Cols {
	return o.cols
}

fn literal(op &LiteralOp) int {
	cols := op.columns()
	return cols.len
}

struct LiteralOp {
	typ Typ
}

// typ is a field of the receiver that owns no storage.
fn (o &LiteralOp) columns() Cols {
	return [
		Col{
			name: Ident{'g'.repeat(2)}
			typ:  o.typ
		},
	]
}

fn appended(src Cols, short bool) int {
	cols := copy_columns(src, short)
	return cols.len
}

// Each struct literal clones the fields of the loop binding that it reads.
fn copy_columns(src Cols, short bool) Cols {
	mut cols := []Col{}
	for col in src {
		cols << Col{
			name: if short {
				Ident{col.name.name}
			} else {
				col.name
			}
			typ:  col.typ
		}
	}
	return cols
}

fn updated(src Cols, table Ident) int {
	cols := update_columns(src, table)
	return cols.len
}

// The update clones the fields of the local that it reads.
fn update_columns(src Cols, table Ident) Cols {
	table_name := table
	mut cols := []Col{}
	for col in src {
		cols << Col{
			...col
			name: Ident{table_name.name}
		}
	}
	return cols
}

const names = ['A', 'B']

fn alias() int {
	cols := alias_columns()
	return cols.len
}

fn alias_columns() Cols {
	mut cols := Cols([]Col{cap: names.len})
	for name in names {
		cols << Col{
			name: Ident{name}
		}
	}
	return cols
}

fn main() {
	ops := [Op(&FieldOp{[Col{Ident{'a'.repeat(2)}, Typ{1}}]}),
		Op(&FieldOp{[Col{Ident{'b'.repeat(2)}, Typ{2}}]})]
	lop := &LiteralOp{Typ{3}}
	src := Cols([Col{Ident{'s'.repeat(2)}, Typ{4}}])
	mut n := 0
	eprintln('BEGIN element')
	n += element(ops)
	n += element(ops)
	eprintln('END element')
	eprintln('BEGIN literal')
	n += literal(lop)
	n += literal(lop)
	eprintln('END literal')
	eprintln('BEGIN appended')
	n += appended(src, true)
	n += appended(src, false)
	eprintln('END appended')
	eprintln('BEGIN updated')
	n += updated(src, Ident{'t'.repeat(2)})
	eprintln('END updated')
	eprintln('BEGIN alias')
	n += alias()
	eprintln('END alias')
	assert n == 9
	assert src[0].name.name == 'ss'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_frees_returned_columns() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_columns_fresh_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_columns_fresh_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		for name in ['element', 'literal', 'appended', 'updated', 'alias'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${name}: ${out.output}'
		}
	}
}
