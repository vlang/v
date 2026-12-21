// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree -gc none
// A struct with an option field, or with its own free(), is dropped as a whole, fields
// included. A copy of one of its fields that is stored somewhere else must be a clone.
struct Name {
	a string
	b string
}

struct Extra {
	x int
}

struct Column {
	name     Name
	not_null bool
	extra    ?&Extra
}

struct Check {
	expr string
}

type Element = Check | Column

fn text(s string) string {
	return s.repeat(2)
}

fn new_column(a string, b string) Column {
	return Column{
		name:     Name{text(a), text(b)}
		not_null: true
	}
}

fn renamed(left []Column) []Column {
	mut columns := []Column{}
	for column in left {
		columns << Column{
			name: Name{
				b: column.name.b
			}
		}
	}
	return columns
}

fn test_loop_variable_field_in_a_struct_literal() {
	left := [new_column('x', 'y'), new_column('z', 'w')]
	for _ in 0 .. 3 {
		assert renamed(left).map(it.name.b) == ['yy', 'ww']
	}
	assert left[0].name.b == 'yy'
}

fn not_null_names(elements []Element) []string {
	mut names := []string{}
	for element in elements {
		if element is Column && element.not_null {
			names << element.name.b
		}
	}
	return names
}

fn test_smartcast_loop_variable_field_pushed() {
	elements := [Element(new_column('x', 'y')), Element(Check{text('z')})]
	for _ in 0 .. 3 {
		assert not_null_names(elements) == ['yy']
	}
}

fn local_field_pushed() []string {
	column := new_column('x', 'y')
	mut out := []string{}
	out << column.name.a
	return out
}

fn local_field_returned() Name {
	column := new_column('x', 'y')
	return Name{
		b: column.name.b
	}
}

fn local_field_assigned() []string {
	column := new_column('x', 'y')
	b := column.name.b
	mut out := []string{}
	out << b
	return out
}

fn test_local_field_stored() {
	for _ in 0 .. 3 {
		assert local_field_pushed() == ['xx']
		assert local_field_returned().b == 'yy'
		assert local_field_assigned() == ['yy']
	}
}

struct Row {
	id   string
	note string
}

fn (mut r Row) free() {
	unsafe {
		r.id.free()
		r.note.free()
	}
}

fn row_ids(n int) []string {
	mut ids := []string{}
	for i in 0 .. n {
		row := Row{
			id:   text(i.str())
			note: text('n')
		}
		ids << row.id
	}
	return ids
}

fn test_field_of_a_struct_with_its_own_free() {
	assert row_ids(3) == ['00', '11', '22']
}

struct Unique {
	columns []Name
	note    string
}

type Constraint = Column | Unique

fn add_constraint(mut out []Constraint, c Constraint) {
	out << c
}

fn uniques(elements []Element) []Constraint {
	column := elements[0] as Column
	base := Unique{
		note: text('n')
	}
	mut out := []Constraint{}
	out << Constraint(Unique{
		columns: [column.name]
	})
	add_constraint(mut out, Constraint(Unique{
		columns: [column.name]
	}))
	out << Constraint(Unique{
		...base
		columns: [column.name]
	})
	return out
}

// A literal wrapped in a sum type, pushed, passed to a function or built from another value.
fn test_field_in_a_literal_wrapped_in_a_sum_type() {
	elements := [Element(new_column('x', 'y'))]
	for _ in 0 .. 3 {
		names := uniques(elements).map((it as Unique).columns[0].b)
		assert names == ['yy', 'yy', 'yy']
	}
}

fn columns_of(columns []Column, short bool) []Column {
	mut result := []Column{}
	for column in columns {
		result << Column{
			name: if short {
				Name{
					b: column.name.b
				}
			} else {
				column.name
			}
		}
	}
	return result
}

fn names_by_kind(columns []Column, kind int) []Name {
	mut result := []Name{}
	for column in columns {
		result << match kind {
			0 { column.name }
			else { Name{} }
		}
	}
	return result
}

// A branch of an if or match expression that yields a field of the loop variable.
fn test_field_in_a_branch_result() {
	columns := [new_column('x', 'y'), new_column('z', 'w')]
	for _ in 0 .. 3 {
		assert columns_of(columns, false).map(it.name.b) == ['yy', 'ww']
		assert columns_of(columns, true).map(it.name.b) == ['yy', 'ww']
		assert names_by_kind(columns, 0).map(it.a) == ['xx', 'zz']
	}
	assert columns[1].name.a == 'zz'
}

struct SeqVal {
	s string
}

fn (mut v SeqVal) free() {
	unsafe { v.s.free() }
}

fn (v SeqVal) clone() SeqVal {
	return SeqVal{v.s.clone()}
}

struct SeqStart {
	start SeqVal
}

struct SeqMin {
	min ?SeqVal
}

type SeqOption = SeqMin | SeqStart

fn seq_values(options []SeqOption) []string {
	mut out := []string{}
	for option in options {
		name, value := match option {
			SeqStart { 'START', ?SeqVal(option.start) }
			SeqMin { 'MIN', option.min }
		}
		if v := value {
			out << '${name} ${v.s}'
		}
		single := match option {
			SeqStart { ?SeqVal(option.start) }
			SeqMin { option.min }
		}
		if v := single {
			out << v.s
		}
	}
	return out
}

// A sum type is dropped as a whole too. A field of a smartcast sum value in a match
// result, or in an option made from it, is a clone.
fn test_sum_field_in_a_match_result() {
	options := [SeqOption(SeqStart{SeqVal{text('5')}}), SeqOption(SeqMin{SeqVal{text('1')}})]
	for _ in 0 .. 3 {
		assert seq_values(options) == ['START 55', '55', 'MIN 11', '11']
	}
	assert (options[0] as SeqStart).start.s == '55'
}

struct SingleOwner {
	drops &int
}

fn (v &SingleOwner) free() {
	// The test owns the counter and outlives the holder and its aliases.
	unsafe { (*v.drops)++ }
}

struct ResourceRow {
	resource SingleOwner
	marker   ?int
}

fn read_resource_field(drops &int) {
	row := ResourceRow{
		resource: SingleOwner{drops}
	}
	value := row.resource
	assert *value.drops == 0
}

// A compiler-generated copy cannot duplicate a custom resource without clone().
fn test_dropped_struct_does_not_duplicate_resource_handles() {
	mut drops := 0
	read_resource_field(&drops)
	assert drops == 1
}
