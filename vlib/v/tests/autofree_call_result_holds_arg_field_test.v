// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree -gc none
// A call can return storage of a by-value argument, as `t.key_columns()` returns
// `t.primary_key`. The caller must not free that result as a temporary while the
// argument still owns the storage.
struct Column {
	name string
	typ  int
}

struct Table {
	primary_key []string
	columns     []Column
}

fn (t Table) key_columns() []string {
	return t.primary_key
}

fn (t Table) all_columns() []Column {
	return t.columns
}

fn keys_of(t Table) []string {
	return t.primary_key
}

fn make_name(s string) string {
	return s + 'd'
}

fn new_table() Table {
	return Table{
		primary_key: [make_name('i')]
		columns:     [Column{make_name('n'), 1}, Column{make_name('m'), 2}]
	}
}

fn test_for_in_over_a_method_result() {
	t := new_table()
	mut names := []string{}
	for col in t.key_columns() {
		names << col
	}
	assert names == ['id']
	assert t.primary_key == ['id']
}

fn test_for_in_over_a_function_result() {
	t := new_table()
	mut names := []string{}
	for col in keys_of(t) {
		names << col
	}
	assert names == ['id']
	assert t.primary_key == ['id']
}

fn test_map_filter_any_over_a_method_result() {
	t := new_table()
	assert t.all_columns().map(it.typ) == [1, 2]
	assert t.all_columns().filter(it.typ > 1).len == 1
	assert t.all_columns().any(it.name == 'md')
	assert t.all_columns().count(it.typ > 0) == 2
	assert t.columns[0].name == 'nd'
	assert t.columns[1].name == 'md'
}

fn param_receiver(t Table) []string {
	mut names := []string{}
	for col in t.key_columns() {
		names << col
	}
	return names
}

fn test_receiver_is_a_parameter() {
	t := new_table()
	assert param_receiver(t) == ['id']
	assert param_receiver(t) == ['id']
	assert t.primary_key == ['id']
}

fn total_len(i int) int {
	t := Table{
		primary_key: [make_name(i.str())]
	}
	mut n := 0
	for col in t.key_columns() {
		n += col.len
	}
	return n
}

fn test_local_not_used_after_the_call() {
	mut total := 0
	for i in 0 .. 3 {
		total += total_len(i)
	}
	assert total == 6
}

fn test_inside_a_loop() {
	t := new_table()
	mut n := 0
	for _ in 0 .. 3 {
		for col in t.key_columns() {
			n += col.len
		}
	}
	assert n == 6
	assert t.primary_key == ['id']
}

// A method can forward the result of a method of one of its fields, directly or
// through an interface.
interface Operation {
	op_columns() []Column
}

struct ExprOperation {
	columns []Column
}

fn (o ExprOperation) op_columns() []Column {
	return o.columns
}

struct Plan {
	last       ExprOperation
	operations []Operation
}

fn (p Plan) last_columns() []Column {
	return p.last.op_columns()
}

fn (p Plan) columns() []Column {
	return p.operations[p.operations.len - 1].op_columns()
}

fn new_plan() Plan {
	return Plan{
		last:       ExprOperation{
			columns: [Column{make_name('l'), 1}]
		}
		operations: [Operation(ExprOperation{
			columns: [Column{make_name('o'), 2}]
		})]
	}
}

fn test_method_forwarding_a_field_method() {
	plan := new_plan()
	mut names := []string{}
	for c in plan.last_columns() {
		names << c.name
	}
	assert names == ['ld']
	assert plan.last_columns().map(it.typ) == [1]
	assert plan.last.columns[0].name == 'ld'
}

fn test_method_forwarding_an_interface_method() {
	plan := new_plan()
	mut names := []string{}
	for c in plan.columns() {
		names << c.name
	}
	assert names == ['od']
	assert plan.columns().map(it.name) == ['od']
	assert plan.columns()[0].name == 'od'
	for c in plan.operations[0].op_columns() {
		names << c.name
	}
	assert names == ['od', 'od']
	assert plan.operations[0].op_columns()[0].name == 'od'
}

// An element of such a result, of a type that is dropped field by field (an option field
// here), is a copy: the caller drops it, and the element still belongs to the argument.
struct Label {
	text string
}

struct Field {
	label Label
	def   ?&Label
}

struct Form {
	fields []Field
}

fn (f Form) all_fields() []Field {
	return f.fields
}

fn first_label(f &Form) string {
	field := f.all_fields()[0]
	mut out := []Field{}
	out << f.all_fields()[0]
	return field.label.text + out[0].label.text
}

fn test_element_of_a_method_result_dropped_field_by_field() {
	f := &Form{
		fields: [Field{
			label: Label{make_name('l')}
		}]
	}
	for _ in 0 .. 3 {
		assert first_label(f) == 'ldld'
	}
	assert f.fields[0].label.text == 'ld'
}
