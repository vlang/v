struct Struct {
	a int
	b []string
}

fn (s Struct) func() {}

fn (s Struct) list() []string {
	return []
}

fn (s Struct) num(x int, y []string) int {
	return x + y.len
}

fn test_main() {
	mut hits := []string{}
	$for method in Struct.methods {
		println('${method.name}: ${method.return_type}')
		$if method.return_type == 1 {
			assert method.return_type == 1
			hits << method.name
		} $else {
			assert method.return_type != 1
		}
		$if method.return_type == 11 {
			assert false
		}
	}
	assert hits == ['func']
}

fn test_type_members_compared_with_integers() {
	mut hits := []string{}
	$for method in Struct.methods {
		$if 1 != method.return_type && method.return_type <= 8 {
			hits << 'returns int: ${method.name}'
		}
		$for param in method.params {
			$if param.typ == 8 {
				hits << 'int param: ${param.name}'
			}
		}
	}
	$for field in Struct.fields {
		$if field.typ == 8 {
			assert field.typ == 8
			hits << 'int field: ${field.name}'
		}
		$if field.unaliased_typ != 8 {
			assert field.unaliased_typ != 8
			hits << 'other field: ${field.name}'
		}
	}
	assert hits == ['returns int: num', 'int param: x', 'int field: a', 'other field: b']
}

// The code below uses generics only in what a `$for` reaches when it is unrolled. A generic call
// anywhere else in this file would have the compiler specialize generics regardless of the loops.
fn shown[T](value T) string {
	return 'shown ${value}'
}

fn shown_in_chain[T](value T) string {
	return shown(value) + ', ' + shown('chain')
}

struct Wrapped[T] {
	value T
}

fn (w Wrapped[T]) get() T {
	return w.value
}

struct Printer {}

fn (p Printer) printed[T](value T) string {
	return 'printed ${value}'
}

fn (p Printer) indirect() string {
	return shown('indirect')
}

struct Command {}

fn (c Command) call_function(n int) string {
	return shown(n)
}

fn (c Command) call_chain(n int) string {
	return shown_in_chain(n)
}

fn (c Command) call_method(n int) string {
	return Printer{}.printed(n)
}

fn (c Command) call_plain_method(_ int) string {
	return Printer{}.indirect()
}

fn (c Command) call_in_closure(n int) string {
	callback := fn [n] () string {
		return shown(n + 1)
	}
	return callback()
}

fn (c Command) call_in_thread(n int) string {
	task := spawn shown(n + 2)
	return task.wait()
}

fn (c Command) use_generic_struct(n int) string {
	return Wrapped[int]{n + 3}.get().str()
}

fn test_generics_used_only_in_reflected_methods() {
	mut results := map[string]string{}
	$for method in Command.methods {
		results[method.name] = Command{}.$method(5)
	}
	assert results == {
		'call_function':      'shown 5'
		'call_chain':         'shown 5, shown chain'
		'call_method':        'printed 5'
		'call_plain_method':  'shown indirect'
		'call_in_closure':    'shown 6'
		'call_in_thread':     'shown 7'
		'use_generic_struct': '8'
	}
}

struct Filtered {}

fn (f Filtered) wanted() string {
	return shown(1.5)
}

fn (f Filtered) ignored() string {
	return shown(true)
}

fn test_generics_used_only_in_a_method_selected_by_name() {
	mut results := []string{}
	$for method in Filtered.methods {
		$if method.name == 'wanted' {
			results << Filtered{}.$method()
		}
	}
	assert results == ['shown 1.5']
}

struct Amount {
	n int
}

fn (a Amount) str() string {
	return shown(u8(a.n))
}

fn (a Amount) + (b Amount) Amount {
	return Amount{shown(i64(a.n + b.n)).all_after(' ').int()}
}

struct Totals {
	amount Amount
}

struct Label {
	text string
}

fn (l Label) str() string {
	return shown(l.text)
}

type Entry = Amount | Label

fn test_generics_used_only_by_reflected_fields_and_variants() {
	totals := Totals{Amount{3}}
	mut results := []string{}
	$for field in Totals.fields {
		sum := totals.$(field.name) + totals.$(field.name)
		results << '${sum}'
	}
	entry := Entry(Label{'x'})
	$for variant in Entry.variants {
		if entry is variant {
			results << '${entry}'
		}
	}
	assert results == ['shown 6', 'shown x']
}
