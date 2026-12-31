import attrscomposition

struct Box[T] {
	value T
	n     int
}

fn (b Box[T]) count() int {
	return b.n
}

struct Pair[A, B] {
	first  A
	second B
}

struct Item {
	x int
}

fn test_map_type_argument() {
	mut fields := []string{}
	mut maps := 0
	$for f in Box[map[string]int].fields {
		fields << '${f.name} ${typeof(f.typ).name}'
		$if f.typ is map[string]int {
			maps++
		}
	}
	assert fields == ['value map[string]int', 'n int']
	assert maps == 1
}

fn test_map_type_argument_after_another_one() {
	mut fields := []string{}
	$for f in Pair[int, map[string][]int].fields {
		fields << '${f.name} ${typeof(f.typ).name}'
	}
	assert fields == ['first int', 'second map[string][]int']
}

fn test_map_type_argument_with_a_struct() {
	mut structs := 0
	$for f in Box[map[string]Item].fields {
		$if f.typ is map[string]Item {
			structs++
		}
	}
	assert structs == 1
}

fn test_map_type_argument_of_a_nested_generic_type() {
	mut names := []string{}
	$for f in Box[Box[map[string]int]].fields {
		names << f.name
	}
	assert names == ['value', 'n']
}

fn test_map_type_argument_of_an_imported_type() {
	mut fields := []string{}
	$for f in attrscomposition.Box[map[string]int].fields {
		fields << '${f.name} ${typeof(f.typ).name}'
	}
	assert fields == ['value map[string]int']
}

fn test_methods_with_a_map_type_argument() {
	mut names := []string{}
	$for m in Box[map[string]int].methods {
		names << m.name
	}
	assert names == ['count']
}

fn map_fields_of[T]() []string {
	mut fields := []string{}
	$for f in Box[map[string]T].fields {
		fields << '${f.name} ${typeof(f.typ).name}'
	}
	return fields
}

fn test_map_type_argument_with_a_type_parameter() {
	assert map_fields_of[int]() == ['value map[string]int', 'n int']
	assert map_fields_of[string]() == ['value map[string]string', 'n int']
}

fn test_array_type_arguments() {
	mut fields := []string{}
	mut fixed_arrays := 0
	$for f in Box[[3]int].fields {
		fields << '${f.name} ${typeof(f.typ).name}'
		$if f.typ is [3]int {
			fixed_arrays++
		}
	}
	assert fields == ['value [3]int', 'n int']
	assert fixed_arrays == 1
	fields.clear()
	$for f in Box[[]int].fields {
		fields << '${f.name} ${typeof(f.typ).name}'
	}
	assert fields == ['value []int', 'n int']
	fields.clear()
	$for f in Box[[]map[string]int].fields {
		fields << '${f.name} ${typeof(f.typ).name}'
	}
	assert fields == ['value []map[string]int', 'n int']
}

fn test_option_and_pointer_type_arguments() {
	mut options := 0
	$for f in Box[?int].fields {
		$if f.typ is ?int {
			options++
		}
	}
	assert options == 1
	mut pointers := 0
	$for f in Box[&Item].fields {
		$if f.typ is &Item {
			pointers++
		}
	}
	assert pointers == 1
}

fn test_function_and_channel_type_arguments() {
	mut names := []string{}
	$for f in Box[fn (int) int].fields {
		names << 'fn ${f.name}'
	}
	$for f in Box[chan int].fields {
		names << 'chan ${f.name}'
	}
	assert names == ['fn value', 'fn n', 'chan value', 'chan n']
}
