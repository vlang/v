// A runtime smartcast inside `$for`, in a generic function. The body of the loop is checked
// before it is unrolled, in each concrete clone of the function, so the checker has to
// narrow `v` there as it does in any other statement.
struct Point {
	z int
}

type Value = Point | int | map[string]int

struct Config {
	a int
	b string
}

fn (c Config) first() {}

fn (c Config) second() {}

fn point_or_int(s string) Value {
	return if s == 'a' { Value(Point{ z: 7 }) } else { Value(s.len) }
}

fn read_fields[T](mut target T, v Value) []string {
	mut seen := []string{}
	$for field in T.fields {
		if v is Point {
			z := v.z
			seen << '${field.name}: ${z}'
		} else if v is map[string]int {
			key := v['key'] or { -1 }
			seen << '${field.name}: ${key}'
			$if field.typ is int {
				target.$(field.name) = v['key'] or { -1 }
			}
		} else {
			seen << '${field.name}: other'
		}
	}
	return seen
}

fn test_if_in_a_loop_over_fields() {
	mut c := Config{}
	assert read_fields(mut c, Point{3}) == ['a: 3', 'b: 3']
	assert c.a == 0
	assert read_fields(mut c, {
		'key': 5
	}) == ['a: 5', 'b: 5']
	assert c.a == 5
	assert read_fields(mut c, 1) == ['a: other', 'b: other']
}

fn read_methods[T](_ T, v Value) []string {
	mut seen := []string{}
	$for method in T.methods {
		if v !is Point {
			seen << method.name
		} else {
			z := v.z
			seen << '${method.name}: ${z}'
		}
	}
	return seen
}

fn test_else_in_a_loop_over_methods() {
	assert read_methods(Config{}, Point{3}) == ['first: 3', 'second: 3']
	assert read_methods(Config{}, 1) == ['first', 'second']
}

fn read_after_return[T](_ T, v Value) int {
	mut total := 0
	$for field in T.fields {
		if v !is Point {
			return field.name.len
		}
		total += v.z
	}
	return total
}

fn test_narrowing_after_an_early_return() {
	assert read_after_return(Config{}, Point{3}) == 6
	assert read_after_return(Config{}, 1) == 1
}

fn read_match[T](_ T, v Value) int {
	mut total := 0
	$for field in T.fields {
		match v {
			Point {
				z := v.z
				total += field.name.len * z
			}
			else {}
		}
	}
	return total
}

fn test_match() {
	assert read_match(Config{}, Point{3}) == 6
	assert read_match(Config{}, 1) == 0
}

fn write_narrowed[T](_ T, v Value) []int {
	mut seen := []int{}
	mut w := v
	$for field in T.fields {
		if mut w is Point {
			// A value of the narrowed variant keeps `w` narrowed.
			w = Point{
				z: w.z + field.name.len
			}
			seen << w.z
		}
	}
	for w is Point {
		$for field in T.fields {
			seen << w.z + field.name.len
		}
		w = Value(0)
	}
	return seen
}

fn test_mutable_narrowing() {
	assert write_narrowed(Config{}, Point{3}) == [4, 5, 6, 6]
	assert write_narrowed(Config{}, 1) == []
}

fn loop_condition[T](_ T) []int {
	mut seen := []int{}
	$for field in T.fields {
		mut w := point_or_int(field.name)
		for w is Point {
			z := w.z
			seen << z + field.name.len
			w = Value(0)
		}
	}
	return seen
}

fn test_loop_condition() {
	assert loop_condition(Config{}) == [8]
}

type Choice = int | string

fn choice_size[T](_ T, c Choice) int {
	mut total := 0
	$for variant in Choice.variants {
		$for field in T.fields {
			// `c` keeps the type of the sum, as `variant` names another type for each variant.
			if c is variant {
				total += field.name.len * size_of_choice(c)
			} else {
				total += 100 * size_of_choice(c)
			}
		}
	}
	return total
}

fn size_of_choice(c Choice) int {
	return match c {
		int { c }
		string { c.len }
	}
}

fn test_the_variable_of_an_enclosing_loop_over_variants() {
	assert choice_size(Config{}, 5) == 1010
	assert choice_size(Config{}, 'abc') == 606
}
