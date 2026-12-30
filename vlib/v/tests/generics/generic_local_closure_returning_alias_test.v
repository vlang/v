// The stored result of a local closure keeps the alias that the closure returns.
import time

type Id = int

fn (i Id) twice() int {
	return int(i) * 2
}

type Name = string

fn (n Name) up() string {
	return n.to_upper()
}

fn named(x string) Name {
	return Name(x)
}

fn plain[T](value T) int {
	make := fn (x T) Id {
		return Id(4)
	}
	id := make(value)
	return id.twice()
}

fn with_type_arguments[T](value T) int {
	make := fn [T](x T) Id {
		return Id(5)
	}
	id := make[T](value)
	return id.twice()
}

fn from_another_module[T](value T) f64 {
	elapsed := fn (x T) time.Duration {
		return 1500 * time.millisecond
	}
	duration := elapsed(value)
	return duration.seconds()
}

fn reassigned[T](value T) string {
	make := fn (x T) Name {
		return Name('first')
	}
	mut name := make(value)
	name = Name('second')
	return name.up()
}

fn containers[T](value T) []int {
	numbers := fn (x T) []Id {
		return [Id(1)]
	}
	fixed := fn (x T) [2]Id {
		return [Id(2), Id(3)]!
	}
	dict := fn (x T) map[string]Id {
		return {
			'a': Id(4)
		}
	}
	nested := fn (x T) [][]Id {
		return [[Id(5)]]
	}
	a := numbers(value)
	f := fixed(value)
	d := dict(value)
	n := nested(value)
	mut result := [a[0].twice(), f[1].twice(), d['a'].twice(), n[0][0].twice()]
	for id in a {
		result << id.twice()
	}
	return result
}

fn wrapped[T](value T) ![]int {
	option := fn (x T) ?Id {
		return Id(1)
	}
	fallible := fn (x T) !Id {
		return Id(2)
	}
	options := fn (x T) ?[]Id {
		return [Id(3)]
	}
	pair := fn (x T) (Id, T) {
		return Id(4), x
	}
	a := option(value) or { Id(0) }
	b := fallible(value)!
	c := options(value) or { [] }
	d, _ := pair(value)
	return [a.twice(), b.twice(), c[0].twice(), d.twice()]
}

fn alias_argument[T](value T) []int {
	same := fn (x T) T {
		return x
	}
	list := fn [T](x T) []T {
		return [x]
	}
	a := same(value)
	b := list[T](value)
	return [a.twice(), b[0].twice()]
}

fn parameter[T](value T, make fn (T) Id) int {
	id := make(value)
	return id.twice()
}

// The closure `named` hides the function `named` in its block, and only there.
fn hides_a_function[T](value T) (int, string) {
	mut twice := 0
	if twice == 0 {
		named := fn (x T) Id {
			return Id(6)
		}
		id := named(value)
		twice = id.twice()
	}
	name := named('a')
	return twice, name.up()
}

fn parameter_of_a_closure[T](value T) (int, string) {
	call := fn (named fn (int) Id) int {
		id := named(1)
		return id.twice()
	}
	twice := call(fn (x int) Id {
		return Id(x)
	})
	name := named('b${value}')
	return twice, name.up()
}

// After the inner block, `make` is the outer closure again.
fn hides_a_closure[T](value T) (string, int) {
	make := fn (x T) Id {
		return Id(7)
	}
	mut up := ''
	if up == '' {
		make := fn (x T) Name {
			return Name('c')
		}
		name := make(value)
		up = name.up()
	}
	id := make(value)
	return up, id.twice()
}

fn test_the_result_has_the_methods_of_its_alias() {
	assert plain('a') == 8
	assert plain(1) == 8
	assert with_type_arguments('a') == 10
	assert from_another_module(1) == 1.5
	assert reassigned(1) == 'SECOND'
}

fn test_the_alias_is_inside_another_type() {
	assert containers('a') == [2, 6, 8, 10, 2]
	assert wrapped('a')! == [2, 4, 6, 8]
}

fn test_the_type_argument_is_an_alias() {
	assert alias_argument(Id(3)) == [6, 6]
	assert plain(Id(3)) == 8
}

fn test_the_function_value_is_a_parameter() {
	assert parameter('a', fn (x string) Id {
		return Id(8)
	}) == 16
}

fn test_the_closure_hides_another_name() {
	twice, name := hides_a_function('a')
	assert twice == 12
	assert name == 'A'
	inner, after := parameter_of_a_closure('a')
	assert inner == 2
	assert after == 'BA'
	up, outer := hides_a_closure(1)
	assert up == 'C'
	assert outer == 14
}
