type MySum = int | string
type SumA = int | string
type SumB = int | string | f64

interface Speaker {
	speak() string
}

struct Dog {}

fn (d Dog) speak() string {
	return 'woof'
}

struct BasicFoo {
	a int
	b string
	c f64
}

fn (f BasicFoo) get_a() int {
	return f.a
}

fn (f BasicFoo) get_b() string {
	return f.b
}

struct MixedSumStruct {
	s MySum
	n int
}

struct MultiSumStruct {
	x SumA
	y SumB
}

fn test_comptime_if_and_valid_runtime_type_tests() {
	mut comptime_ints := []string{}
	mut comptime_in := []string{}
	mut runtime_type_idx := []string{}
	$for f in BasicFoo.fields {
		$if f.typ is int {
			comptime_ints << f.name
		}
		$if f.typ in [int, string] {
			comptime_in << f.name
		}
		if f.typ in [typeof[int]().idx] && f.name in ['a', 'b'] {
			runtime_type_idx << f.name
		}
		if f.typ == typeof[int]().idx {
			runtime_type_idx << 'eq:${f.name}'
		}
	}
	assert comptime_ints == ['a']
	assert comptime_in == ['a', 'b']
	assert runtime_type_idx == ['a', 'eq:a']

	mut int_methods := []string{}
	$for m in BasicFoo.methods {
		$if m.return_type is int {
			int_methods << m.name
		}
	}
	assert int_methods == ['get_a']
}

fn test_runtime_sumtype_and_interface_is_inside_comptime_for() {
	s := MySum(42)
	sp := Speaker(Dog{})
	mut hits := []string{}
	$for f in BasicFoo.fields {
		if s is int {
			hits << 'sum:${f.name}:${s}'
		}
		if s in [int, string] {
			hits << 'sumin:${f.name}'
		}
		if sp is Dog {
			hits << 'iface:${f.name}:${sp.speak()}'
		}
	}
	assert hits == [
		'sum:a:42',
		'sumin:a',
		'iface:a:woof',
		'sum:b:42',
		'sumin:b',
		'iface:b:woof',
		'sum:c:42',
		'sumin:c',
		'iface:c:woof',
	]
}

fn test_reflected_sumtype_fields_guarded_and_multi_sum() {
	mixed := MixedSumStruct{
		s: 7
		n: 2
	}
	mut hits := []string{}
	$for f in MixedSumStruct.fields {
		$if f.typ is MySum {
			v := mixed.$(f.name)
			if v is int {
				hits << 'g1:${f.name}:${v}'
			}
			if mixed.$(f.name) is int {
				hits << 'g2:${f.name}'
			}
		}
		v2 := mixed.$(f.name)
		$if v2 is $sumtype {
			if v2 is int {
				hits << 'g3:${f.name}'
			}
		}
		$if f.typ is MySum {
			if v2 is int {
				hits << 'g4:${f.name}'
			}
		}
	}
	assert hits == ['g1:s:7', 'g2:s', 'g3:s', 'g4:s']

	multi := MultiSumStruct{
		x: 1
		y: 'hi'
	}
	mut multi_hits := []string{}
	$for f in MultiSumStruct.fields {
		v := multi.$(f.name)
		if v is int {
			multi_hits << 'is_int:${f.name}'
		}
		if v in [int, string] {
			multi_hits << 'in_ok:${f.name}'
		}
	}
	assert multi_hits == ['is_int:x', 'in_ok:x', 'in_ok:y']
}

fn test_comptime_variants_runtime_is() {
	s := MySum(10)
	mut matched := ''
	$for v in MySum.variants {
		if s is v {
			$if v.typ is int {
				matched = 'int'
			}
		}
	}
	assert matched == 'int'
}

struct AllSumStruct {
	a MySum
	b MySum
}

fn check_generic_sum_fields[T](x T) []string {
	mut hits := []string{}
	$for f in T.fields {
		v := x.$(f.name)
		if (v) is int {
			hits << 'is:${f.name}'
		}
		v_ref := &v
		if v_ref is int {
			hits << 'ref:${f.name}'
		}
		if v in [int, string] {
			hits << 'in:${f.name}'
		}
	}
	return hits
}

fn test_generic_sum_fields_paren_and_ref_ok() {
	x := AllSumStruct{
		a: 1
		b: 'hi'
	}
	assert check_generic_sum_fields(x) == ['is:a', 'ref:a', 'in:a', 'in:b']
}
