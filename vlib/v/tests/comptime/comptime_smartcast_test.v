type TestSum = int | string

struct Abc {
	s TestSum
}

fn gen[T, R](struc T) R {
	$if T is $struct {
		$for field in T.fields {
			field_value := struc.$(field.name)
			$if field_value is $sumtype {
				$for v in field_value.variants {
					if field_value is v { // smartcast
						$if field_value is R {
							dump(field_value)
							return field_value
						}
					}
				}
			}
		}
	}
	return R{}
}

fn test_int() {
	a := Abc{TestSum(123)}
	int_var := gen[Abc, int](a)
	assert dump(int_var) == 123
}

fn test_str() {
	b := Abc{TestSum('foo')}
	str_var := gen[Abc, string](b)
	assert dump(str_var) == 'foo'
}

fn test_both() {
	a := Abc{TestSum(123)}
	b := Abc{TestSum('foo')}
	int_var := gen[Abc, int](a)
	str_var := gen[Abc, string](b)
	assert dump(str_var) == 'foo'
	assert dump(int_var) == 123
}

type ScalarSum = bool | f64 | int | string

fn test_comptime_variant_smartcast_of_local() {
	a := ScalarSum(true)
	$for v in ScalarSum.variants {
		if a is v {
			$if a is bool {
				assert a == true
			}
			$if a is string {
				assert a == ''
			}
			$if a is f64 {
				assert a == 0
			}
			$if a is int {
				assert a == 0
			}
		}
	}
	assert true
}

pub type Any = []Any
	| bool
	| f32
	| f64
	| i16
	| i64
	| i8
	| int
	| map[string]Any
	| string
	| u16
	| u32
	| u64
	| u8

fn test_comptime_variant_smartcast_assertions() {
	ana := Any([Any('')])
	name(ana)
	match ana {
		[]Any {
			for i := 0; i < ana.len; i++ {
				name(ana[i])
			}
		}
		else {
			assert false
		}
	}

	assert true
}

fn name[T](val T) {
	$for v in val.variants {
		if val is v {
			dump(val.str())
			$if val is []Any {
				assert val.str() == "[Any('')]"
			} $else {
				assert val.str() == ''
			}
			dump(val)
			println(val)
		}
	}
}

fn extract_sum_value[T, R](sum T) R {
	$if T is $sumtype {
		$for v in sum.variants {
			if sum is v {
				$if sum is R {
					return sum
				}
			}
		}
	}
	return R{}
}

fn test_comptime_variant_smartcast_from_generic() {
	assert dump(extract_sum_value[TestSum, string](TestSum('foo'))) == 'foo'
	assert dump(extract_sum_value[TestSum, int](TestSum(123))) == 123
}

struct Foo {
	a int
}

type SumType = Foo | int | string

fn (v SumType) cast[T](val T) string {
	mut res := ''
	$for variant_value in v.variants {
		if v is variant_value {
			println('v: ${v}')
			res = 'v: ${v}'
			println(res)
		}
	}
	return res
}

fn test_comptime_variant_string_interpolation() {
	assert SumType(1).cast[int](1) == 'v: 1'
}

fn check_sum_variant_types[T](val T) {
	$if val is $sumtype {
		$for f in T.variants {
			dump(f)
			dump(f.typ)
			$if f.typ is $int {
				dump('is int')
				assert f.typ == typeof[int]().idx
			} $else $if f.typ is string {
				dump('is string')
				assert f.typ == typeof[string]().idx
			}
		}
	}
}

fn test_comptime_variant_type_indices() {
	a := TestSum(123)
	check_sum_variant_types(a)
}

type FieldVariantsMixed = []bool | []int | []string | string

struct FieldVariantsHolder {
mut:
	t FieldVariantsMixed
}

fn enumerate_sumtype_field_variants[T]() int {
	mut count := 0
	$for field in T.fields {
		$if field.typ is $sumtype {
			$for variant in field.typ.variants {
				if typeof(variant.typ).name != '' {
					count++
				}
			}
		}
	}
	return count
}

fn test_comptime_for_field_typ_variants() {
	assert enumerate_sumtype_field_variants[FieldVariantsHolder]() == 4
}

struct Context {
}

struct Input {
}

struct Block {
	x int
	y int
mut:
	children []Element
}

type Element = Block | Input

fn (input Input) draw(mut ctx Context, x int, y int) {}

fn (block Block) draw(mut ctx Context, x int, y int) {
	for child in block.children {
		child.draw(mut ctx, block.x + x, block.y + y)
	}
}

fn (elt Element) draw(mut ctx Context, x int, y int) {
	$for T in Element.variants {
		if elt is T {
			elt.draw(mut ctx, x, y)
			return
		}
	}
}

fn test_comptime_variant_receiver_dispatch_compiles() {
	assert true
}

pub type DesiredCapabilities = FireFox | Edge

struct FireFox {
	browser_name          string = 'firefox'
	accept_insecure_certs bool   = true
	moz_debugger_address  bool   = true
}

struct Edge {
	browser_name string = 'MicrosoftEdge'
}

fn struct_values[T](s T) map[string]string {
	mut res := map[string]string{}
	$if T is $struct {
		$for field in T.fields {
			res[field.name] = s.$(field.name).str()
		}
	}
	return res
}

fn useit(dc DesiredCapabilities) string {
	$for v in dc.variants {
		if dc is v {
			$if v is $struct {
				result := struct_values(dc)
				return result.str()
			}
		}
	}
	return ''
}

fn test_comptime_variant_reflects_struct_fields() {
	assert useit(Edge{}) == "{'browser_name': 'MicrosoftEdge'}"
	assert useit(FireFox{}) == "{'browser_name': 'firefox', 'accept_insecure_certs': 'true', 'moz_debugger_address': 'true'}"
}
