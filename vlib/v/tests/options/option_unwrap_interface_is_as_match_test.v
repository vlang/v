interface UnwrapAnimal {
	name string
}

struct UnwrapDog {
	name string
	bark string
}

struct UnwrapCat {
	name string
}

fn unwrap_is(a ?UnwrapAnimal) string {
	mut out := ''
	if a != none {
		if a is UnwrapDog {
			out += 'dog:${a.name}:${a.bark}'
		} else {
			out += 'not-dog:${a.name}'
		}
	}
	return out
}

fn unwrap_as(a ?UnwrapAnimal) string {
	if a != none {
		dog := a as UnwrapDog
		return dog.bark
	}
	return ''
}

fn unwrap_match(a ?UnwrapAnimal) string {
	if a != none {
		return match a {
			UnwrapDog { 'm-dog:${a.name}:${a.bark}' }
			UnwrapCat { 'm-cat:${a.name}' }
			else { 'm-other' }
		}
	}
	return 'none'
}

fn unwrap_chained(a ?UnwrapAnimal) string {
	if a != none && a is UnwrapDog && a.bark == 'woof' {
		return 'chained:${a.name}'
	}
	return ''
}

// A `?Interface` narrowed by `a != none` tests and casts the payload box, not
// the `?T` wrapper that stores it.
fn test_is_on_unwrapped_option_of_interface() {
	assert unwrap_is(UnwrapAnimal(UnwrapDog{'rex', 'woof'})) == 'dog:rex:woof'
	assert unwrap_is(UnwrapAnimal(UnwrapCat{'tom'})) == 'not-dog:tom'
	assert unwrap_is(none) == ''
}

fn test_as_on_unwrapped_option_of_interface() {
	assert unwrap_as(UnwrapAnimal(UnwrapDog{'rex', 'woof'})) == 'woof'
	assert unwrap_as(none) == ''
}

fn test_match_on_unwrapped_option_of_interface() {
	assert unwrap_match(UnwrapAnimal(UnwrapDog{'rex', 'woof'})) == 'm-dog:rex:woof'
	assert unwrap_match(UnwrapAnimal(UnwrapCat{'tom'})) == 'm-cat:tom'
	assert unwrap_match(none) == 'none'
}

fn test_chained_is_on_unwrapped_option_of_interface() {
	assert unwrap_chained(UnwrapAnimal(UnwrapDog{'rex', 'woof'})) == 'chained:rex'
	assert unwrap_chained(UnwrapAnimal(UnwrapDog{'rex', 'yip'})) == ''
	assert unwrap_chained(none) == ''
}

enum UnwrapColor {
	red
	green
}

interface UnwrapAny {}

type UnwrapInner = bool | f64
type UnwrapSum = UnwrapCat | UnwrapColor | UnwrapInner | int | string

struct UnwrapHolder {
	plain UnwrapAny
	value ?UnwrapAny
	sum   ?UnwrapSum
}

fn plain_any_text(a UnwrapAny) string {
	return match a {
		int { 'int ${a} ${a:4}|' }
		string { 'string ${a} ${a:4}|' }
		UnwrapColor { 'enum ${a}' }
		UnwrapCat { 'struct ${a}' }
		else { 'else ${a}' }
	}
}

fn any_text_if(a ?UnwrapAny) string {
	if a != none {
		if a is int {
			return 'int ${a} ${a:4}|'
		}
		if a is string {
			return 'string ${a} ${a:4}|'
		}
		if a is UnwrapColor {
			return 'enum ${a}'
		}
		if a is UnwrapCat {
			return 'struct ${a}'
		}
		return 'else ${a}'
	}
	return 'none'
}

fn any_text_match(a ?UnwrapAny) string {
	if a != none {
		return match a {
			int { 'int ${a} ${a:4}|' }
			string { 'string ${a} ${a:4}|' }
			UnwrapColor { 'enum ${a}' }
			UnwrapCat { 'struct ${a}' }
			else { 'else ${a}' }
		}
	}
	return 'none'
}

fn any_field_text_if(h UnwrapHolder) string {
	if h.value != none {
		if h.value is int {
			return 'int ${h.value} ${h.value:4}|'
		}
		if h.value is string {
			return 'string ${h.value} ${h.value:4}|'
		}
		if h.value is UnwrapColor {
			return 'enum ${h.value}'
		}
		if h.value is UnwrapCat {
			return 'struct ${h.value}'
		}
		return 'else ${h.value}'
	}
	return 'none'
}

fn any_field_text_match(h UnwrapHolder) string {
	if h.value != none {
		return match h.value {
			int { 'int ${h.value} ${h.value:4}|' }
			string { 'string ${h.value} ${h.value:4}|' }
			UnwrapColor { 'enum ${h.value}' }
			UnwrapCat { 'struct ${h.value}' }
			else { 'else ${h.value}' }
		}
	}
	return 'none'
}

// Interpolating a variant of an unwrapped option prints that variant, exactly like
// the same variant of a plain interface, and not the whole interface value.
fn test_interpolate_variant_of_unwrapped_option_of_interface() {
	assert any_text_if(UnwrapAny(5)) == 'int 5    5|'
	assert any_text_if(UnwrapAny('s')) == 'string s    s|'
	assert any_text_if(UnwrapAny(UnwrapColor.green)) == 'enum green'
	assert any_text_if(UnwrapAny(UnwrapCat{'tom'})).contains("UnwrapCat{\n    name: 'tom'\n}")
	assert any_text_if(UnwrapAny(true)) == 'else UnwrapAny(true)'
	for value in [UnwrapAny(5), UnwrapAny('s'), UnwrapAny(UnwrapColor.green),
		UnwrapAny(UnwrapCat{'tom'}), UnwrapAny(true)] {
		expected := plain_any_text(value)
		holder := UnwrapHolder{
			plain: value
			value: value
		}
		assert any_text_if(value) == expected
		assert any_text_match(value) == expected
		assert any_field_text_if(holder) == expected
		assert any_field_text_match(holder) == expected
	}
	assert any_text_match(none) == 'none'
	assert any_field_text_match(UnwrapHolder{ plain: 1 }) == 'none'
}

fn sum_text_if(a ?UnwrapSum) string {
	if a != none {
		if a is int {
			return 'int ${a} ${a:4}|'
		}
		if a is string {
			return 'string ${a} ${a:4}|'
		}
		if a is UnwrapColor {
			return 'enum ${a}'
		}
		if a is UnwrapCat {
			return 'struct ${a}'
		}
		if a is UnwrapInner {
			if a is f64 {
				return 'f64 ${a} ${a:.2f}'
			}
			return 'inner ${a}'
		}
	}
	return 'none'
}

fn sum_text_match(a ?UnwrapSum) string {
	if a != none {
		return match a {
			int {
				'int ${a} ${a:4}|'
			}
			string {
				'string ${a} ${a:4}|'
			}
			UnwrapColor {
				'enum ${a}'
			}
			UnwrapCat {
				'struct ${a}'
			}
			UnwrapInner {
				match a {
					f64 { 'f64 ${a} ${a:.2f}' }
					bool { 'inner UnwrapInner(${a})' }
				}
			}
		}
	}
	return 'none'
}

fn sum_field_text_match(h UnwrapHolder) string {
	if h.sum != none {
		return match h.sum {
			int { 'int ${h.sum} ${h.sum:4}|' }
			string { 'string ${h.sum} ${h.sum:4}|' }
			UnwrapColor { 'enum ${h.sum}' }
			UnwrapCat { 'struct ${h.sum}' }
			UnwrapInner { 'inner ${h.sum}' }
		}
	}
	return 'none'
}

fn test_interpolate_variant_of_unwrapped_option_of_sum_type() {
	cat := "struct UnwrapCat{\n    name: 'tom'\n}"
	values := [UnwrapSum(5), 's', UnwrapColor.green, UnwrapCat{'tom'}]
	for i, expected in ['int 5    5|', 'string s    s|', 'enum green', cat] {
		assert sum_text_if(values[i]) == expected
		assert sum_text_match(values[i]) == expected
		assert sum_field_text_match(UnwrapHolder{ plain: 1, sum: values[i] }) == expected
	}
	half := UnwrapSum(UnwrapInner(1.5))
	assert sum_text_if(half) == 'f64 1.5 1.50'
	assert sum_text_match(half) == 'f64 1.5 1.50'
	assert sum_field_text_match(UnwrapHolder{ plain: 1, sum: half }) == 'inner UnwrapInner(1.5)'
	yes := UnwrapSum(UnwrapInner(true))
	assert sum_text_if(yes) == 'inner UnwrapInner(true)'
	assert sum_text_match(yes) == 'inner UnwrapInner(true)'
	assert sum_text_match(none) == 'none'
}

interface UnwrapNamed {
	name string
}

// UnwrapSolo is a variant of no sum type, UnwrapShared is one of a sum type that the
// tested option has nothing to do with.
struct UnwrapSolo {
	name  string
	extra string
}

struct UnwrapShared {
	name  string
	extra string
}

type UnwrapUnrelated = UnwrapShared | int

struct UnwrapNone {
	id int
}

fn solo_nested(a ?UnwrapAny) string {
	if a != none {
		if a is UnwrapNamed {
			if a is UnwrapSolo {
				return '${a.name}:${a.extra}'
			}
			return 'named:${a.name}'
		}
		return 'unnamed'
	}
	return 'none'
}

fn solo_chained(a ?UnwrapAny) string {
	if a != none && a is UnwrapNamed && a is UnwrapSolo && a.extra.len > 0 {
		return '${a.name}:${a.extra}'
	}
	return 'no'
}

fn solo_inner_chained(a ?UnwrapAny) string {
	if a != none {
		if a is UnwrapNamed && a is UnwrapSolo {
			return '${a.name}:${a.extra}'
		}
	}
	return 'no'
}

fn solo_match(a ?UnwrapAny) string {
	if a != none {
		if a is UnwrapNamed {
			return match a {
				UnwrapSolo { '${a.name}:${a.extra}' }
				else { 'other' }
			}
		}
	}
	return 'no'
}

fn solo_as(a ?UnwrapAny) string {
	if a != none {
		if a is UnwrapNamed {
			return (a as UnwrapSolo).extra
		}
	}
	return 'no'
}

fn shared_nested(a ?UnwrapAny) string {
	if a != none {
		if a is UnwrapNamed {
			if a is UnwrapShared {
				return '${a.name}:${a.extra}'
			}
			return 'named:${a.name}'
		}
		return 'unnamed'
	}
	return 'none'
}

fn shared_chained(a ?UnwrapAny) string {
	if a != none && a is UnwrapNamed && a is UnwrapShared && a.extra.len > 0 {
		return '${a.name}:${a.extra}'
	}
	return 'no'
}

fn shared_inner_chained(a ?UnwrapAny) string {
	if a != none {
		if a is UnwrapNamed && a is UnwrapShared {
			return '${a.name}:${a.extra}'
		}
	}
	return 'no'
}

fn shared_match(a ?UnwrapAny) string {
	if a != none {
		if a is UnwrapNamed {
			return match a {
				UnwrapShared { '${a.name}:${a.extra}' }
				else { 'other' }
			}
		}
	}
	return 'no'
}

fn shared_as(a ?UnwrapAny) string {
	if a != none {
		if a is UnwrapNamed {
			return (a as UnwrapShared).extra
		}
	}
	return 'no'
}

fn solo_field_nested(h UnwrapHolder) string {
	if h.value != none {
		if h.value is UnwrapNamed {
			if h.value is UnwrapSolo {
				return '${h.value.name}:${h.value.extra}'
			}
			return 'named:${h.value.name}'
		}
		return 'unnamed'
	}
	return 'none'
}

fn solo_field_chained(h UnwrapHolder) string {
	if h.value != none && h.value is UnwrapNamed && h.value is UnwrapSolo && h.value.extra.len > 0 {
		return '${h.value.name}:${h.value.extra}'
	}
	return 'no'
}

fn solo_field_inner_chained(h UnwrapHolder) string {
	if h.value != none {
		if h.value is UnwrapNamed && h.value is UnwrapSolo {
			return '${h.value.name}:${h.value.extra}'
		}
	}
	return 'no'
}

fn solo_field_match(h UnwrapHolder) string {
	if h.value != none {
		if h.value is UnwrapNamed {
			return match h.value {
				UnwrapSolo { '${h.value.name}:${h.value.extra}' }
				else { 'other' }
			}
		}
	}
	return 'no'
}

fn solo_field_as(h UnwrapHolder) string {
	if h.value != none {
		if h.value is UnwrapNamed {
			return (h.value as UnwrapSolo).extra
		}
	}
	return 'no'
}

fn shared_field_nested(h UnwrapHolder) string {
	if h.value != none {
		if h.value is UnwrapNamed {
			if h.value is UnwrapShared {
				return '${h.value.name}:${h.value.extra}'
			}
			return 'named:${h.value.name}'
		}
		return 'unnamed'
	}
	return 'none'
}

fn shared_field_chained(h UnwrapHolder) string {
	if h.value != none && h.value is UnwrapNamed && h.value is UnwrapShared && h.value.extra.len > 0 {
		return '${h.value.name}:${h.value.extra}'
	}
	return 'no'
}

fn shared_field_inner_chained(h UnwrapHolder) string {
	if h.value != none {
		if h.value is UnwrapNamed && h.value is UnwrapShared {
			return '${h.value.name}:${h.value.extra}'
		}
	}
	return 'no'
}

fn shared_field_match(h UnwrapHolder) string {
	if h.value != none {
		if h.value is UnwrapNamed {
			return match h.value {
				UnwrapShared { '${h.value.name}:${h.value.extra}' }
				else { 'other' }
			}
		}
	}
	return 'no'
}

fn shared_field_as(h UnwrapHolder) string {
	if h.value != none {
		if h.value is UnwrapNamed {
			return (h.value as UnwrapShared).extra
		}
	}
	return 'no'
}

// A test after `a is OtherInterface` still reads the payload of the unwrapped option.
fn test_struct_test_after_interface_test_on_unwrapped_option() {
	_ := UnwrapUnrelated(1)
	solo := UnwrapAny(UnwrapSolo{'ann', 'x'})
	shared := UnwrapAny(UnwrapShared{'bob', 'y'})
	unnamed := UnwrapAny(UnwrapNone{1})
	assert solo_nested(solo) == 'ann:x'
	assert solo_field_nested(UnwrapHolder{ plain: 1, value: solo }) == 'ann:x'
	assert solo_nested(shared) == 'named:bob'
	assert solo_field_nested(UnwrapHolder{ plain: 1, value: shared }) == 'named:bob'
	assert solo_chained(solo) == 'ann:x'
	assert solo_field_chained(UnwrapHolder{ plain: 1, value: solo }) == 'ann:x'
	assert solo_chained(shared) == 'no'
	assert solo_field_chained(UnwrapHolder{ plain: 1, value: shared }) == 'no'
	assert solo_inner_chained(solo) == 'ann:x'
	assert solo_field_inner_chained(UnwrapHolder{ plain: 1, value: solo }) == 'ann:x'
	assert solo_inner_chained(shared) == 'no'
	assert solo_field_inner_chained(UnwrapHolder{ plain: 1, value: shared }) == 'no'
	assert solo_match(solo) == 'ann:x'
	assert solo_field_match(UnwrapHolder{ plain: 1, value: solo }) == 'ann:x'
	assert solo_match(shared) == 'other'
	assert solo_field_match(UnwrapHolder{ plain: 1, value: shared }) == 'other'
	assert solo_as(solo) == 'x'
	assert solo_field_as(UnwrapHolder{ plain: 1, value: solo }) == 'x'
	assert solo_nested(unnamed) == 'unnamed'
	assert solo_nested(none) == 'none'
	assert solo_chained(none) == 'no'
	assert shared_nested(shared) == 'bob:y'
	assert shared_field_nested(UnwrapHolder{ plain: 1, value: shared }) == 'bob:y'
	assert shared_nested(solo) == 'named:ann'
	assert shared_field_nested(UnwrapHolder{ plain: 1, value: solo }) == 'named:ann'
	assert shared_chained(shared) == 'bob:y'
	assert shared_field_chained(UnwrapHolder{ plain: 1, value: shared }) == 'bob:y'
	assert shared_chained(solo) == 'no'
	assert shared_field_chained(UnwrapHolder{ plain: 1, value: solo }) == 'no'
	assert shared_inner_chained(shared) == 'bob:y'
	assert shared_field_inner_chained(UnwrapHolder{ plain: 1, value: shared }) == 'bob:y'
	assert shared_inner_chained(solo) == 'no'
	assert shared_field_inner_chained(UnwrapHolder{ plain: 1, value: solo }) == 'no'
	assert shared_match(shared) == 'bob:y'
	assert shared_field_match(UnwrapHolder{ plain: 1, value: shared }) == 'bob:y'
	assert shared_match(solo) == 'other'
	assert shared_field_match(UnwrapHolder{ plain: 1, value: solo }) == 'other'
	assert shared_as(shared) == 'y'
	assert shared_field_as(UnwrapHolder{ plain: 1, value: shared }) == 'y'
	assert shared_nested(unnamed) == 'unnamed'
	assert shared_nested(none) == 'none'
	assert shared_chained(none) == 'no'
}
