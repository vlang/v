type NameValue = NamedValue | NameFlag

struct NamedValue {
	is_name bool
	name    string
}

struct NameFlag {
	field2 bool
}

fn test_autocast_in_if_conds_fields() {
	s := NameValue(NamedValue{
		is_name: true
		name:    'bob'
	})

	if s is NamedValue && s.is_name && s.name == 'bob' {
		println('ok')
		assert true
	} else {
		assert false
	}
}

type InfoValue = InfoRecord | OtherInfo

struct Info {
	name string
}

struct InfoRecord {
	is_info bool
	info    Info
}

struct OtherInfo {
	field2 string
}

fn get_name(name string) string {
	return name
}

fn test_autocast_in_if_conds_nested_field_argument() {
	s := InfoValue(InfoRecord{
		is_info: false
		info:    Info{'foo'}
	})

	if s is InfoRecord && !s.is_info && get_name(s.info.name) == 'foo' {
		println('ok')
		assert true
	} else {
		assert false
	}
}

fn record_name(s1 InfoRecord) string {
	return s1.info.name
}

fn test_autocast_in_if_conds_variant_argument() {
	s := InfoValue(InfoRecord{
		is_info: false
		info:    Info{'foo'}
	})

	if s is InfoRecord && !s.is_info && record_name(s) == 'foo' {
		println('ok')
		assert true
	} else {
		assert false
	}
}

type NodeValue = NodeRecord | OtherInfo

struct Node {
	left NodeValue
}

struct NodeRecord {
	is_info bool
	info    Info
}

fn (s1 NodeRecord) is_info() bool {
	return s1.is_info
}

fn test_autocast_in_if_conds_selector_field_argument() {
	node := Node{
		left: NodeValue(NodeRecord{
			is_info: false
			info:    Info{'foo'}
		})
	}

	a := 22

	if a > 0 && node.left is NodeRecord && !node.left.is_info && get_name(node.left.info.name) == 'foo'
		&& !node.left.is_info() {
		println('ok')
		assert true
	} else {
		assert false
	}
}

fn node_record_name(s1 NodeRecord) string {
	return s1.info.name
}

fn test_autocast_in_if_conds_selector_variant_argument() {
	node := Node{
		left: NodeValue(NodeRecord{
			is_info: false
			info:    Info{'foo'}
		})
	}

	a := 22

	if a > 0 && node.left is NodeRecord && !node.left.is_info && node_record_name(node.left) == 'foo'
		&& !node.left.is_info() {
		println('ok')
		assert true
	} else {
		assert false
	}
}

const cast_result_text = 'abcdefghijklmnopqrstuvwxyz'
const cast_result_number = 1234567890

struct TextResult {
	s1 string = cast_result_text
}

struct NumberResult {
	s2 int = cast_result_number
}

type CallResult = TextResult | NumberResult

fn test_as_cast_with_sumtype_fn_result() {
	a := [CallResult(TextResult{}), CallResult(NumberResult{})]
	v1 := a.first() as TextResult
	assert v1.s1 == cast_result_text
	assert (a.first() as TextResult).s1 == cast_result_text
	v2 := a.last() as NumberResult
	assert v2.s2 == cast_result_number
	assert (a.last() as NumberResult).s2 == cast_result_number
}

fn test_is_expr_with_sumtype_fn_result() {
	a := [CallResult(TextResult{}), CallResult(NumberResult{})]
	assert a.first() is TextResult
	assert a.last() is NumberResult
}

struct Foo {
mut:
	x int
}

struct Bar {
mut:
	y int
}

type Foobar = Bar | Foo

fn test_as_cast_selector() {
	mut bar := Foobar(Bar{
		y: 123
	})
	assert (bar as Bar).y == 123
}

struct AssertAsCastPayload {
	vals []string
}

struct AssertAsCastOther {}

type AssertAsCastSum = AssertAsCastOther | AssertAsCastPayload

fn assert_as_cast_sum() AssertAsCastSum {
	return AssertAsCastPayload{
		vals: ['foo', 'bar']
	}
}

fn assert_as_cast_sums() []AssertAsCastSum {
	return [
		AssertAsCastOther{},
		AssertAsCastPayload{
			vals: ['foo', 'bar']
		},
	]
}

fn test_assert_selector_after_as_cast_is_codegen_safe() {
	assert (assert_as_cast_sum() as AssertAsCastPayload).vals == ['foo', 'bar']
}

fn test_assert_selector_after_filtered_as_cast_is_codegen_safe() {
	assert (assert_as_cast_sums().filter(it is AssertAsCastPayload)[0] as AssertAsCastPayload).vals == [
		'foo',
		'bar',
	]
}

type ParseRes = Result[[]Token, ParseErr]

struct Token {}

struct ParseErr {}

type Opt[T] = None[T] | Some[T]

struct None[T] {}

struct Some[T] {
	value T
}

type Result[T, U] = Err[U] | Ok[T]

struct Ok[T] {
	value T
}

struct Err[U] {
	value U
}

fn test_cast_alias_to_generic_type_from_smartcasted_wrapper() {
	r := Opt[ParseRes](Some[ParseRes]{
		value: ParseRes(Ok[[]Token]{
			value: [Token{}]
		})
	})
	match r {
		Some[ParseRes] {
			rx := Result[[]Token, ParseErr](r)
			match rx {
				Ok[[]Token] {
					assert rx.value.len == 1
				}
				Err[ParseErr] {
					assert false
				}
			}
		}
		None[ParseRes] {
			assert false
		}
	}
}

// Casting a string rvalue (a slice or a concatenation) into a sumtype must
// materialize the rvalue into a temporary before taking its address, otherwise
// cgen emits `&<rvalue>` which strict C compilers reject. See issue #27548.
type Value = int | string

fn slice(s string) Value {
	return Value(s[1..3])
}

fn paren_slice(s string) Value {
	// `is_lvalue()` recurses through parentheses, so a parenthesized slice must
	// also be materialized via ADDR.
	return Value((s[1..3]))
}

fn slice_len(s string) Value {
	// a selector read rooted in a slice rvalue (`(s[a..b]).len`) is still an
	// rvalue; `is_lvalue()` recurses through selectors, so it must use ADDR too.
	return Value((s[1..3]).len)
}

struct SliceItem {
	name string
}

fn slice_elem_field(arr []SliceItem) Value {
	// an index + selector read rooted in an array-slice rvalue.
	return Value(arr[1..3][0].name)
}

fn concat(a string, b string) Value {
	return Value(a + b)
}

fn test_string_slice_cast_to_sumtype() {
	v := slice('hello')
	assert v is string
	assert (v as string) == 'el'
}

fn test_string_paren_slice_cast_to_sumtype() {
	v := paren_slice('hello')
	assert v is string
	assert (v as string) == 'el'
}

fn test_int_slice_len_cast_to_sumtype() {
	v := slice_len('hello')
	assert v is int
	assert (v as int) == 2
}

fn test_string_slice_elem_field_cast_to_sumtype() {
	v := slice_elem_field([SliceItem{'a'}, SliceItem{'b'}, SliceItem{'c'}, SliceItem{'d'}])
	assert v is string
	assert (v as string) == 'b'
}

fn test_string_concat_cast_to_sumtype() {
	v := concat('foo', 'bar')
	assert v is string
	assert (v as string) == 'foobar'
}

struct S1 {
	s1 string = 'abc'
}

struct Empty {
}

type Sum = Empty | S1

fn test_as_cast_already_smartcast_sumtype() {
	a := Sum(S1{})
	if a is S1 {
		println('if expr: ${a.s1}')
		assert a.s1 == 'abc'
		v1 := a as S1
		println('if expr (as cast): ${v1.s1}')
		assert v1.s1 == 'abc'
	}

	match a {
		S1 {
			println('match expr: ${a.s1}')
			assert a.s1 == 'abc'
			v1 := a as S1
			println('match expr (as cast): ${v1.s1}')
			assert v1.s1 == 'abc'
		}
		else {}
	}
}

struct Chacabum {
	a int
}

type SumType = Chacabum | int | string

fn (a SumType) cast_to[T]() T {
	return a as T
}

fn test_cast_to_generics() {
	assert SumType(1).cast_to[int]() == 1
	assert SumType('la').cast_to[string]() == 'la'
	assert SumType(Chacabum{}).cast_to[Chacabum]() == Chacabum{}
}

struct Ipv4 {
	address [4]u8
}

struct Ipv6 {
	address [16]u8
}

type Address = Ipv4 | Ipv6

fn test_cast_sumtype_fixed_array() {
	address := Address(Ipv4{
		address: [u8(192), 168, 1, 1]!
	})

	assert address == Address(Ipv4{
		address: [u8(192), 168, 1, 1]!
	})
}
