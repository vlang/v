module c

import os
import v.markused
import v.parser
import v.pref
import v.transform
import v.types

const pcp_expr_program = r"
struct Point {
	x int
	y int
}

fn add(a int, b int) int {
	return a + b
}

fn main() {
	a := 2
	b := 3
	c := 4
	_ = (a + b) * c
	_ = a + b * c
	_ = a - (b - c)
	_ = (a - b) - c
	_ = -a + b
	_ = !(a > b) && c > a
	_ = f32(a) + 1.5
	_ = u8(b) & 0xff
	p := Point{x: 1, y: 2}
	_ = p
	arr := [1, 2, 3]
	_ = arr
	m := {'one': 1, 'two': 2}
	_ = m
	s := 'value=${a}'
	_ = s
	_ = add(a, b)
}
"

const pcp_stmt_program = r"
fn classify(n int) string {
	if n < 0 {
		return 'neg'
	} else if n == 0 {
		return 'zero'
	}
	return 'pos'
}

fn label(n int) string {
	match n {
		0 { return 'zero' }
		1...5 { return 'small' }
		else { return 'big' }
	}
}

fn main() {
	mut total := 0
	for i in 0 .. 10 {
		if i % 2 == 0 {
			continue
		}
		total += i
	}
	for x in [1, 2, 3] {
		total += x
	}
	m := {'a': 1, 'b': 2}
	for k, v in m {
		total += v + k.len
	}
	mut j := 0
	for j < 3 {
		j++
	}
	word := 'x'
	match word {
		'x' { total++ }
		else { total-- }
	}
	_ = total
	_ = classify(1)
	_ = label(3)
}
"

const pcp_generic_program = r"
struct Box[T] {
	value T
}

fn pick[T](a T, b T) T {
	return a
}

fn maybe(flag bool) ?int {
	if flag {
		return 1
	}
	return none
}

fn main() {
	$if windows {
		println('windows')
	} $else {
		println('other')
	}
	b := Box[string]{value: 's'}
	_ = b
	i := Box[int]{value: 1}
	_ = i
	_ = pick[int](1, 2)
	_ = pick[string]('a', 'b')
	_ = maybe(true) or { 0 }
}
"

const pcp_ifexpr_program = r"
fn choose(n int) int {
	return match n {
		0 { 10 }
		1 { 20 }
		else { 30 }
	}
}

fn pick_if(flag bool) int {
	return if flag { 1 } else { 2 }
}

fn main() {
	_ = choose(1)
	_ = pick_if(true)
	x := if true { 'a' } else { 'b' }
	_ = x
	y := match 2 {
		1 { 'one' }
		else { 'many' }
	}
	_ = y
}
"

const pcp_cast_program = r"
type MyInt = int

enum Color {
	red
	green
}

fn main() {
	a := 1
	b := 2
	_ = int(f32(a) * 2.0)
	_ = &a
	_ = *(&a)
	_ = MyInt(b)
	_ = unsafe { Color(1) }
	_ = a << 2 | b & 3
	_ = (a + b) * (a - b)
	_ = a == b || a != b && b > 0
}
"

const pcp_sum_program = r"
type Shape = Circle | Square

struct Circle {
	radius int
}

struct Square {
	side int
}

fn area(s Shape) int {
	return match s {
		Circle { s.radius * s.radius * 3 }
		else { 0 }
	}
}

fn describe(s Shape) string {
	if s is Circle {
		return 'circle'
	}
	return 'other'
}

fn main() {
	s := Shape(Circle{radius: 2})
	_ = area(s)
	_ = describe(s)
}
"

const pcp_ops_program = r"
struct Counter {
mut:
	value int
}

fn (mut c Counter) bump(by int) {
	c.value += by
}

fn main() {
	mut nums := [3, 1, 2]
	nums << 4
	nums.sort()
	_ = nums[0]
	_ = nums[1..3]
	_ = nums.len
	mut m := map[string]int{}
	m['a'] = 1
	_ = m['a'] or { 0 }
	mut c := Counter{}
	c.bump(2)
	_ = c.value
	s := 'abc'
	_ = s[1]
	_ = s.to_upper()
	_ = 'value: ${c.value:5}'
	_ = '${1.5:.2f}'
	_ = '${255:08x}'
	defer {
		println('done')
	}
	double := fn (x int) int {
		return x * 2
	}
	_ = double(3)
}
"

// pcp_generate runs source through the real front end and C generator, the way
// gen_with_used_options is driven for a normal build.
fn pcp_generate(source string) string {
	target := pref.host_target()
	path := os.join_path(os.vtmp_dir(), 'pcp_program_${os.getpid()}.v')
	os.write_file(path, source) or { panic(err) }
	defer { os.rm(path) or {} }
	mut prefs := pref.new_preferences()
	prefs.target = target
	mut p := parser.Parser.new(prefs)
	mut ast := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(ast)
	tc.collect(ast)
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	transform.transform(mut ast, &tc)
	tc.annotate_types()
	used_fns := markused.mark_used(ast, tc)
	mut g := FlatGen.new()
	g.set_target(target)
	return g.gen_with_used_options(ast, used_fns, &tc, true)
}

// pcp_assert_fragments checks every fragment against the generated C and names
// the first one that is absent.
fn pcp_assert_fragments(generated string, fragments []string) {
	for fragment in fragments {
		assert generated.contains(fragment), 'missing fragment: ${fragment}'
	}
}

fn test_pcp_expression_precedence_casts_and_literals() {
	generated := pcp_generate(pcp_expr_program)
	$if windows {
		assert generated.contains('int wmain(int argc, wchar_t** argv) {')
	} $else {
		assert generated.contains('int main(int argc, char** argv) {')
	}
	pcp_assert_fragments(generated, [
		// Parentheses follow the source precedence, not the operand order.
		'(void)((a + b) * c);',
		'(void)(a + (b * c));',
		'(void)(a - (b - c));',
		'(void)((a - b) - c);',
		'(void)(-a + b);',
		'(void)(!(a > b) && (c > a));',
		// Casts of float and narrow integer expressions.
		'(void)((float)((float)(a)) + (float)(1.5));',
		'(void)((u8)(b) & 0xff);',
		// Struct, array, map and interpolation literals.
		'main__Point p = (main__Point){.x = 1, .y = 2};',
		'struct main__Point {',
		'Array arr = new_array_from_c_array(3, 3, sizeof(i64), (i64[3]){1, 2, 3});',
		'new_map(sizeof(string), sizeof(i64), __internal_symbol_ms())',
		'map__set(&',
		'string_plus_many(2, __j0)',
		'v_i64_buf((i64)(a), 10, __j0_n1)',
		'(void)(add(a, b));',
	])
}

fn test_pcp_statement_if_match_and_loops() {
	generated := pcp_generate(pcp_stmt_program)
	pcp_assert_fragments(generated, [
		// if / else if chains.
		'if (n < 0) {',
		'} else if (n == 0) {',
		// A match range arm becomes a pair of comparisons.
		'} else if ((n >= 1) && (n <= 5)) {',
		// A match on strings compares with string__eq.
		'if (string__eq(word, ',
		// Range for with a hoisted index, and a condition-only for as while.
		'i64 i = 0;',
		'for (; i < 10; i++) {',
		'if ((i % 2) == 0) {',
		'continue;',
		'while (j < 3) {',
		// for over a fixed array literal, and over a map with key and value.
		'memmove(__Il_0, (i64[]){1, 2, 3}, sizeof(__Il_0));',
		'i64 x = __Il_0[v_fixed_index(__Fi_1, 3)];',
		'for (int __mi_0 = 0; __mi_0 < (',
		'string k = *(string*)(',
		'i64 v = *(i64*)(',
		'total += v + k.len;',
	])
}

fn test_pcp_comptime_branches_and_generic_instantiations() {
	generated := pcp_generate(pcp_generic_program)
	$if windows {
		assert generated.contains('"windows"')
		assert !generated.contains('"other"')
	} $else {
		assert generated.contains('"other"')
		assert !generated.contains('"windows"')
	}
	pcp_assert_fragments(generated, [
		// Both instantiations of a generic struct and of a generic function.
		'main__Box_string b = (main__Box_string){.value = ',
		'main__Box_int i = (main__Box_int){.value = 1};',
		'pick_T_v_int(1, 2)',
		'pick_T_string(',
		// The option return and its `or` unwrap.
		'= maybe(true);',
		'if (__Oo_0.ok) {',
		'__Ov_1 = __Oo_0.value;',
		'__Ov_1 = 0;',
	])
}

fn test_pcp_if_and_match_expressions() {
	generated := pcp_generate(pcp_ifexpr_program)
	pcp_assert_fragments(generated, [
		// match used as a return value.
		'if (n == 0) {',
		'return 10;',
		'} else if (n == 1) {',
		'return 20;',
		'return 30;',
		// if used as a return value.
		'if (flag) {',
		'return 1;',
		'return 2;',
		// if and match as assigned expressions.
		'string __Iv_0 = {0};',
		'if (true) {',
		'string __match_val_1 = {0};',
		'if (2 == 1) {',
	])
}

fn test_pcp_casts_aliases_and_bit_operations() {
	generated := pcp_generate(pcp_cast_program)
	pcp_assert_fragments(generated, [
		'(void)((i64)((float)((float)(a)) * (float)(2.0)));',
		'(void)(&a);',
		'(void)(*(&a));',
		// An alias cast keeps the underlying C type, an enum cast its backing type.
		'(void)((i64)(b));',
		'(void)((int)(1));',
		// Shift, or and and nest by precedence.
		'<< (2)',
		'| (b & 3)',
		'(void)((a + b) * (a - b));',
		'(void)((a == b) || ((a != b) && (b > 0)));',
	])
}

fn test_pcp_sum_type_match_and_smartcast() {
	generated := pcp_generate(pcp_sum_program)
	pcp_assert_fragments(generated, [
		'Shape s = (Shape){.typ = 1, .Circle = (main__Circle){.radius = 2}};',
		// A match arm tests the tag and accesses the variant field.
		'if (((*s)).typ == 1) {',
		'return ((*s).Circle.radius * (*s).Circle.radius) * 3;',
		// `is` uses the same tag test, and by-value sum arguments pass by address.
		'string describe(Shape* s) {',
		'(void)(area(&(Shape[]){s}[0]));',
		'(void)(describe(&(Shape[]){s}[0]));',
	])
}

fn test_pcp_array_map_and_method_operations() {
	generated := pcp_generate(pcp_ops_program)
	pcp_assert_fragments(generated, [
		// Append, sort, index and slice on an array value.
		'_v_ap(i64, (&nums), (__Av_0));',
		'v_array_sort_int(&nums);',
		'(void)((*(i64*)array_get(nums, 0)));',
		'array_slice(',
		// Map set, and a map lookup unwrapped by an or block.
		'map__set(&m, &',
		'map__get_check(&m, &',
		'!= V_NULL',
		// A mut method receiver, a string index, and formatted interpolation.
		'Counter__bump(&c, 2);',
		'(void)(string__at(s, 1));',
		'v_numeric_pad_buf(v_i64_buf((i64)(c.value), 10,',
		', 5, 0,',
		'(void)(v_f64_fixed(1.5, 2));',
		'(void)(v_string_zpad(strconv__format_int((i64)(255), 16), 8));',
		// An anonymous function gets its own emitted body and function value.
		'v_double = __anon_fn_0;',
		'(void)(v_double(3));',
	])
}
