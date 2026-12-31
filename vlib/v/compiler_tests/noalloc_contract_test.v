import arrays.parallel
import math
import os
import runtime
import v.cmdexec

enum NoallocBatch {
	standard
	generic_rejections
	standalone
}

struct NoallocCase {
	name     string
	accepted bool
	batch    NoallocBatch
	source   string
}

fn test_noalloc_contracts_in_build_and_check() {
	root := os.join_path(os.vtmp_dir(), 'noalloc_contracts_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	cases := [
		NoallocCase{
			name:     'atomic_compare_exchange'
			accepted: true
			batch:    .standalone
			source:   'import sync.stdatomic\n@[noalloc]\nfn handler(p &u64) bool { return stdatomic.compare_and_swap_u64(p, 0, 1) }\nfn main() { mut v := u64(0); assert handler(&v); assert v == 1 }\n'
		}
		NoallocCase{
			name:     'untrusted_atomic_declaration'
			accepted: false
			batch:    .standalone
			source:   '@[noalloc]\nfn C.atomic_compare_exchange_strong_u64(voidptr, voidptr, u64) bool\n\n@[noalloc]\nfn handler(p &u64) bool {\n	mut current := u64(0)\n	return C.atomic_compare_exchange_strong_u64(p, &current, 1)\n}\n\nfn main() {}\n'
		}
		NoallocCase{
			name:     'boolean_comparisons'
			accepted: true
			source:   '@[noalloc]\nfn handler(x int) bool { return (x > 3 && x < 9) || x == 0 }\nfn main() { assert handler(5) }\n'
		}
		NoallocCase{
			name:     'boolean_allocating_operand'
			accepted: false
			source:   'fn allocate() bool { return [1, 2].len > 0 }\n@[noalloc]\nfn handler(x bool) bool { return x && allocate() }\nfn main() { _ = handler(true) }\n'
		}
		NoallocCase{
			name:     'chained_arithmetic'
			accepted: true
			source:   '@[noalloc]\nfn handler(a int, b int, c int) int { return a * b + c - a }\nfn main() { assert handler(2, 3, 4) == 8 }\n'
		}
		NoallocCase{
			name:     'chained_field_arithmetic_in_cast'
			accepted: true
			source:   'struct P { x f64; y f64 }\n@[noalloc]\nfn handler(a P, b P) int { return int(a.x * b.x + a.y * b.y) }\nfn main() { assert handler(P{1, 2}, P{3, 4}) == 11 }\n'
		}
		NoallocCase{
			name:     'chained_arithmetic_comparison'
			accepted: true
			source:   '@[noalloc]\nfn handler(a f32, b f32, c f32) bool { return (a + b) * c < a - b - c }\nfn main() { assert handler(1, 2, -3) }\n'
		}
		NoallocCase{
			name:     'chained_arithmetic_with_literals'
			accepted: true
			source:   '@[noalloc]\nfn handler(a f64, b f64) f64 { return a * 2 + b * 0.5 - 1 + (b - 3.0) * (a + 1) }\nfn main() { assert handler(1.0, 2.0) == 0.0 }\n'
		}
		NoallocCase{
			name:     'chained_literal_left_alias_operator'
			accepted: false
			source:   'type Meters = f64\nfn (a Meters) + (b Meters) Meters { x := [1, 2, 3]; return Meters(f64(a) - f64(b) - f64(x.len)) }\n@[noalloc]\nfn handler(m Meters) Meters { return 1 + m + m }\nfn main() { _ = handler(Meters(2)) }\n'
		}
		NoallocCase{
			name:     'chained_literal_left_int_alias_operator'
			accepted: false
			source:   'type Id = int\nfn (a Id) * (b Id) Id { x := [1, 2, 3]; return Id(int(a) + int(b) + x.len) }\n@[noalloc]\nfn handler(m Id) Id { return 2 * m * m }\nfn main() { _ = handler(Id(2)) }\n'
		}
		NoallocCase{
			name:     'chained_string_concatenation'
			accepted: false
			source:   "@[noalloc]\nfn handler(a string, b string, c string) string { return a + b + c }\nfn main() { _ = handler('a', 'b', 'c') }\n"
		}
		NoallocCase{
			name:     'chained_struct_operator'
			accepted: false
			source:   'struct P { x []int }\nfn (a P) + (b P) P { mut x := a.x.clone(); x << b.x; return P{x} }\n@[noalloc]\nfn handler(a P, b P, c P) int { return (a + b + c).x.len }\nfn main() { _ = handler(P{[1]}, P{[2]}, P{[3]}) }\n'
		}
		NoallocCase{
			name:     'chained_struct_comparison'
			accepted: false
			source:   'struct P { x []int }\nfn (a P) < (b P) bool { return a.x.clone().len < b.x.len }\n@[noalloc]\nfn handler(a P, b P, c bool) bool { return (a < b) == c }\nfn main() { _ = handler(P{[1]}, P{[2]}, true) }\n'
		}
		NoallocCase{
			name:     'const_fixed_array_index'
			accepted: true
			source:   "const tbl = ['a', 'b', 'c']!\n@[noalloc]\nfn lookup(i int) string { return tbl[i] }\nfn main() { assert lookup(1) == 'b' }\n"
		}
		NoallocCase{
			name:     'overridden_default'
			accepted: true
			source:   'fn allocating() int { return [1, 2].len }\nstruct Item { n int = allocating() }\n@[noalloc]\nfn handler() int { return Item{n: 3}.n }\nfn main() { assert handler() == 3 }\n'
		}
		NoallocCase{
			name:     'positional_overridden_default'
			accepted: true
			source:   'fn allocating() int { return [1, 2].len }\nstruct Item { n int = allocating() }\n@[noalloc]\nfn handler() int { return Item{3}.n }\nfn main() { assert handler() == 3 }\n'
		}
		NoallocCase{
			name:     'promoted_overridden_default'
			accepted: true
			source:   'fn allocating() int { return [1, 2].len }\nstruct Inner { n int = allocating() }\nstruct Outer { Inner }\n@[noalloc]\nfn handler() int { return Outer{n: 3}.n }\nfn main() { assert handler() == 3 }\n'
		}
		NoallocCase{
			name:     'promoted_uninitialized_default'
			accepted: false
			source:   'fn allocating() int { return [1, 2].len }\nstruct Inner { n int = allocating() }\nstruct Outer { Inner; other int }\n@[noalloc]\nfn handler() int { return Outer{other: 3}.n }\nfn main() { _ = handler() }\n'
		}
		NoallocCase{
			name:     'negative_int_default'
			accepted: true
			source:   'struct Item { n int = -1 }\n@[noalloc]\nfn handler() int { return Item{}.n }\nfn main() { assert handler() == -1 }\n'
		}
		NoallocCase{
			name:     'positive_int_default'
			accepted: true
			source:   'struct Item { n int = +1 }\n@[noalloc]\nfn handler() int { return Item{}.n }\nfn main() { assert handler() == +1 }\n'
		}
		NoallocCase{
			name:     'negative_float_default'
			accepted: true
			source:   'struct Item { n f64 = -1.5 }\n@[noalloc]\nfn handler() f64 { return Item{}.n }\nfn main() { assert handler() == -1.5 }\n'
		}
		NoallocCase{
			name:     'positive_float_default'
			accepted: true
			source:   'struct Item { n f64 = +1.5 }\n@[noalloc]\nfn handler() f64 { return Item{}.n }\nfn main() { assert handler() == +1.5 }\n'
		}
		NoallocCase{
			name:     'parenthesized_signed_default'
			accepted: true
			source:   'struct Item { n int = -(1) }\n@[noalloc]\nfn handler() int { return Item{}.n }\nfn main() { assert handler() == -(1) }\n'
		}
		NoallocCase{
			name:     'signed_allocating_default'
			accepted: false
			source:   'fn allocating() int { return [1, 2].len }\nstruct Item { n int = -allocating() }\n@[noalloc]\nfn handler() int { return Item{}.n }\nfn main() { _ = handler() }\n'
		}
		NoallocCase{
			name:     'signed_overloaded_allocating_default'
			accepted: false
			source:   'struct Value { n int }\nfn (a Value) + (b Value) Value { _ = [a.n, b.n].str(); return Value{n: a.n + b.n} }\nstruct Item { n int = -(Value{n: 1} + Value{n: 2}).n }\n@[noalloc]\nfn handler() int { return Item{}.n }\nfn main() { _ = handler() }\n'
		}
		NoallocCase{
			name:     'nil_default'
			accepted: true
			source:   'struct Span { base &u8 = unsafe { nil }; len int }\n@[noalloc]\nfn handler() Span { return Span{} }\nfn main() { _ = handler() }\n'
		}
		NoallocCase{
			name:     'nested_overridden_default'
			accepted: true
			source:   'fn allocating() int { return [1, 2].len }\nstruct Inner { n int = allocating() }\nstruct Outer { inner Inner }\n@[noalloc]\nfn handler() int { return Outer{inner: Inner{n: 3}}.inner.n }\nfn main() { assert handler() == 3 }\n'
		}
		NoallocCase{
			name:     'borrowed_string_view'
			accepted: true
			source:   "@[noalloc: strict]\nfn handler(s string, n int) string { view := unsafe { tos(s.str, n) }; return view }\nfn main() { assert handler('abc', 2) == 'ab' }\n"
		}
		NoallocCase{
			name:     'string_header_aggregate'
			accepted: true
			source:   "struct Item { text string }\n@[noalloc: strict]\nfn handler(s string) Item { return Item{text: s} }\nfn main() { assert handler('abc').text == 'abc' }\n"
		}
		NoallocCase{
			name:     'string_clone'
			accepted: false
			source:   "@[noalloc]\nfn handler(s string) string { return s.clone() }\nfn main() { _ = handler('abc') }\n"
		}
		NoallocCase{
			name:     'recursive'
			accepted: true
			source:   '@[noalloc]
fn factorial(n int) int { if n < 2 { return 1 }; return n * factorial(n - 1) }
fn main() { _ = factorial(5); _ = [1, 2, 3] }
'
		}
		NoallocCase{
			name:     'fixed_scalar'
			accepted: true
			source:   '@[noalloc]
fn scalar(n int) int { values := [1, 2, 3]!; return values[n % 3] }
fn main() { _ = scalar(0) }
'
		}
		NoallocCase{
			name:     'buffer_growth'
			accepted: true
			source:   '@[noalloc]
fn append(mut out []u8, value u8) { out << value }
fn main() { mut out := []u8{cap: 32}; append(mut out, 1) }
'
		}
		NoallocCase{
			name:     'strict_buffer'
			accepted: false
			source:   '@[noalloc: strict]
fn append(mut out []u8, value u8) { out << value }
fn main() { mut out := []u8{}; append(mut out, 1) }
'
		}
		NoallocCase{
			name:     'buffer_slice'
			accepted: false
			source:   '@[noalloc]
fn append(mut out []u8) { digits := [u8(1), 2, 3]!; out << digits[..] }
fn main() { mut out := []u8{}; append(mut out) }
'
		}
		NoallocCase{
			name:     'array_loop'
			accepted: false
			source:   '@[noalloc]
fn sum(a int, b int) int { mut n := 0; for value in [a, b, a + b] { n += value }; return n }
fn main() { _ = sum(1, 2) }
'
		}
		NoallocCase{
			name:     'fixed_storage_escape'
			accepted: false
			source:   'struct Slice { start int; len int }
struct Params { mut: n int; vals [8]Slice }
fn update(mut p Params) { p.n++ }
@[noalloc]
fn handler() int { mut p := Params{}; update(mut p); return p.n }
fn main() { _ = handler() }
'
		}
		NoallocCase{
			name:     'error_box'
			accepted: false
			source:   "fn parse(s string) !int { if s.len == 0 { return error('empty') }; return s.len }
@[noalloc]
fn handler() int { return parse('') or { 0 } }
fn main() { _ = handler() }
"
		}
		NoallocCase{
			name:     'bound_method'
			accepted: false
			source:   'struct App { base int }
fn (app &App) one(x int) int { return app.base + x }
@[noalloc]
fn handler(app &App) int { method := unsafe { app.one }; return method(1) }
fn main() { _ = handler(&App{base: 1}) }
'
		}
		NoallocCase{
			name:     'substring'
			accepted: false
			source:   "@[noalloc]
fn handler(text string) int { return text.all_after(' ').len }
fn main() { _ = handler('GET /users') }
"
		}
		NoallocCase{
			name:     'int_to_string'
			accepted: false
			source:   'fn middle(n int) int { return n.str().len }
@[noalloc]
fn handler(n int) int { return middle(n) }
fn main() { _ = handler(3) }
'
		}
		NoallocCase{
			name:     'own_promise'
			accepted: false
			source:   '@[noalloc]
fn leaf(n int) string { return n.str() }
@[noalloc]
fn handler() int { return leaf(3).len }
fn main() { _ = handler() }
'
		}
		NoallocCase{
			name:     'sum_return'
			accepted: false
			source:   'struct Item { n int }
type Value = Item | int
@[noalloc]
fn handler() Value { return Item{n: 1} }
fn main() { _ = handler() }
'
		}
		NoallocCase{
			name:     'callback_alias'
			accepted: false
			source:   'fn callback() int { return 1 }
fn invoke(f fn () int) int { callback := f; return callback() }
fn allocating() int { return [1, 2].len }
@[noalloc]
fn handler() int { return invoke(allocating) }
fn main() { _ = handler() }
'
		}
		NoallocCase{
			name:     'branch_before_panic'
			accepted: false
			source:   "@[noalloc]
fn handler(flag bool, text string) string { if flag { return text + text }; panic('stopped') }
fn main() { _ = handler(true, 'value') }
"
		}
		NoallocCase{
			name:     'generic_allocation'
			accepted: false
			batch:    .generic_rejections
			source:   'fn stringify[T](n T) string { return n.str() }
@[noalloc]
fn handler() int { return stringify[int](3).len }
fn main() { _ = handler() }
'
		}
		NoallocCase{
			name:     'unsupported_alias'
			accepted: false
			source:   '@[noalloc]
type Callback = fn () int
fn main() { _ = Callback(fn () int { return 1 }) }
'
		}
		NoallocCase{
			name:     'invalid_mode'
			accepted: false
			source:   '@[noalloc: invalid]
fn handler() int { return 1 }
fn main() { _ = handler() }
'
		}
		NoallocCase{
			name:     'foreign_contract'
			accepted: true
			source:   '@[noalloc]
fn C.pure_external(n int) int
@[noalloc]
fn handler() int { return C.pure_external(1) }
fn main() { _ = handler() }
'
		}
		NoallocCase{
			name:     'foreign_unknown'
			accepted: false
			source:   'fn C.external(n int) int
@[noalloc]
fn handler() int { return C.external(1) }
fn main() { _ = handler() }
'
		}
		NoallocCase{
			name:     'default_call'
			accepted: false
			source:   'fn allocating() int { return [1, 2].len }
struct Item { n int = allocating() }
@[noalloc]
fn handler() int { return Item{}.n }
fn main() { _ = handler() }
'
		}
		NoallocCase{
			name:     'terminal'
			accepted: true
			source:   '@[noalloc]
fn handler() { panic([1, 2].str()) }
fn main() { if false { handler() } }
'
		}
		NoallocCase{
			name:     'generic_root_pure'
			accepted: true
			source:   '@[noalloc]
fn identity[T](value T) T { return value }
fn main() { _ = identity[int](2) }
'
		}
		NoallocCase{
			name:     'generic_root_allocating'
			accepted: false
			batch:    .generic_rejections
			source:   '@[noalloc]
fn stringify[T](value T) string { return value.str() }
fn main() { _ = stringify[int](2) }
'
		}
		NoallocCase{
			name:     'interface_contract'
			accepted: false
			source:   '@[noalloc]
interface Shape { area() int }
fn main() {}
'
		}
		NoallocCase{
			name:     'foreign_only_invalid'
			accepted: false
			source:   '@[noalloc: invalid]
fn C.external_invalid_mode(n int) int
fn main() {}
'
		}
		NoallocCase{
			name:     'interface_field_assignment'
			accepted: false
			source:   'interface Shape { area() int }
struct Square { side int }
fn (s Square) area() int { return s.side * s.side }
struct Holder { mut: item Shape }
@[noalloc]
fn handler(mut h Holder) { h.item = Square{side: 2} }
fn main() { mut h := Holder{item: Square{side: 1}}; handler(mut h) }
'
		}
		NoallocCase{
			name:     'interface_buffer_append'
			accepted: false
			source:   'interface Shape { area() int }
struct Square { side int }
fn (s Square) area() int { return s.side * s.side }
@[noalloc]
fn handler(mut out []Shape) { out << Square{side: 2} }
fn main() { mut out := []Shape{}; handler(mut out) }
'
		}
		NoallocCase{
			name:     'callback_parameter_shadow'
			accepted: false
			source:   'fn callback() int { return 1 }
fn invoke(callback fn () int) int { return callback() }
fn allocating() int { return [1, 2].len }
@[noalloc]
fn handler() int { return invoke(allocating) }
fn main() { _ = handler() }
'
		}
		NoallocCase{
			name:     'callback_named_panic'
			accepted: false
			source:   'fn invoke(panic fn () int) int { return panic() }
fn allocating() int { return [1, 2].len }
@[noalloc]
fn handler() int { return invoke(allocating) }
fn main() { _ = handler() }
'
		}
		NoallocCase{
			name:     'fixed_default'
			accepted: false
			source:   'fn allocating() int { return [1, 2].len }\nstruct Inner { n int = allocating() }\n@[noalloc]\nfn handler() int { values := [2]Inner{}; return values[0].n }\nfn main() { _ = handler() }\n'
		}
		NoallocCase{
			name:     'nested_default'
			accepted: false
			source:   'fn allocating() int { return [1, 2].len }
struct Inner { n int = allocating() }
struct Outer { inner Inner }
@[noalloc]
fn handler() int { return Outer{}.inner.n }
fn main() { _ = handler() }
'
		},
		NoallocCase{
			name:     'scalar_struct'
			accepted: true
			source:   'struct Point { n int }
@[noalloc]
fn handler(n int) int { p := Point{n: n}; return p.n }
fn main() { _ = handler(1) }
'
		}
		NoallocCase{
			name:     'empty_function'
			accepted: true
			source:   '@[noalloc]
fn handler() {}
fn main() { handler() }
'
		}
		NoallocCase{
			name:     'read_byte_helper'
			accepted: true
			source:   'fn read(req []u8) u8 { return req[0] }
@[noalloc]
fn handler(req []u8) u8 { return read(req) }
fn main() { _ = handler([u8(1)]) }
'
		},
		NoallocCase{
			name:     'custom_operator'
			accepted: false
			source:   'struct Value { n int }
fn (a Value) + (b Value) Value {
    _ = [a.n, b.n].str()
    return Value{ n: a.n + b.n }
}
@[noalloc]
fn handler() int { return (Value{ n: 1 } + Value{ n: 2 }).n }
fn main() { _ = handler() }
'
		},
		NoallocCase{
			name:     'dereferenced_sum_assignment'
			accepted: false
			source:   'struct Item { n int }
type Value = Item | int
@[noalloc]
fn handler(out &Value) { unsafe { *out = Item{n: 1} } }
fn main() { mut out := Value(1); handler(&out) }
'
		},
		NoallocCase{
			name:     'growth_name_shadow'
			accepted: false
			source:   'fn array_push(mut out []u8, value u8) { _ = [value].len; out << value }
@[noalloc]
fn handler(mut out []u8, value u8) { array_push(mut out, value) }
fn main() { mut out := []u8{}; handler(mut out, 1) }
'
		},
		NoallocCase{
			name:     'bulk_self_append'
			accepted: false
			source:   '@[noalloc]\nfn handler(mut out []u8) { out << out }\nfn main() { mut out := [u8(1)]; handler(mut out) }\n'
		},
		NoallocCase{
			name:     'transitive_generic_pure'
			accepted: true
			source:   'fn identity[T](value T) T { return value }\n@[noalloc]\nfn handler(value int) int { return identity[int](value) }\nfn main() { _ = handler(1) }\n'
		},
		NoallocCase{
			name:     'range_loop_scalar_body'
			accepted: true
			source:   'struct Point { n int }\n@[noalloc]\nfn handler(n int) int { mut sum := 0; for i in 0 .. n { p := Point{n: i}; sum += p.n }; return sum }\nfn main() { _ = handler(2) }\n'
		},
		NoallocCase{
			name:     'callstyle_extra_argument'
			accepted: false
			source:   "@[noalloc('strict', 'unexpected')]\nfn handler() int { return 1 }\nfn main() { _ = handler() }\n"
		},
		NoallocCase{
			name:     'callstyle_named_argument'
			accepted: false
			source:   "@[noalloc(mode: 'strict')]\nfn handler() int { return 1 }\nfn main() { _ = handler() }\n"
		},
		NoallocCase{
			name:     'foreign_extra_argument'
			accepted: false
			source:   "@[noalloc('strict', 'unexpected')]\nfn C.external_extra_argument(n int) int\nfn main() {}\n"
		},
		NoallocCase{
			name:     'callstyle_strict_buffer'
			accepted: false
			source:   "@[noalloc('strict')]\nfn handler(mut out []u8) { out << u8(1) }\nfn main() { mut out := []u8{}; handler(mut out) }\n"
		},
		NoallocCase{
			name:     'alias_custom_operator'
			accepted: false
			source:   'type Value = int\nfn (a Value) + (b Value) Value { _ = [1, 2].len; return Value(int(a) + int(b)) }\n@[noalloc]\nfn handler(a Value, b Value) Value { return a + b }\nfn main() { _ = handler(Value(1), Value(2)) }\n'
		},
		NoallocCase{
			name:     'alias_compound_operator'
			accepted: false
			source:   'type Value = int\nfn (a Value) + (b Value) Value { _ = [1, 2].len; return Value(int(a) + int(b)) }\n@[noalloc]\nfn handler(a Value, b Value) Value { mut n := a; n += b; return n }\nfn main() { _ = handler(Value(1), Value(2)) }\n'
		},
		NoallocCase{
			name:     'allocation_before_terminal'
			accepted: false
			source:   '@[noalloc]\nfn handler() { values := [1, 2]; panic(values.str()) }\nfn main() { if false { handler() } }\n'
		},
		NoallocCase{
			name:     'generic_allocation_before_terminal'
			accepted: false
			batch:    .generic_rejections
			source:   '@[noalloc]\nfn handler[T](value T) { values := [value]; panic(values.str()) }\nfn main() { if false { handler[int](1) } }\n'
		},
		NoallocCase{
			name:     'plain_numeric_alias'
			accepted: true
			source:   'type Value = int\n@[noalloc]\nfn handler(a Value, b Value) Value { return a + b }\nfn main() { _ = handler(Value(1), Value(2)) }\n'
		},
		NoallocCase{
			name:     'custom_scalar_error'
			accepted: false
			source:   "struct SmallError { n int }\nfn (e SmallError) msg() string { return 'small' }\nfn (e SmallError) code() int { return e.n }\n@[noalloc]\nfn handler() !int { return SmallError{n: 7} }\nfn main() { _ = handler() or { 0 } }\n"
		},
		NoallocCase{
			name:     'successful_scalar_result'
			accepted: true
			source:   '@[noalloc]\nfn handler(n int) !int { return n }\nfn main() { _ = handler(1) or { 0 } }\n'
		},
		NoallocCase{
			name:     'successful_error_struct_payload'
			accepted: true
			source:   "struct SmallError { n int }\nfn (e SmallError) msg() string { return 'small' }\nfn (e SmallError) code() int { return e.n }\n@[noalloc]\nfn handler() !SmallError { return SmallError{n: 7} }\nfn main() { _ = handler() or { SmallError{n: 0} } }\n"
		},
		NoallocCase{
			name:     'libm_math_functions'
			accepted: true
			source:   'import math\n@[noalloc]\nfn handler(x f64) f64 { root := math.sqrt(x); wave := math.sin(root) * math.cos(root); return math.pow(wave, 2.0) + math.exp(root) }\n@[noalloc]\nfn narrow(x f32) f32 { root := math.sqrtf(x); return math.powf(math.cosf(root), 2.0) + math.sinf(root) }\nfn main() { assert handler(0.0) == 1.0; assert narrow(0.0) == 1.0 }\n'
		},
		NoallocCase{
			name:     'successful_error_pointer_payload'
			accepted: true
			source:   "struct SmallError { n int }\nfn (e SmallError) msg() string { return 'small' }\nfn (e SmallError) code() int { return e.n }\n@[noalloc]\nfn handler(value &SmallError) !&SmallError { return value }\nfn main() { _ = handler(&SmallError{n: 7}) or { &SmallError{n: 0} } }\n"
		},
	]
	// The standalone FastC parser must reject contracts it cannot check.
	fastc_source := os.join_path(root, 'fastc.v')
	os.write_file(fastc_source, '@[noalloc]\nfn handler() int { return 1 }\nfn main() { _ = handler() }\n') or { panic(err) }
	fastc_result := os.exec([@VEXE, '-cc', 'clang', '-b', 'fastc', '-o', os.join_path(root, 'fastc.c'),
		fastc_source])
	if !fastc_result.output.contains('fastc support is not compiled') {
		assert fastc_result.exit_code != 0 && fastc_result.output.contains('noalloc'), fastc_result.output
	}

	cpu_budget := math.max(1, math.min(runtime.nr_jobs(), runtime.nr_cpus()))
	workers := math.min(4, cpu_budget)
	compiler_env := {
		'VJOBS': (cpu_budget / workers).str()
	}
	modes := ['build', 'check']
	// Custom flags can change module lookup or limit the diagnostics in a batch.
	individual_cases := if os.getenv('VFLAGS').trim_space() in ['', '-gc none'] {
		batched := cases.filter(it.batch == .standard)
		check_noalloc_acceptance_batch(root, batched.filter(it.accepted), modes, compiler_env)
		check_noalloc_rejection_batch(root, 'rejections', batched.filter(!it.accepted), modes, compiler_env, workers)
		// Earlier contract errors can prevent specialization of the generic calls.
		generic_rejections := cases.filter(it.batch == .generic_rejections)
		check_noalloc_rejection_batch(root, 'generic_rejections', generic_rejections, modes, compiler_env, workers)
		// Keep the trusted and untrusted atomic declarations in separate programs.
		cases.filter(it.batch == .standalone)
	} else {
		cases
	}
	// Each fixture has its own source and output. Keep its build and check in
	// order and collect results in case order for the assertions below.
	results := parallel.amap(individual_cases, fn [root, modes, compiler_env] (case NoallocCase) []os.Result {
		source := os.join_path(root, '${case.name}.c.v')
		os.write_file(source, case.source) or { panic(err) }
		mut outcomes := []os.Result{cap: modes.len}
		for mode in modes {
			outcomes << run_noalloc_fixture(source, os.join_path(root, '${case.name}.c'), mode,
				compiler_env)
		}
		return outcomes
	}, workers: workers)
	for case_index, case in individual_cases {
		for mode_index, mode in modes {
			result := results[case_index][mode_index]
			assert (result.exit_code == 0) == case.accepted, '${case.name} ${mode}: ${result.output}'
			if !case.accepted {
				assert result.output.contains('noalloc'), '${case.name} ${mode}: ${result.output}'
			}
			if case.name == 'int_to_string' {
				assert result.output.contains('handler -> middle'), result.output
			}
		}
	}
}

fn write_noalloc_batch(project string, cases []NoallocCase) {
	mut imports := []string{cap: cases.len}
	mut calls := []string{cap: cases.len}
	for case in cases {
		name := 'case_${case.name}'
		dir := os.join_path(project, name)
		os.mkdir_all(dir) or { panic(err) }
		fixture := if case.accepted || case.batch == .generic_rejections {
			// Keep the original entry point reachable so its calls are generated.
			imports << 'import ${name}'
			calls << '\t${name}.exercise()\n'
			case.source.replace_once('\nfn main()', '\npub fn exercise()')
		} else {
			imports << 'import ${name} as _'
			case.source
		}
		os.write_file(os.join_path(dir, '${name}.c.v'), 'module ${name}\n\n' + fixture) or {
			panic(err)
		}
	}
	os.write_file(os.join_path(project, 'main.v'), 'module main\n\n${imports.join('\n')}\n\nfn main() {\n${calls.join('')}}\n') or {
		panic(err)
	}
}

fn check_noalloc_acceptance_batch(root string, cases []NoallocCase, modes []string, compiler_env map[string]string) {
	project := os.join_path(root, 'accepted')
	c_path := os.join_path(root, 'accepted.c')
	write_noalloc_batch(project, cases)
	for mode in modes {
		result := run_noalloc_fixture(project, c_path, mode, compiler_env)
		assert result.exit_code == 0, '${mode}: ${result.output}'
	}
	generated_c := os.read_file(c_path) or { panic(err) }
	for case in cases {
		entry := 'case_${case.name}__exercise'
		assert generated_c.contains('void ${entry}(void) {'), '${case.name}: missing generated entry point'
		assert generated_c.contains('${entry}();'), '${case.name}: missing call to entry point'
	}
}

fn check_noalloc_rejection_batch(root string, name string, cases []NoallocCase, modes []string, compiler_env map[string]string, workers int) {
	project := os.join_path(root, name)
	c_path := os.join_path(root, '${name}.c')
	write_noalloc_batch(project, cases)
	// Both modes read the same sources. Only the build writes C.
	results := parallel.amap(modes, fn [project, c_path, compiler_env] (mode string) os.Result {
		// Each batch exceeds the default limit of 20 errors.
		return run_noalloc_fixture(project, c_path, mode, compiler_env, '-nocolor', '-message-limit', '1000')
	}, workers: workers)
	for i, mode in modes {
		result := results[i]
		assert result.exit_code != 0, '${mode}: ${result.output}'
		mut diagnostics := map[string][]string{}
		for line in result.output.split_into_lines() {
			location, message := line.split_once(': error: ') or { continue }
			if message.contains('@[noalloc]') {
				file := location.all_before_last(':').all_before_last(':')
				diagnostics[os.file_name(file)] << message
			}
		}
		for case in cases {
			if case.batch == .generic_rejections {
				// Specialized functions can lack a source location. Match the owning module.
				assert result.output.contains('error: @[noalloc] `case_${case.name}.'), '${case.name} ${mode}: ${result.output}'
				continue
			}
			filename := 'case_${case.name}.c.v'
			assert filename in diagnostics, '${case.name} ${mode}: ${result.output}'
			if case.name == 'int_to_string' {
				assert diagnostics[filename].any(it.contains('case_int_to_string.handler -> case_int_to_string.middle')), result.output
			}
		}
	}
}

fn run_noalloc_fixture(source string, output string, mode string, compiler_env map[string]string, flags ...string) os.Result {
	mut args := ['-gc', 'none', ...flags]
	if mode == 'check' {
		args << '-check'
	} else {
		args << ['-o', output]
	}
	args << source
	return cmdexec.run_in_merged_with_env(@VEXE, args, '', compiler_env)
}

fn test_noalloc_cannot_reuse_an_allocating_cached_dependency() {
	root := os.join_path(os.vtmp_dir(), 'noalloc_cached_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'allocdep')) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'allocdep', 'allocdep.v'),
		'module allocdep\npub fn value() int { return [1, 2].len }\n') or { panic(err) }
	source := os.join_path(root, 'main.v')
	program := 'import allocdep\nfn handler() int { return allocdep.value() }\nfn main() { _ = handler() }\n'
	os.write_file(source, program) or { panic(err) }
	command := [@VEXE, '-gc', 'none', '-o', os.join_path(root, 'program'), source]
	warmup := os.exec(command)
	assert warmup.exit_code == 0, warmup.output
	os.write_file(source, program.replace('fn handler()', '@[noalloc]\nfn handler()')) or {
		panic(err)
	}
	for _ in 0 .. 2 {
		result := os.exec(command)
		assert result.exit_code != 0 && result.output.contains('noalloc'), result.output
	}
}

fn test_noalloc_rejects_opaque_codegen_instrumentation() {
	root := os.join_path(os.vtmp_dir(), 'noalloc_instrumentation_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, '@[noalloc]\nfn handler() int { return 1 }\nfn main() { _ = handler() }\n') or { panic(err) }
	// Exercise both allocation modes and tracing through their public defines or flags.
	for flags in [['-d', 'autofree'], ['-d', 'ownership'], ['-trace-calls']] {
		mut command := [@VEXE, '-gc', 'none', '-o', os.join_path(root, 'out.c')]
		command << flags
		command << source
		result := os.exec(command)
		assert result.exit_code != 0 && result.output.contains('noalloc'), result.output
	}
}

fn test_noalloc_string_views_with_warm_builtin_cache() {
	root := os.join_path(os.vtmp_dir(), 'noalloc_warm_views_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	program := 'fn handler(s string) string { return unsafe { tos(s.str, 2) } }\nfn main() { assert handler("abc") == "ab" }\n'
	os.write_file(source, program)!
	executable := os.join_path(root, 'program')
	command := [@VEXE, '-gc', 'none', '-o', executable, source]
	warmup := os.exec(command)
	assert warmup.exit_code == 0, warmup.output
	os.write_file(source, program.replace('fn handler(', '@[noalloc: strict]\nfn handler('))!
	for _ in 0 .. 2 {
		compiled := os.exec(command)
		assert compiled.exit_code == 0, compiled.output
		ran := os.exec([executable])
		assert ran.exit_code == 0, ran.output
	}
}
