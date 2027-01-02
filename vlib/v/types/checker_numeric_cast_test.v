module types

import v.flat
import v.parser
import v.pref

fn numeric_cast_checker(name string, source string) &TypeChecker {
	path := 'numeric_cast_${name}.v'
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_text(path, source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	return tc
}

fn test_numeric_literal_cast_checks_builtin_widths_and_float_types() {
	tc := numeric_cast_checker('widths', 'module main
const bytes = [u8(0xff), u8(0)]!
const words = [[u64(0xffffffffffffffff), u64(1)]!, [u64(2), u64(3)]!]!
fn main() {
 _ = int(2147483647)
 _ = i8(127)
 _ = i8(u8(200))
 _ = i16(32767)
 _ = i32(2147483647)
 _ = i64(9223372036854775807)
 _ = u16(65535)
 _ = u32(4294967295)
 _ = f32(1.25)
 _ = f64(42)
 _ = int(1.25)
}
')
	assert tc.errors.len == 0, tc.errors.str()
	assert tc.notices.len == 0, tc.notices.str()
	assert (tc.const_types['bytes'] or { panic('missing bytes') }).name() == '[2]u8'
	assert (tc.const_types['words'] or { panic('missing words') }).name() == '[2][2]u64'
	assert tc.checking_nodes.all(!it)
}

fn test_numeric_literal_cast_preserves_overflow_errors() {
	tc := numeric_cast_checker('overflow', 'module main
fn main() {
 _ = u8(256)
 _ = u64(18446744073709551616)
 mut n := u8(1)
 n += -1
 _ = i8(200)
 _ = i16(32768)
}
')
	assert tc.errors.any(it.msg == 'value `256` overflows `u8`'), tc.errors.str()
	assert tc.errors.any(it.msg == 'value `18446744073709551616` overflows `u64`'), tc.errors.str()
	assert tc.errors.any(it.msg == 'cannot assign negative value to unsigned integer type'), tc.errors.str()
	assert tc.errors.any(it.msg == 'value `200` overflows `i8`'), tc.errors.str()
	assert tc.errors.any(it.msg == 'value `32768` overflows `i16`'), tc.errors.str()
	assert tc.notices.len == 0, tc.notices.str()
	assert tc.checking_nodes.all(!it)
}

fn test_numeric_literal_cast_keeps_alias_wrappers_prefixes_and_wide_checks() {
	tc := numeric_cast_checker('fallbacks', 'module main
type Small = u8
fn main() {
 _ = Small(256)
 _ = bool(1)
 _ = string(1)
 _ = i16(-32768)
 _ = u128(340282366920938463463374607431768211456)
}
')
	assert tc.errors.any(it.msg == 'value `256` overflows `Small`'), tc.errors.str()
	assert tc.errors.any(it.msg.starts_with('cannot cast to bool')), tc.errors.str()
	assert tc.errors.any(it.msg == 'cannot cast number to string, use `1.str()` instead.'), tc.errors.str()
	assert tc.errors.any(it.msg == 'value `340282366920938463463374607431768211456` overflows `u128`'), tc.errors.str()
	assert !tc.notices.any(it.msg.contains('`-32768` overflows `i16`')), tc.notices.str()
}

fn test_numeric_literal_cast_retains_generic_target_declaration_validation() {
	mut a := flat.FlatAst.new()
	literal := a.add_node(flat.Node{ kind: .int_literal, value: '1' })
	children := a.begin_children()
	a.add_child(literal)
	cast := a.add_node(flat.Node{ kind: .cast_expr, value: 'Choice', children_start: children, children_count: 1 })
	mut tc := TypeChecker.new(&a)
	tc.diagnose_unknown_calls = true
	tc.sum_types.set(flat.source_type_id('Choice'), ['int'])
	tc.sum_generic_params[flat.source_type_id('Choice')] = generic_param_ids(['T'])
	tc.check_cast_expr(cast, *a.node(cast))
	assert tc.errors.len == 1, tc.errors.str()
	assert tc.errors[0].msg == 'generic sumtype `Choice` must specify type parameter, e.g. Choice[int]'
}

fn test_numeric_literal_cast_keeps_builtin_spelling_metadata_behavior() {
	mut a := flat.FlatAst.new()
	literal := a.add_node(flat.Node{ kind: .int_literal, value: '1' })
	children := a.begin_children()
	a.add_child(literal)
	cast := a.add_node(flat.Node{ kind: .cast_expr, value: 'u64', children_start: children, children_count: 1 })
	for sum_type in [true, false] {
		mut tc := TypeChecker.new(&a)
		tc.diagnose_unknown_calls = true
		tc.type_aliases.set_id(flat.source_type_id('u64'), flat.source_type_i8)
		if sum_type {
			tc.sum_generic_params[flat.source_type_id('u64')] = generic_param_ids(['T'])
		} else {
			tc.interface_generic_params[flat.source_type_id('u64')] = generic_param_ids(['T'])
		}
		assert (tc.bare_generic_decl_type_name_id(flat.source_type_u64) or {
			panic('missing generic declaration')
		}) == flat.source_type_u64
		assert tc.qualify_name('u64') == 'u64'
		assert tc.parse_type(flat.source_type_u64).name() == 'u64'
		tc.check_cast_expr(cast, *a.node(cast))
		assert tc.errors.len == 1, tc.errors.str()
		expected := if sum_type {
			'generic sumtype `u64` must specify type parameter, e.g. u64[int]'
		} else {
			'could not infer generic type `T` in interface `u64`'
		}
		assert tc.errors[0].msg == expected, tc.errors.str()
	}
}

fn test_numeric_literal_cast_retains_checked_literal_wrapper_types() {
	mut a := flat.FlatAst.new()
	literal := a.add_node(flat.Node{ kind: .int_literal, value: '1' })
	children := a.begin_children()
	a.add_child(literal)
	cast := a.add_node(flat.Node{ kind: .cast_expr, value: 'u64', children_start: children, children_count: 1 })
	mut tc := TypeChecker.new(&a)
	tc.diagnose_unknown_calls = true
	tc.trust_checked_expr_types = true
	tc.register_synth_type(literal, Type(OptionType{ base_type: builtin_int_type }))
	tc.check_cast_expr(cast, *a.node(cast))
	assert tc.errors.any(it.msg == 'cannot type cast an Option'), tc.errors.str()
}

// Both canonical payloads and legacy raw overrides must keep the spelling that
// controls pointer-cast diagnostics, even when semantic targets are equivalent.
fn test_string_pointer_cast_keeps_source_payload_and_raw_override_diagnostics() {
	mut a := flat.FlatAst.new()
	child_id := a.add_node(flat.Node{ kind: .ident, value: 's' })
	for spelling in ['voidptr', 'byteptr', 'charptr'] {
		mut tc := TypeChecker.new(&a)
		// These synthetic nodes have no source positions, so opt in to diagnostics.
		tc.diagnose_unknown_calls = true
		target_id := flat.source_type_id(spelling)
		node := flat.Node{ kind: .cast_expr, source_value: target_id }
		target := *tc.parse_type(target_id)
		assert tc.check_cast_from_string(child_id, node, child_id, builtin_string_type, target)
		expected := 'cannot cast string to `${spelling}`${if spelling == 'voidptr' {
			''
		} else {
			' outside `unsafe`'
		}}, use ${spelling}(s.str) instead'
		assert tc.errors.len == 1, tc.errors.str()
		assert tc.errors[0].msg == expected, tc.errors.str()
	}
	mut tc := TypeChecker.new(&a)
	tc.diagnose_unknown_calls = true
	node := flat.Node{ kind: .cast_expr, value: 'charptr', source_value: flat.source_type_voidptr }
	target := *tc.parse_type(flat.source_type_charptr)
	assert tc.check_cast_from_string(child_id, node, child_id, builtin_string_type, target)
	assert tc.errors.len == 1, tc.errors.str()
	assert tc.errors[0].msg == 'cannot cast string to `charptr` outside `unsafe`, use charptr(s.str) instead', tc.errors.str()
}

fn test_string_pointer_cast_diagnostics_from_parsed_source() {
	tc := numeric_cast_checker('string_pointers', "module main
fn main() {
 s := 'text'
 _ = voidptr(s)
 _ = byteptr(s)
 _ = charptr(s)
 unsafe {
  _ = byteptr(s)
  _ = charptr(s)
 }
}
")
	assert tc.errors.map(it.msg) == [
		'cannot cast string to `voidptr`, use voidptr(s.str) instead',
		'cannot cast string to `byteptr` outside `unsafe`, use byteptr(s.str) instead',
		'cannot cast string to `charptr` outside `unsafe`, use charptr(s.str) instead',
		'cannot cast string to `byteptr`, use byteptr(s.str) instead',
		'cannot cast string to `charptr`, use charptr(s.str) instead',
	], tc.errors.str()
}

fn test_unsigned_return_literal_overflow() {
	tc := numeric_cast_checker('return_overflow', 'module main
fn too_big() u8 { return 300 }
fn max_byte() u8 { return 255 }
fn too_wide() u16 { return (0x1_0000) }
fn main() {}
')
	assert tc.errors.len == 2, tc.errors.str()
	assert tc.errors.any(it.msg == 'value `300` overflows `u8`'), tc.errors.str()
	assert tc.errors.any(it.msg == 'value `0x10000` overflows `u16`'), tc.errors.str()
}

fn test_unsigned_field_default_literal_overflow() {
	tc := numeric_cast_checker('default_overflow', 'module main
struct Sample {
	too_big u8 = 300
	max_byte u8 = 255
	too_wide u16 = 65_536
}
fn main() {}
')
	assert tc.errors.len == 2, tc.errors.str()
	assert tc.errors.any(it.msg == 'value `300` overflows `u8`'), tc.errors.str()
	assert tc.errors.any(it.msg == 'value `65536` overflows `u16`'), tc.errors.str()
}

fn test_option_ierror_cast_rejects_incompatible_payloads() {
	tc := numeric_cast_checker('option_ierror_cast', "module main
struct Point {
	x int
}
type MyStrAlias = string
interface Unrelated {
	missing()
}
fn main() {
	err := error('no')
	_ := ?int(err)
	_ := ?string(err)
	_ := ?bool(err)
	_ := ?Point(err)
	_ := ?MyStrAlias(err)
	_ := ?&int(err)
	_ := ?Unrelated(err)
	// Valid option casts remain accepted.
	_ := ?IError(err)
	_ := ?IError(none)
	_ := ?int(1)
	_ := ?f64(1)
	s := 'ok'
	_ := ?&string(s)
	_ := ?Point(Point{ x: 1 })
}
")
	assert tc.errors.map(it.msg) == [
		'cannot cast `IError` to `?int`',
		'cannot cast `IError` to `?string`',
		'cannot cast `IError` to `?bool`',
		'cannot cast `IError` to `?Point`',
		'cannot cast `IError` to `?MyStrAlias`',
		'cannot cast `IError` to `?&int`',
		'cannot cast `IError` to `?Unrelated`',
	], tc.errors.str()
}
