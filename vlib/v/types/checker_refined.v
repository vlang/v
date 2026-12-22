module types

import v.flat
import v.token

// RefinedRange describes the integer interval a `@[range: ...]` refinement
// type accepts. Bounds are decimal magnitudes so the full `u64` span fits.
pub struct RefinedRange {
pub mut:
	raw_text     string // range attribute text, repeated in diagnostics
	lo_mag       string // decimal magnitude without leading zeros ('' when unbounded)
	hi_mag       string
	lo_negative  bool
	hi_negative  bool
	has_lo       bool
	has_hi       bool
	lo_exclusive bool
	hi_exclusive bool
	exclude_zero bool
}

// parse_refined_range parses a `range` attribute value: `lo..hi` (inclusive),
// `lo..<hi` (exclusive upper), `lo<..hi` (exclusive lower), open ends such as
// `1..` or `..10`, or `nonzero`.
pub fn parse_refined_range(text string) ?RefinedRange {
	raw := text.trim_space()
	if raw == 'nonzero' {
		return RefinedRange{
			raw_text:     text
			exclude_zero: true
		}
	}
	sep := raw.index('..') or { return none }
	left := raw[..sep].trim_space()
	right := raw[sep + 2..].trim_space()
	if left.contains('..') || right.contains('..') {
		return none
	}
	mut bound := RefinedRange{
		raw_text: text
		has_lo:   true
		has_hi:   true
	}
	mut lo := left
	mut hi := right
	if lo.ends_with('<') {
		bound.lo_exclusive = true
		lo = lo[..lo.len - 1].trim_space()
	}
	if hi.starts_with('<') {
		bound.hi_exclusive = true
		hi = hi[1..].trim_space()
	}
	if lo == '' {
		bound.has_lo = false
	} else {
		neg, mag := parse_refined_bound(lo) or { return none }
		bound.lo_negative = neg && mag != '0'
		bound.lo_mag = mag
	}
	if hi == '' {
		bound.has_hi = false
	} else {
		neg, mag := parse_refined_bound(hi) or { return none }
		bound.hi_negative = neg && mag != '0'
		bound.hi_mag = mag
	}
	if !bound.has_lo && !bound.has_hi {
		return none
	}
	// The interval must not be empty: `10..1` and exclusive single points
	// such as `5<..5` or `5..<5` are rejected.
	if bound.has_lo && bound.has_hi {
		order := compare_refined_magnitudes(bound.lo_negative, bound.lo_mag, bound.hi_negative,
			bound.hi_mag)
		if order > 0 {
			return none
		}
		if order == 0 && (bound.lo_exclusive || bound.hi_exclusive) {
			return none
		}
		// An open interval between consecutive integers has no members.
		if bound.lo_exclusive && bound.hi_exclusive {
			adjacent := if bound.lo_negative != bound.hi_negative {
				bound.lo_mag == '1' && bound.hi_mag == '0'
			} else if bound.lo_negative {
				refined_magnitudes_adjacent(bound.hi_mag, bound.lo_mag)
			} else {
				refined_magnitudes_adjacent(bound.lo_mag, bound.hi_mag)
			}
			if adjacent {
				return none
			}
		}
	}
	return bound
}

// Increment decimal digits directly so full-width bounds never overflow.
fn refined_magnitudes_adjacent(lower string, upper string) bool {
	mut digits := lower.bytes()
	for i := digits.len - 1; i >= 0; i-- {
		if digits[i] != `9` {
			digits[i]++
			return digits.bytestr() == upper
		}
		digits[i] = `0`
	}
	return '1' + digits.bytestr() == upper
}

// parse_refined_bound parses one decimal bound with an optional sign into its
// sign and its magnitude without leading zeros.
fn parse_refined_bound(text string) ?(bool, string) {
	mut rest := text.trim_space()
	if rest == '' {
		return none
	}
	mut negative := false
	if rest[0] == `-` {
		negative = true
		rest = rest[1..]
	} else if rest[0] == `+` {
		rest = rest[1..]
	}
	if rest == '' {
		return none
	}
	mut digits := []u8{cap: rest.len}
	for ch in rest {
		if ch == `_` {
			continue
		}
		if ch < `0` || ch > `9` {
			return none
		}
		digits << ch
	}
	if digits.len == 0 {
		return none
	}
	mut start := 0
	for start < digits.len - 1 && digits[start] == `0` {
		start++
	}
	return negative, digits[start..].bytestr()
}

// parse_refined_literal parses an integer literal (any radix, either sign)
// into its sign and decimal magnitude.
fn parse_refined_literal(text string) ?(bool, string) {
	mut rest := text.replace('_', '').trim_space()
	if rest == '' {
		return none
	}
	mut negative := false
	if rest[0] == `-` {
		negative = true
		rest = rest[1..]
	} else if rest[0] == `+` {
		rest = rest[1..]
	}
	if rest == '' {
		return none
	}
	if rest.len >= 2 && rest[0] == `0`
		&& rest[1] in [`x`, `X`, `o`, `O`, `b`, `B`, `0`, `1`, `2`, `3`, `4`, `5`, `6`, `7`, `8`,
			`9`] {
		radix := if rest[1] in [`x`, `X`] {
			16
		} else if rest[1] in [`o`, `O`] {
			8
		} else if rest[1] in [`b`, `B`] {
			2
		} else {
			10
		}
		digits := if radix == 10 { rest } else { rest[2..] }
		if radix != 10 {
			decimal := decimal_magnitude_of_base(digits, radix) or { return none }
			return parse_refined_bound(if negative { '-' + decimal } else { decimal })
		}
		mut start := 0
		for start < digits.len - 1 && digits[start] == `0` {
			start++
		}
		for ch in digits {
			if ch < `0` || ch > `9` {
				return none
			}
		}
		return negative, digits[start..]
	}
	return parse_refined_bound(if negative { '-' + rest } else { rest })
}

// compare_refined_magnitudes orders two signed magnitudes: -1 when the first
// is smaller, 0 when equal, 1 when larger.
fn compare_refined_magnitudes(first_negative bool, first_mag string, second_negative bool, second_mag string) int {
	if first_negative != second_negative {
		return if first_negative { -1 } else { 1 }
	}
	if first_mag.len != second_mag.len {
		longer_wins := first_mag.len > second_mag.len
		if first_negative {
			return if longer_wins { -1 } else { 1 }
		}
		return if longer_wins { 1 } else { -1 }
	}
	if first_mag == second_mag {
		return 0
	}
	greater := first_mag > second_mag
	if first_negative {
		return if greater { -1 } else { 1 }
	}
	return if greater { 1 } else { -1 }
}

// contains_value reports whether the signed `magnitude` lies in the range.
pub fn (r RefinedRange) contains_value(negative bool, magnitude string) bool {
	mut mag := magnitude.trim_space().replace('_', '')
	mut start := 0
	for start < mag.len - 1 && mag[start] == `0` {
		start++
	}
	mag = mag[start..]
	if mag == '' {
		return false
	}
	mut neg := negative
	if mag == '0' {
		neg = false
	}
	if r.exclude_zero && mag == '0' {
		return false
	}
	if r.has_lo {
		order := compare_refined_magnitudes(neg, mag, r.lo_negative, r.lo_mag)
		if order < 0 || (order == 0 && r.lo_exclusive) {
			return false
		}
	}
	if r.has_hi {
		order := compare_refined_magnitudes(neg, mag, r.hi_negative, r.hi_mag)
		if order > 0 || (order == 0 && r.hi_exclusive) {
			return false
		}
	}
	return true
}

// RefinedAliasDecl records the bound and the declaration site of one refined
// alias. Both the qualified and the short name spellings map here.
struct RefinedAliasDecl {
	range_  RefinedRange
	decl_id int // top-level node index of the type declaration
}

// RefinedAliasInfo identifies the refinement bound governing a type.
struct RefinedAliasInfo {
	name_id u32
	range_  RefinedRange
	decl_id int
}

// register_refined_alias_range records a `range` refinement bound for the alias
// declared by `node` when the declaration carries a `range` attribute.
fn (mut tc TypeChecker) register_refined_alias_range(node flat.Node, decl_id int, qname_id u32, short_id u32) {
	range_text := tc.declaration_attribute_value(flat.NodeId(decl_id), 'range') or { return }
	decl_name := flat.source_type_name(qname_id)
	if node.children_count > 0 {
		tc.record_error_at(.unknown_type, 'refinement `range` on type `${decl_name}` is only supported on plain aliases', flat.NodeId(decl_id), node.pos)
		return
	}
	if node.generic_params().len > 0 {
		tc.record_error_at(.unknown_type, 'refinement `range` on type `${decl_name}` is not supported on generic aliases', flat.NodeId(decl_id), node.pos)
		return
	}
	bound := parse_refined_range(range_text) or {
		tc.record_error_at(.unknown_type, 'invalid range `${range_text}` on type `${decl_name}`: expected `lo..hi`, `lo..<hi`, `lo<..hi`, or `nonzero`', flat.NodeId(decl_id), node.pos)
		return
	}
	if node.typ != 0 {
		base := tc.parse_type(node.typ)
		if base_info := tc.refined_alias_info(base) {
			if !base_info.range_.contains_range(bound) {
				base_name := flat.source_type_name(base_info.name_id)
				tc.record_error_at(.unknown_type, 'refinement `range` on type `${decl_name}` must be within the range of `${base_name}` (`${base_info.range_.raw_text}`)',
					flat.NodeId(decl_id), node.pos)
				return
			}
		}
	}
	tc.refined_aliases[qname_id] = RefinedAliasDecl{
		range_:  bound
		decl_id: decl_id
	}
	if tc.cur_module in ['', 'main', 'builtin'] && short_id != qname_id
		&& short_id !in tc.refined_aliases {
		tc.refined_aliases[short_id] = RefinedAliasDecl{
			range_:  bound
			decl_id: decl_id
		}
	}
}

// refined_names_match reports whether two refined alias spellings name the same
// declaration, tolerating short and qualified spellings of one name.
fn (tc &TypeChecker) refined_names_match(first u32, second u32) bool {
	if first == second {
		return true
	}
	if tc.qualify_type_name(first) == second || first == tc.qualify_type_name(second) {
		return true
	}
	return tc.qualify_type_name(first) == tc.qualify_type_name(second)
}

// refined_alias_info resolves `t` through alias chains to its refinement bound.
fn (tc &TypeChecker) refined_alias_info(t &Type) ?RefinedAliasInfo {
	if tc.refined_aliases.len == 0 {
		return none
	}
	mut current := t
	for _ in 0 .. 16 {
		if current is Alias {
			if decl := tc.refined_aliases[current.name_id] {
				return RefinedAliasInfo{
					name_id: current.name_id
					range_:  decl.range_
					decl_id: decl.decl_id
				}
			}
			qualified := tc.qualify_type_name(current.name_id)
			if decl := tc.refined_aliases[qualified] {
				return RefinedAliasInfo{
					name_id: qualified
					range_:  decl.range_
					decl_id: decl.decl_id
				}
			}
			current = current.base_type
		} else {
			return none
		}
	}
	return none
}

// refined_rejects_zero reports whether `t` is a refined alias whose range
// excludes the implicit zero value.
fn (tc &TypeChecker) refined_rejects_zero(t Type) bool {
	info := tc.refined_alias_info(&t) or { return false }
	return !info.range_.contains_value(false, '0')
}

// check_refined_array_init rejects element storage that would be filled with
// implicit zero values when the element refinement excludes zero. A dynamic
// array is only affected when it can have elements; `init:` establishes every
// element explicitly.
fn (mut tc TypeChecker) check_refined_array_init(id flat.NodeId, node flat.Node, declared_array_type Type) {
	elem := array_like_elem_type(declared_array_type) or { return }
	if !tc.refined_rejects_zero(elem) {
		return
	}
	mut has_init := false
	mut len_value := if declared_array_type is ArrayFixed {
		tc.fixed_array_len_value(declared_array_type) or { -1 }
	} else {
		0
	}
	for child_id in tc.a.children_of(&node) {
		child := tc.a.node(child_id)
		if child.kind != .field_init {
			continue
		}
		if child.value == 'init' {
			has_init = true
		} else if child.value == 'len' && child.children_count > 0 {
			len_value = tc.const_int_expr(tc.a.child(child, 0), tc.cur_module, []string{}) or { -1 }
		}
	}
	if has_init || len_value <= 0 {
		return
	}
	tc.record_error_at(.assignment_mismatch, 'zero value is outside the range of `${elem.name()}`; initialize elements with `init:`',
		id, tc.array_init_head_pos(node))
}

// contains_range reports whether every value in `other` is also in `r`.
fn (r RefinedRange) contains_range(other RefinedRange) bool {
	if r.exclude_zero && other.contains_value(false, '0') {
		return false
	}
	if r.has_lo {
		if !other.has_lo {
			return false
		}
		order := compare_refined_magnitudes(other.lo_negative, other.lo_mag, r.lo_negative, r.lo_mag)
		if order < 0 || (order == 0 && !other.lo_exclusive && r.lo_exclusive) {
			return false
		}
	}
	if r.has_hi {
		if !other.has_hi {
			return false
		}
		order := compare_refined_magnitudes(other.hi_negative, other.hi_mag, r.hi_negative, r.hi_mag)
		if order > 0 || (order == 0 && !other.hi_exclusive && r.hi_exclusive) {
			return false
		}
	}
	return true
}

// refined_static_int_value evaluates `value_id` when it is an integer literal
// or a named constant. A named constant is folded by the signed `const_int_value`,
// then read back at the constant's own width when its type is unsigned: the
// folder returns the bit pattern, so `~u32(0)` is 4294967295, not -1.
fn (tc &TypeChecker) refined_static_int_value(value_id flat.NodeId) ?(bool, string) {
	if !tc.valid_node_id(value_id) {
		return none
	}
	if literal := tc.integer_literal_source(value_id) {
		return parse_refined_literal(literal)
	}
	node := tc.a.node(value_id)
	if node.kind == .ident && node.value.len > 0 {
		if value := tc.const_int_value(node.value, []string{}) {
			if value < 0 {
				if ctype := tc.const_type_for_name(node.value) {
					if range := integer_type_range(ctype) {
						if range.is_unsigned {
							if range.bits >= 64 {
								return false, u64(value).str()
							}
							mask := (u64(1) << range.bits) - 1
							return false, (u64(value) & mask).str()
						}
					}
				}
				// Magnitude without negating: -i64(min) overflows and stays
				// negative, which rendered the bound as `--9223372036854775808`.
				return true, (u64(-(value + 1)) + 1).str()
			}
			return false, value.str()
		}
	}
	return none
}

// expr_is_refined_constructor reports whether `value_id` is checked inside the
// `from` constructor of the refined alias, where self-construction is allowed.
fn (tc &TypeChecker) expr_is_refined_constructor(refined_name u32) bool {
	fn_id := tc.fn_context.node_id
	if fn_id < 0 || !tc.valid_node_id(flat.NodeId(fn_id)) {
		return false
	}
	fn_node := tc.a.node(flat.NodeId(fn_id))
	if fn_node.kind != .fn_decl {
		return false
	}
	if receiver, method := flat.decode_static_type_method_name(fn_node.value) {
		if method == 'from' {
			receiver_id := flat.source_type_id(receiver)
			return tc.refined_names_match(receiver_id, refined_name)
		}
		return false
	}
	// Static constructors may also spell the receiver with a dot.
	if fn_node.value.contains('.') && fn_node.value.ends_with('.from') {
		receiver_id := flat.source_type_id(fn_node.value[..fn_node.value.len - '.from'.len])
		return tc.refined_names_match(receiver_id, refined_name)
	}
	return false
}

// refined_stripped_arithmetic_type returns the base type when `t` carries a
// refinement bound. Arithmetic results must not inherit the bound because the
// operation can produce an out-of-range value.
fn (tc &TypeChecker) refined_stripped_arithmetic_type(t Type) Type {
	if tc.refined_alias_info(&t) != none {
		return *unalias_type(&t)
	}
	return t
}

// refined_value_is_computed reports whether `value_id` is a computed value
// (arithmetic, calls, etc.) rather than a plain value reference. Computed
// values must not inherit a refinement via the same-alias fast path, even
// when integer promotion preserved the alias in the expression type.
fn (tc &TypeChecker) refined_value_is_computed(value_id flat.NodeId) bool {
	mut current := value_id
	for _ in 0 .. 8 {
		if !tc.valid_node_id(current) {
			return false
		}
		node := tc.a.node(current)
		if node.kind == .paren && node.children_count > 0 {
			current = tc.a.child(node, 0)
			continue
		}
		return node.kind in [.infix, .prefix, .postfix]
	}
	return false
}

// refined_value_matches reports whether a value may flow into the refined
// `expected`: the same refinement, an in-range static, or an explicit `unsafe`
// or constructor context. Anything else needs the caller's diagnostic.
fn (tc &TypeChecker) refined_value_matches(value_id flat.NodeId, actual &Type, expected &Type) bool {
	info := tc.refined_alias_info(expected) or { return false }
	if actual_info := tc.refined_alias_info(actual) {
		if !tc.refined_names_match(actual_info.name_id, info.name_id) {
			return false
		}
		// A computed value of the refined type (e.g. `a + b`) no longer
		// guarantees the predicate, even when promotion preserved the alias.
		// Only a statically provable in-range value may flow through here;
		// anything else must go through `from`.
		if tc.refined_value_is_computed(value_id) {
			if negative, magnitude := tc.refined_static_int_value(value_id) {
				return info.range_.contains_value(negative, magnitude)
			}
			return false
		}
		return true
	}
	if tc.unsafe_depth > 0 || tc.expr_is_inside_unsafe_block(value_id) {
		return true
	}
	if tc.expr_is_refined_constructor(info.name_id) {
		return true
	}
	negative, magnitude := tc.refined_static_int_value(value_id) or { return false }
	return info.range_.contains_value(negative, magnitude)
}

// check_refined_expected_mismatch reports the refinement diagnostic when
// `expected` is refined and the value was already found incompatible (the
// caller consulted `refined_value_matches` through the compatibility chain).
// It returns true when it reported and the caller must skip its generic
// diagnostic.
fn (mut tc TypeChecker) check_refined_expected_mismatch(expected &Type, value_id flat.NodeId, actual &Type, kind TypeErrorKind, diag_id flat.NodeId, pos token.Pos) bool {
	info := tc.refined_alias_info(expected) or { return false }
	if negative, magnitude := tc.refined_static_int_value(value_id) {
		if info.range_.contains_value(negative, magnitude) {
			return false
		}
		display := if negative { '-' + magnitude } else { magnitude }
		type_name := flat.source_type_name(info.name_id)
		tc.record_error_at(kind, 'value `${display}` is out of range for type `${type_name}` (allowed range: ${info.range_.raw_text})', diag_id, pos)
		return true
	}
	if actual_info := tc.refined_alias_info(actual) {
		if tc.refined_names_match(actual_info.name_id, info.name_id) {
			return false
		}
	}
	type_name := flat.source_type_name(info.name_id)
	tc.record_error_at(kind, 'cannot use `${actual.name()}` as `${type_name}`; use `${type_name}.from(value)!` to check the value at runtime', diag_id, pos)
	return true
}

// collect_refined_param_casts records the generic parameters that `id`'s
// subtree casts to, ignoring casts inside `unsafe` blocks (RFC 014's escape).
fn (tc &TypeChecker) collect_refined_param_casts(id flat.NodeId, params map[u32]string, mut found map[u32]bool) {
	node := tc.a.node(id)
	if node.kind == .cast_expr && node.source_value_id() in params
		&& !tc.expr_is_inside_unsafe_block(id) {
		found[node.source_value_id()] = true
	}
	for i in 0 .. node.children_count {
		tc.collect_refined_param_casts(tc.a.child(node, i), params, mut found)
	}
}

// check_refined_generic_instantiation rejects a generic call whose concrete
// type argument is a refined alias when the callee casts to that parameter.
// The cast is checked only in its generic form, so the refinement would be
// bypassed after monomorphization (RFC 042).
fn (mut tc TypeChecker) check_refined_generic_instantiation(id flat.NodeId, name string, type_args_ids []u32) bool {
	params := tc.fn_generic_params[name] or { return false }
	mut refined_params := map[u32]string{}
	for i, param_id in params {
		if i >= type_args_ids.len {
			continue
		}
		arg_type := tc.parse_type(tc.explicit_generic_concrete_arg_text(type_args_ids[i]))
		if info := tc.refined_alias_info(arg_type) {
			refined_params[param_id] = flat.source_type_name(info.name_id)
		}
	}
	if refined_params.len == 0 {
		return false
	}
	for index, node in tc.a.nodes {
		if node.kind != .fn_decl || node.generic_params().len == 0 {
			continue
		}
		file := tc.a.source_files[node.pos.id] or { continue }
		module := tc.file_modules[file.name] or { 'main' }
		if checker_qualified_fn_name(module, node.value) != name && node.value != name {
			continue
		}
		mut found := map[u32]bool{}
		tc.collect_refined_param_casts(flat.NodeId(index), refined_params, mut found)
		mut reported := false
		for param_id, type_name in refined_params {
			if !found[param_id] {
				continue
			}
			param_name := flat.source_type_name(param_id)
			tc.record_error_at(.assignment_mismatch, 'generic call `${name}` casts `${param_name}` to the refined type `${type_name}`; cast through `${type_name}.from(value)!` instead',
				id, tc.a.node(id).pos)
			reported = true
		}
		return reported
	}
	return false
}

// check_refined_cast enforces the refinement bound on a `Target(expr)` cast.
// In-range statics, same-refinement values and explicit `unsafe`/constructor
// contexts pass through; anything else is reported here. It returns true when
// it reported and the caller must not run the remaining cast checks.
fn (mut tc TypeChecker) check_refined_cast(id flat.NodeId, child_id flat.NodeId, actual &Type, target &Type) bool {
	info := tc.refined_alias_info(target) or { return false }
	if tc.refined_value_matches(child_id, actual, target) {
		return false
	}
	node := tc.a.node(id)
	if negative, magnitude := tc.refined_static_int_value(child_id) {
		if info.range_.contains_value(negative, magnitude) {
			return false
		}
		display := if negative { '-' + magnitude } else { magnitude }
		type_name := flat.source_type_name(info.name_id)
		tc.record_error_at(.assignment_mismatch, 'value `${display}` is out of range for type `${type_name}` (allowed range: ${info.range_.raw_text})', id, node.pos)
		return true
	}
	type_name := flat.source_type_name(info.name_id)
	tc.record_error_at(.assignment_mismatch, 'cannot cast `${actual.name()}` to `${type_name}`; use `${type_name}.from(value)!` to check the value at runtime', id, node.pos)
	return true
}

// check_refined_alias_requirements verifies every refined alias once the full
// signature tables are known: the base must be a plain integer type and a
// `from` constructor with the exact signature must exist.
fn (mut tc TypeChecker) check_refined_alias_requirements() {
	mut verified := map[int]bool{}
	for name_id, decl in tc.refined_aliases {
		if decl.decl_id in verified {
			continue
		}
		verified[decl.decl_id] = true
		decl_node := tc.a.node(flat.NodeId(decl.decl_id))
		type_name := flat.source_type_name(name_id)
		target_spelling := tc.type_aliases.type_id(name_id) or {
			tc.type_aliases.type_id(tc.qualify_type_name(name_id)) or { u32(0) }
		}
		if target_spelling == 0 {
			continue
		}
		base := tc.parse_type(target_spelling)
		clean := unalias_type(base)
		if clean is Primitive && clean.props.has(.integer) && !clean.props.has(.boolean) {
			tc.check_refined_from_method(name_id, decl, base)
			continue
		}
		tc.record_error_at(.unknown_type, 'refinement `range` on type `${type_name}` requires an integer base type, not `${base.name()}`', flat.NodeId(decl.decl_id), decl_node.pos)
	}
}

// check_refined_from_method verifies the `from` constructor of one refined
// alias: `fn Type.from(base) !Type` with the base as its only parameter.
fn (mut tc TypeChecker) check_refined_from_method(name_id u32, decl RefinedAliasDecl, base &Type) {
	type_name := flat.source_type_name(name_id)
	decl_node := tc.a.node(flat.NodeId(decl.decl_id))
	clean_base := unalias_type(base)
	from_key := tc.static_assoc_fn_key_for_base(name_id, 'from') or {
		tc.static_assoc_fn_key_for_base(tc.qualify_type_name(name_id), 'from') or {
			tc.record_error_at(.unknown_fn, 'refined type `${type_name}` must declare `from` as `fn ${type_name}.from(${clean_base.name()}) !${type_name}`', flat.NodeId(decl.decl_id), decl_node.pos)
			return
		}
	}
	params := tc.fn_param_types[from_key] or {
		tc.record_error_at(.unknown_fn, 'refined type `${type_name}` must declare `from` as `fn ${type_name}.from(${clean_base.name()}) !${type_name}`', flat.NodeId(decl.decl_id), decl_node.pos)
		return
	}
	if params.len != 1 {
		tc.record_error_at(.unknown_fn, 'refined type `${type_name}` must declare `from` as `fn ${type_name}.from(${clean_base.name()}) !${type_name}`', flat.NodeId(decl.decl_id), decl_node.pos)
		return
	}
	param_type := params[0]
	if _ := tc.refined_alias_info(&param_type) {
		tc.record_error_at(.unknown_fn, 'refined type `${type_name}` must declare `from` as `fn ${type_name}.from(${clean_base.name()}) !${type_name}`', flat.NodeId(decl.decl_id), decl_node.pos)
		return
	}
	param_base := unalias_type(&param_type)
	want_base := unalias_type(base)
	if param_base.source_type_id() != want_base.source_type_id() {
		tc.record_error_at(.unknown_fn, 'refined type `${type_name}` must declare `from` as `fn ${type_name}.from(${clean_base.name()}) !${type_name}`', flat.NodeId(decl.decl_id), decl_node.pos)
		return
	}
	ret := tc.fn_ret_types[from_key] or {
		tc.record_error_at(.unknown_fn, 'refined type `${type_name}` must declare `from` as `fn ${type_name}.from(${clean_base.name()}) !${type_name}`', flat.NodeId(decl.decl_id), decl_node.pos)
		return
	}
	if ret is ResultType {
		if payload := tc.refined_alias_info(ret.base_type) {
			if tc.refined_names_match(payload.name_id, name_id) {
				return
			}
		}
	}
	tc.record_error_at(.unknown_fn, 'refined type `${type_name}` must declare `from` as `fn ${type_name}.from(${clean_base.name()}) !${type_name}`', flat.NodeId(decl.decl_id), decl_node.pos)
}

fn decimal_magnitude_of_base(magnitude string, radix int) ?string {
	start := if radix != 10 && magnitude.len >= 2 { 2 } else { 0 }
	digits := magnitude[start..]
	if digits.len == 0 {
		return none
	}
	// One byte per decimal digit, least significant first. 128 bits need 39
	// digits; the room above that is for a value too large to be a concern here.
	mut out := []u8{len: 48, init: 0}
	mut out_len := 0
	for ch in digits {
		digit := if ch >= `0` && ch <= `9` {
			int(ch - `0`)
		} else if ch >= `a` && ch <= `f` {
			int(ch - `a`) + 10
		} else if ch >= `A` && ch <= `F` {
			int(ch - `A`) + 10
		} else {
			return none
		}
		if digit >= radix {
			return none
		}
		mut carry := digit
		for i in 0 .. out_len {
			scaled := int(out[i]) * radix + carry
			out[i] = u8(scaled % 10)
			carry = scaled / 10
		}
		for carry > 0 {
			if out_len >= out.len {
				return none
			}
			out[out_len] = u8(carry % 10)
			carry /= 10
			out_len++
		}
	}
	if out_len == 0 {
		return '0'
	}
	mut text := []u8{len: out_len}
	for i in 0 .. out_len {
		text[out_len - 1 - i] = out[i] + `0`
	}
	return text.bytestr()
}
