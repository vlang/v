module verify

import math
import strconv
import v.flat

fn (typ Scalar) is_float() bool {
	return typ in [.float32, .float64]
}

fn (typ Scalar) fp_format() string {
	return if typ == .float32 { '8 24' } else { '11 53' }
}

fn (g &Generator) logic() string {
	if g.uses_reals { return 'ALL' }
	if g.uses_floats { return if g.uses_arrays { 'ALL' } else { 'QF_FPBV' } }
	return if g.uses_arrays { 'QF_AUFBV' } else { 'QF_BV' }
}

// Both the numerator and the power of ten are exactly representable in
// binary64. The single division rounds the literal once, to nearest-even.
fn (mut g Generator) float_literal(node &flat.Node) !Value {
	text := node.value.replace('_', '')
	if text.contains_any('eE') || text.replace('.', '').len > 15 {
		return g.exact_float_literal(node, text)
	}
	digits := text.replace('.', '')
	if text.count('.') != 1 || digits.len == 0 || digits.len > 15 || !digits.bytes().all(it >= 48 && it <= 57) {
		return g.failure(node, 'expected a decimal float with at most 15 digits and no exponent')
	}
	n := strconv.parse_uint(digits, 10, 64)!
	mut scale := 1.0
	for _ in 0 .. text.all_after('.').len { scale *= 10.0 }
	bits := math.f64_bits(f64(n) / scale)
	g.uses_floats = true
	return g.define('((_ to_fp 11 53) (_ bv${bits} 64))', .float64)
}

// exact_float_literal rounds the literal's exact rational value once, to
// nearest-even binary64, as a correctly rounding C compiler does.
fn (mut g Generator) exact_float_literal(node &flat.Node, text string) !Value {
	mantissa := text.to_lower_ascii().all_before('e')
	exponent_text := if text.to_lower_ascii().contains('e') {
		text.to_lower_ascii().all_after('e')
	} else {
		'0'
	}
	if mantissa.count('.') > 1 || exponent_text.trim_left('+-').len == 0
		|| !exponent_text.trim_left('+-').bytes().all(it.is_digit()) || exponent_text.len > 5 {
		return g.failure(node, 'unsupported float literal')
	}
	fraction := mantissa.all_after('.')
	mut digits := mantissa.replace('.', '').trim_left('0')
	if digits == '' { digits = '0' }
	if !digits.bytes().all(it.is_digit()) || (fraction != mantissa && !fraction.bytes().all(it.is_digit())) {
		return g.failure(node, 'unsupported float literal')
	}
	scale := exponent_text.int() - if mantissa.contains('.') { fraction.len } else { 0 }
	if scale > 400 || scale < -800 {
		return g.failure(node, 'float literal exponent is out of range')
	}
	real := if scale >= 0 {
		'${digits}${'0'.repeat(scale)}.0'
	} else {
		'(/ ${digits}.0 1${'0'.repeat(-scale)}.0)'
	}
	g.uses_floats = true
	g.uses_reals = true
	return g.define('((_ to_fp 11 53) RNE ${real})', .float64)
}

// has_declared_float reports whether an operand of an operator node has a declared
// type. A literal, or a constant or expression of literals, takes the type of the
// other operand instead.
fn (g &Generator) has_declared_float(node &flat.Node, index int, state &State) bool {
	if node.kind !in [.infix, .assign, .selector_assign, .index_assign] || node.children_count != 2 {
		return false
	}
	return g.is_declared_float(g.a.child(node, index), state)
}

fn (g &Generator) is_declared_float(id flat.NodeId, state &State) bool {
	node := g.a.node(id)
	return match node.kind {
		.ident {
			binding := state.bindings[node.value] or { return false }
			!binding.value.typ.is_integer()
		}
		// `math.pi` is a constant of another module, which can be a literal.
		.selector {
			object := g.a.child_node(node, 0)
			object.kind != .ident || object.value in state.bindings
		}
		.index, .call, .cast_expr { true }
		.paren, .prefix { g.is_declared_float(g.a.child(node, 0), state) }
		// Of an operation, only locals count: the type of another integer operand
		// is not known here.
		.infix {
			g.a.children_of(node).any(g.is_declared_local(it, state))
		}
		else { false }
	}
}

fn (g &Generator) is_declared_local(id flat.NodeId, state &State) bool {
	node := g.a.node(id)
	return match node.kind {
		.ident { g.is_declared_float(id, state) }
		.paren, .prefix, .infix { g.a.children_of(node).any(g.is_declared_local(it, state)) }
		else { false }
	}
}

// A computed constant can be evaluated in f64 but yield an f32 local
// after arithmetic. Its evaluation precision alone cannot type the result.
enum FloatPrecision {
	unknown
	narrow
	wide
	computed
}

// transform_const_decl leaves a bare alias alone, but transform_ident_expr
// qualifies references inside arithmetic, signs and parentheses. The C
// backend's untyped_literal_const_key rejects qualified names in initializers.
fn (g &Generator) qualified_float_initializer(id flat.NodeId, module_name string) bool {
	node := g.a.node(id)
	return match node.kind {
		.ident { module_name != 'builtin' && node.value in g.module_constants[module_name] }
		.selector {
			node.children_count == 1 && g.a.child_node(node, 0).kind == .ident
				&& g.a.child_node(node, 0).value in g.file_imports[g.node_source_file(node)]
		}
		.paren, .prefix, .infix {
			g.a.children_of(node).any(g.qualified_float_initializer(it, module_name))
		}
		else { false }
	}
}

// The checker's const_key_for_name filters main.name by its suffix before
// qualification can strip main. A qualified constant in another module
// supplies that suffix, letting the checker find the original main constant.
fn (g &Generator) main_float_intermediate_precision(file string, name string) FloatPrecision {
	if 'main' in g.file_imports[file] { return .unknown }
	mut precision := FloatPrecision.wide
	for owner, constants in g.module_constants {
		if owner == 'main' { continue }
		init := constants[name] or { continue }
		precision = .unknown
		if owner != 'builtin' && init != flat.empty_node && g.main_imports[owner] {
			return .narrow
		}
	}
	return precision
}

// An untyped decimal can keep arithmetic with an f32 in f32, but an
// inferred local initialized from the decimal alone has type f64.
struct ConstantType {
	float_storage Scalar
	numeric_type  string
}

fn (g &Generator) constant_type(a &flat.FlatAst, id flat.NodeId) ConstantType {
	storage := g.inferred_float_storage(a, id, '', none, 0, .ordinary)
	mut typ := match storage {
		.integer { 'int' }
		.float32 { 'f64' }
		else { '' }
	}
	// A cast breaks the untyped literal chain. Keep its exact target
	// so a shift or a cast to a different width cannot agree by accident.
	if storage == .float64 {
		mut node := a.node(id)
		for node.kind == .paren && node.children_count == 1 {
			node = a.child_node(node, 0)
		}
		if node.kind == .cast_expr {
			name := node.value_text()
			if scalar_cast_name(name) || name in ['f32', 'f64', 'usize'] { typ = name }
		}
	}
	return ConstantType{
		float_storage: storage
		numeric_type:  typ
	}
}

// A missing name breaks the chain of untyped literals.
fn (g &Generator) builtin_float_storage(name string) Scalar {
	if name !in g.module_constants['builtin'] { return .float64 }
	info := g.builtin_constant_types[name] or { return .opaque }
	return info.float_storage
}

fn alias_precision(typ Scalar) FloatPrecision {
	return match typ {
		.float32 { FloatPrecision.narrow }
		.integer, .float64 { FloatPrecision.wide }
		else { FloatPrecision.unknown }
	}
}

// The C backend reads the alias in its declaring module. When the checker
// types the surrounding comparison, it looks up the bare target in the
// module containing the comparison. Only an untyped decimal keeps it in f32.
fn (g &Generator) alias_comparison_precision(target string, scope string, state &State) FloatPrecision {
	mut name := target
	for _ in 0 .. 16 {
		if name in state.bindings || name in g.selective_imports[scope] { return .unknown }
		id := g.module_constants[scope][name] or {
			return alias_precision(g.builtin_float_storage(name))
		}
		if id == flat.empty_node { return .unknown }
		node := g.a.node(id)
		if node.kind == .ident {
			name = node.value
			continue
		}
		// Names inside compound initializers can be qualified by transform.
		return alias_precision(g.inferred_float_storage(g.a, id, scope, none, 0, .ordinary))
	}
	return .unknown
}

// Resolve a named operand in its declaring module and follow plain aliases.
fn (g &Generator) named_float_precision(node &flat.Node, state &State, depth int, intermediate bool) FloatPrecision {
	file := g.node_source_file(node)
	mut module_name := g.modules[file]
	if node.kind == .selector {
		if node.children_count != 1 { return .unknown }
		owner := g.a.child_node(node, 0)
		if owner.kind != .ident || owner.value in state.bindings { return .unknown }
		module_name = g.file_imports[file][owner.value] or { return .unknown }
	} else if node.value in state.bindings {
		return .unknown
	}
	mut name := node.value
	// Match the C backend's 16-level limit for literal expressions.
	for level in depth + 1 .. 17 {
		id := g.module_constants[module_name][name] or { return .unknown }
		if int(id) < 0 || int(id) >= g.a.nodes.len { return .unknown }
		value := g.a.node(id)
		if value.kind == .ident {
			name = value.value
			continue
		}
		typ := g.numeric_literal_type(id)
		if intermediate {
			if typ == .float32 { return .narrow }
			if typ != .float64 || !g.untyped_float_operand(id, level) { return .unknown }
			if module_name != 'main' || g.declared_module(file) != 'main' {
				if name != node.value && module_name != g.modules[file] {
					alias := g.a.node(g.module_constants[module_name][node.value])
					return g.alias_comparison_precision(alias.value, g.modules[file], state)
				}
				return .narrow
			}
			return g.main_float_intermediate_precision(file, node.value)
		}
		if value.kind == .cast_expr && value.value_text() == 'f64' { return .wide }
		if typ == .opaque {
			if g.qualified_float_initializer(id, module_name) { return .computed }
			return .unknown
		}
		return if g.untyped_float_operand(id, level) {
			FloatPrecision.narrow
		} else {
			FloatPrecision.wide
		}
	}
	return .unknown
}

// An untyped decimal expression rounds as a whole beside an f32. A
// declared f64 instead widens the operation.
fn (g &Generator) mixed_float_precision(wide flat.NodeId, state &State, depth int) FloatPrecision {
	if depth > 16 { return .unknown }
	if g.numeric_literal_type(wide) in [.integer, .float64] {
		return if g.untyped_float_operand(wide, depth) {
			FloatPrecision.narrow
		} else {
			FloatPrecision.wide
		}
	}
	if g.is_declared_float(wide, state) { return .wide }
	node := g.a.node(wide)
	match node.kind {
		.ident, .selector { return g.named_float_precision(node, state, depth, false) }
		.paren, .prefix {
			if node.children_count == 1 && (node.kind == .paren || node.op in [.plus, .minus]) {
				return g.mixed_float_precision(g.a.child(node, 0), state, depth + 1)
			}
		}
		.infix {
			if node.op in [.plus, .minus, .mul, .div] && node.children_count == 2 {
				left := g.mixed_float_precision(g.a.child(node, 0), state, depth + 1)
				right := g.mixed_float_precision(g.a.child(node, 1), state, depth + 1)
				if left == right { return left }
				// An f64 operand keeps a decimal expression such as f64(x) + 0.1 wide.
				if left in [.narrow, .wide] && right in [.narrow, .wide] {
					return .wide
				}
				if left in [.narrow, .computed] && right in [.narrow, .computed] {
					return .computed
				}
			}
		}
		else {}
	}
	return .unknown
}

// An f32 expression can be rounded before it is widened for comparison.
// A cast or local fixes the type. Keep nested arithmetic conservative when
// the operation receiving the intermediate can itself change the result type.
fn (g &Generator) float_intermediate_precision(id flat.NodeId, state &State, comparison bool, depth int) FloatPrecision {
	if depth > 16 { return .unknown }
	node := g.a.node(id)
	match node.kind {
		.ident, .selector {
			if depth == 0 || (node.kind == .ident && node.value in state.bindings)
				|| (node.kind == .selector && g.is_declared_float(id, state)) {
				return .narrow
			}
			if !comparison { return .unknown }
			return g.named_float_precision(node, state, depth, true)
		}
		.paren, .prefix, .infix {
			next := if node.kind == .infix { depth + 1 } else { depth }
			mut precision := FloatPrecision.narrow
			for child in g.a.children_of(node) {
				part := g.float_intermediate_precision(child, state, comparison, next)
				if part == .unknown { return .unknown }
				if part == .wide { precision = .wide }
			}
			return precision
		}
		else { return .narrow }
	}
}

// When the precision is unknown, a divisor must survive rounding to
// either format. Checking the narrower one covers both signs of zero.
fn (mut g Generator) uncertain_float_divisor(node &flat.Node, divisor Value, mut state State) ! {
	narrow := g.coerce(node, divisor, .float32, false)!
	g.safety(node, 'floating-point divisor is nonzero', '(not (fp.isZero ${narrow.term}))', mut state)
}

// A selector may be an alias whose evaluation and storage precisions differ.
fn (g &Generator) has_imported_float_operand(id flat.NodeId, state &State) bool {
	node := g.a.node(id)
	return match node.kind {
		.selector { !g.is_declared_float(id, state) }
		.paren, .prefix, .infix {
			g.a.children_of(node).any(g.has_imported_float_operand(it, state))
		}
		else { false }
	}
}

// Comparisons and assertion temporaries are typed after transform qualifies
// names in compound initializers. A bare alias still uses the caller's scope.
enum FloatLookup {
	ordinary
	qualified
	bare_alias
	snapshot
}

fn (lookup FloatLookup) initializer(a &flat.FlatAst, init flat.NodeId) FloatLookup {
	if lookup == .ordinary || int(init) < 0 || int(init) >= a.nodes.len { return .ordinary }
	// Transform types an order snapshot. It resolves each name in the module that wrote it.
	if lookup == .snapshot { return .snapshot }
	return if a.node(init).kind == .ident { .bare_alias } else { .qualified }
}

// Match the checker's untyped_numeric_literal_node_info. For inference
// only, keep resolving bare names in the module that declares the local.
// A tree of integer literals alone does not count as an untyped float.
// Without a caller state, classify only expressions independent of name lookup.
// This also keeps signature AST nodes out of the program's name resolver.
fn (g &Generator) inferred_float_storage(a &flat.FlatAst, id flat.NodeId, scope string, state ?&State, depth int, lookup FloatLookup) Scalar {
	if depth > 16 || int(id) < 0 || int(id) >= a.nodes.len { return .opaque }
	node := a.node(id)
	match node.kind {
		.int_literal { return .integer }
		.float_literal { return .float32 }
		// Casts and shifts break the untyped literal chain, even in a
		// larger expression that also contains a decimal literal.
		.cast_expr { return .float64 }
		.ident {
			context := state or { return .opaque }
			file := g.node_source_file(node)
			owner := if lookup in [.qualified, .snapshot] { g.modules[file] } else { scope }
			if node.value in context.bindings || node.value in g.selective_imports[owner] {
				return .opaque
			}
			init := g.module_constants[owner][node.value] or {
				return g.builtin_float_storage(node.value)
			}
			if lookup == .qualified && owner == 'main' && g.declared_module(file) == 'main' {
				match g.main_float_intermediate_precision(file, node.value) {
					.wide { return .float64 }
					.narrow {}
					else { return .opaque }
				}
			}
			return g.inferred_float_storage(a, init, scope, state, depth + 1, lookup.initializer(a, init))
		}
		.selector {
			context := state or { return .opaque }
			if node.children_count != 1 { return .opaque }
			base := a.child_node(node, 0)
			if base.kind != .ident || base.value in context.bindings { return .opaque }
			owner := g.file_imports[g.node_source_file(node)][base.value] or { return .opaque }
			init := g.module_constants[owner][node.value] or { return .opaque }
			return g.inferred_float_storage(a, init, scope, state, depth + 1, lookup.initializer(a, init))
		}
		.paren, .prefix {
			if node.children_count == 1 && (node.kind == .paren || node.op in [.plus, .minus]) {
				return g.inferred_float_storage(a, a.child(node, 0), scope, state, depth + 1, lookup)
			}
		}
		.infix {
			if node.op in [.left_shift, .right_shift, .right_shift_unsigned] { return .float64 }
			if node.children_count == 2 && node.op in [.plus, .minus, .mul, .div, .mod] {
				left := g.inferred_float_storage(a, a.child(node, 0), scope, state, depth + 1, lookup)
				right := g.inferred_float_storage(a, a.child(node, 1), scope, state, depth + 1, lookup)
				if left == .opaque || right == .opaque { return .opaque }
				if left == .float64 || right == .float64 { return .float64 }
				return if left == right { left } else { Scalar.float32 }
			}
		}
		else {}
	}
	return .opaque
}

fn (mut g Generator) comparison_float_peer(node &flat.Node, index int, value Value, state &State) !Value {
	if value.typ == .float32 { return value }
	return match g.mixed_float_precision(g.a.child(node, index), state, 0) {
		.narrow { g.coerce(node, value, .float32, false)! }
		.unknown { Value{ typ: .opaque } }
		else { value }
	}
}

enum FloatUse {
	ordinary
	assertion
	comparison
	snapshot
}

// A call argument or struct field can pass through an inferred temporary
// before the conversion to its declared type.
fn (mut g Generator) float_initializer(id flat.NodeId, typ Scalar, snapshot bool, mut state State) !Value {
	saved := g.expected_enum
	g.expected_enum = ''
	defer { g.expected_enum = saved }
	if snapshot && typ == .float64 {
		return g.expression_with_storage(id, .opaque, .snapshot, mut state)
	}
	return g.expression_for_storage(id, typ, mut state)
}

fn (mut g Generator) float_binary(node &flat.Node, op flat.Op, left_value Value, right_value Value, storage Scalar, use FloatUse, mut state State) !Value {
	mut result_storage := Scalar.void
	// C converts an integer operand to the floating-point type.
	mut left := g.integer_as_float(left_value, right_value.typ)
	mut right := g.integer_as_float(right_value, left_value.typ)
	if (left.comparison_type.is_float() || right.comparison_type.is_float())
		&& left.typ.is_float() && right.typ.is_float() {
		// Both arithmetic results stay wide. Only an untyped decimal
		// beside an inferred f32 rounds before C promotes it for comparison.
		if left.comparison_type == .float32 && !right.comparison_type.is_float() {
			right = g.comparison_float_peer(node, 1, right, state)!
		} else if right.comparison_type == .float32 && !left.comparison_type.is_float() {
			left = g.comparison_float_peer(node, 0, left, state)!
		}
		if left.typ == .opaque || right.typ == .opaque {
			return g.fresh_scalar(g.source_text(node), .boolean)
		}
		left = g.coerce(node, left, .float64, false)!
		right = g.coerce(node, right, .float64, false)!
	} else if left.typ.is_float() && right.typ.is_float() && left.typ != right.typ
		&& node.kind == .infix && node.op == op && node.children_count == 2
		&& op in [.plus, .minus, .mul, .div, .eq, .ne, .lt, .le, .gt, .ge] {
		wide := if left.typ == .float64 { 0 } else { 1 }
		operand := g.a.child(node, wide)
		mut precision := g.mixed_float_precision(operand, state, 0)
		comparison := op in [.eq, .ne, .lt, .le, .gt, .ge]
		if precision == .narrow && !left.captured_f32 && !right.captured_f32 {
			precision = g.float_intermediate_precision(g.a.child(node, 1 - wide), state, comparison, 0)
		}
		infer_computed := precision == .computed && (storage == .opaque || use == .comparison)
		if infer_computed || (storage == .opaque && !g.is_declared_float(operand, state)
			&& g.has_imported_float_operand(operand, state)) {
			scope := g.modules[g.node_source_file(node)]
			lookup := match use {
				.ordinary { FloatLookup.ordinary }
				.snapshot { FloatLookup.snapshot }
				.assertion, .comparison { FloatLookup.qualified }
			}
			inferred := g.inferred_float_storage(g.a, operand, scope, state, 0, lookup)
			result_storage = if inferred == .integer { Scalar.float64 } else { inferred }
		} else if precision == .computed {
			result_storage = storage
		}
		if precision == .wide || (precision == .computed && (result_storage.is_float()
			|| comparison)) {
			left = g.coerce(node, left, .float64, false)!
			right = g.coerce(node, right, .float64, false)!
		} else if precision == .narrow {
			left = g.coerce(node, left, .float32, false)!
			right = g.coerce(node, right, .float32, false)!
		} else if precision == .computed && op == .div && !g.in_contract {
			// Check the actual divisor before any rounding of the quotient.
			g.safety(node, 'floating-point divisor is nonzero', '(not (fp.isZero ${right.term}))', mut state)
			return Value{ typ: .opaque }
		}
	}
	if left.typ != right.typ && (left.typ == .opaque || right.typ == .opaque) && !g.in_contract {
		// The other operand has a floating-point type; its value is unknown.
		known := if left.typ == .opaque { right } else { left }
		unmodeled := if left.typ == .opaque { left } else { right }
		// A declared `f64` operand widens the operation.
		widens := known.typ == .float64 && (unmodeled.type_name == 'f64'
			|| g.has_declared_float(node, if left.typ == .opaque { 1 } else { 0 }, state))
		if !widens
			&& op !in [.eq, .ne, .lt, .le, .gt, .ge] {
			// An `f32` operand may be widened by the other operand, and a literal
			// takes its type, so the result has either type.
			if op == .div {
				divisor := if right.typ == .opaque {
					g.fresh_scalar('right operand', known.typ)
				} else {
					right
				}
				g.uncertain_float_divisor(node, divisor, mut state)!
			}
			return Value{ typ: .opaque }
		}
		if left.typ == .opaque { left = g.fresh_scalar('left operand', right.typ) }
		if right.typ == .opaque { right = g.fresh_scalar('right operand', left.typ) }
	}
	if left.typ != right.typ {
		if !left.typ.is_float() || !right.typ.is_float() || g.in_contract {
			return g.failure(node, 'floating-point operands require identical types')
		}
		// The operand types alone do not determine the evaluation precision.
		if op in [.eq, .ne, .lt, .le, .gt, .ge] {
			return g.fresh_scalar(g.source_text(node), .boolean)
		}
		if op !in [.plus, .minus, .mul, .div, .power] {
			return g.failure(node, 'unsupported floating-point operation')
		}
		if op == .div {
			g.uncertain_float_divisor(node, right, mut state)!
		}
		return Value{ typ: .opaque }
	}
	args := '${left.term} ${right.term}'
	if op in [.eq, .ne] {
		// SMT equality identifies NaNs and distinguishes signed zeros.
		// IEEE comparisons require fp.eq instead.
		equal := '(fp.eq ${args})'
		return g.define(if op == .eq { equal } else { negate(equal) }, .boolean)
	}
	operation := match op {
		.plus { 'add RNE' }
		.minus { 'sub RNE' }
		.mul { 'mul RNE' }
		.div {
			g.safety(node, 'floating-point divisor is nonzero', '(not (fp.isZero ${right.term}))', mut state)
			'div RNE'
		}
		.lt { 'lt' }
		.le { 'leq' }
		.gt { 'gt' }
		.ge { 'geq' }
		.power {
			if g.in_contract { '' } else { 'power' }
		}
		else { '' }
	}
	if operation == '' { return g.failure(node, 'unsupported floating-point operation') }
	result := if op in [.lt, .le, .gt, .ge] { Scalar.boolean } else { left.typ }
	value := if operation == 'power' {
		// C computes it with `pow`; the result can be any number.
		g.fresh_scalar(g.source_text(node), result)
	} else {
		g.define('(fp.${operation} ${args})', result)
	}
	if result.is_float() && 'no_nan' in g.policies[g.function_name] && !g.in_contract {
		g.safety(node, 'floating-point result is not NaN', '(not (fp.isNaN ${value.term}))', mut state)
	}
	if use == .comparison && result_storage.is_float() {
		return Value{ ...value, comparison_type: result_storage }
	}
	// C can widen a rounded f32 result on storage or round an f64 result.
	if result.is_float() && result_storage != .void && result_storage != result {
		if result_storage == .opaque { return Value{ typ: .opaque } }
		stored := g.coerce(node, value, result_storage, false)!
		if use == .assertion && result_storage == .float32 {
			return Value{ ...stored, captured_f32: true }
		}
		return stored
	}
	return value
}

// At an f32 midpoint, rounding a large integer through f64 first can give
// a different result from a direct conversion. TCC and Clang can use either path.
fn (mut g Generator) integer_literal_as_float(value Value, target Scalar) Value {
	g.uses_floats = true
	direct := g.integer_as_float(value, target)
	exact_limit := i64(1) << 53
	if target != .float32 || (value.is_literal && value.literal_integer >= -exact_limit
		&& value.literal_integer <= exact_limit) {
		return direct
	}
	wide := g.integer_as_float(value, .float64)
	via_f64 := g.fresh_scalar('integer rounds through f64', .boolean)
	return g.define('(ite ${via_f64.term} ((_ to_fp 8 24) RNE ${wide.term}) ${direct.term})', .float32)
}

fn (mut g Generator) integer_as_float(value Value, other Scalar) Value {
	if !value.typ.is_integer() || !other.is_float() { return value }
	source := g.actual_type(value)
	conversion := if source.is_unsigned() { 'to_fp_unsigned' } else { 'to_fp' }
	return g.define('((_ ${conversion} ${other.fp_format()}) RNE ${value.term})', other)
}
