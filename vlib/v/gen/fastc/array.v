module fastc

import v.flat
import strings
import strconv
import v.token

// render_fixed_array_layout_argument bridges equal constant dimensions with different
// spellings, keeping value copies and borrowed pointers in their declared representation.
fn (g &Parser) render_fixed_array_layout_argument(tokens []FastcExpressionToken, expected_type u32) ?string {
	if !g.selfhost { return none }
	expected_layout := g.underlying_alias_type(expected_type)
	if !flat.source_type_query(expected_layout).has(.c_fixed_array_prefix) {
		return none
	}
	actual_type := g.infer_expression_type(tokens) or { return none }
	actual_layout := g.underlying_alias_type(actual_type)
	if expected_layout == actual_layout
		|| !flat.source_type_query(actual_layout).has(.c_fixed_array_prefix)
		|| flat.source_type_syntax(expected_layout).c_pointer_count() != flat.source_type_syntax(actual_layout).c_pointer_count() {
		return none
	}
	mut expected_element := fastc_trim_pointer_type(expected_layout)
	mut actual_element := fastc_trim_pointer_type(actual_layout)
	mut checks := []string{}
	for flat.source_type_query(expected_element).has(.c_fixed_array_prefix) && flat.source_type_query(actual_element).has(.c_fixed_array_prefix) {
		checks << '_Static_assert(sizeof(${flat.source_type_name(expected_element)}) == sizeof(${flat.source_type_name(actual_element)}), "incompatible fixed-array dimensions");'
		expected_element = g.underlying_alias_type(fastc_fixed_array_element_type(expected_element) or { return none })
		actual_element = g.underlying_alias_type(fastc_fixed_array_element_type(actual_element) or { return none })
	}
	if expected_element != actual_element { return none }
	value := g.render_call_argument_expression(tokens, actual_type) or { return none }
	if flat.source_type_query(expected_layout).has(.c_pointer_suffix) {
		return '({ ${checks.join(' ')} (${flat.source_type_name(expected_type)})(${value}); })'
	}
	source_name := g.temporary_namespace('fixed_layout') + '_source'
	target_name := g.temporary_namespace('fixed_layout') + '_target'
	return '({ ${checks.join(' ')} ${flat.source_type_name(actual_type)} ${source_name} = (${value}); ${flat.source_type_name(expected_type)} ${target_name}; memcpy(${target_name}.data, ${source_name}.data, sizeof(${target_name}.data)); ${target_name}; })'
}

// dynamic_array_literal_source keeps complex element expressions out of
// C aggregate initializers, which bundled TinyCC on Linux cannot nest safely.
fn (g &Parser) dynamic_array_literal_source(array_type_id u32, element_type u32, items []string) string {
	array_type := flat.source_type_name(array_type_id)
	storage_type := g.collection_storage_type(element_type)
	is_scalar := fastc_is_numeric_expression_type(element_type)
		|| element_type in [flat.source_type_bool, flat.source_type_char, flat.source_type_voidptr,
			fastc_type_byteptr, fastc_type_charptr]
		|| flat.source_type_query(element_type).has(.c_pointer_suffix)
	if is_scalar && !items.any(it.contains('{')) {
		return '((${array_type})builtin__new_array_from_c_array(${items.len}, ${items.len}, sizeof(${storage_type}), (${storage_type}[]){${items.join(',')}}))'
	}
	values_name := g.temporary_namespace('array') + '_literal'
	return fastc_array_values_call_source(storage_type, items, values_name,
		'((${array_type})builtin__new_array_from_c_array(${items.len}, ${items.len}, sizeof(${storage_type}), ${values_name}))')
}

// render_fixed_array_dynamic_argument copies a fixed-array value into the dynamic
// array representation expected by a function or method parameter.
fn (g &Parser) render_fixed_array_dynamic_argument(tokens []FastcExpressionToken, expected_type_source_id u32) ?string {
	if flat.source_type_query(expected_type_source_id).has(.c_pointer_suffix) {
		// A `mut []T` parameter given a fixed array that is already a pointer (a
		// `mut [N]T` parameter of the caller) gets a view of that storage.
		actual_type := g.infer_expression_type(tokens) or { return none }
		if flat.source_type_query(actual_type).has(.c_pointer_suffix) && !flat.source_type_query(actual_type).has(.c_double_pointer_suffix)
			&& fastc_fixed_array_length_id(fastc_trim_pointer_type(g.underlying_alias_type(actual_type))) != none {
			return g.render_fixed_array_as_dynamic(tokens, fastc_trim_pointer_type(expected_type_source_id), true)
		}
		return none
	}
	return g.render_fixed_array_as_dynamic(tokens, expected_type_source_id, false)
}

// render_fixed_array_mut_argument passes a fixed array to a `mut []T` parameter as a view
// of its own storage, so writes through the parameter (`copy(mut fixed, src)`) reach it.
fn (g &Parser) render_fixed_array_mut_argument(tokens []FastcExpressionToken, expected_type_source_id u32) ?string {
	return g.render_fixed_array_as_dynamic(tokens, expected_type_source_id, true)
}

fn (g &Parser) render_fixed_array_as_dynamic(tokens []FastcExpressionToken, expected_type_source_id u32, view bool) ?string {
	expected_type := flat.source_type_name(expected_type_source_id)
	if flat.source_type_query(expected_type_source_id).has(.c_pointer_suffix) || !flat.source_type_query(g.underlying_alias_type(expected_type_source_id)).has(.c_array_prefix) {
		return none
	}
	actual_type := g.infer_expression_type(tokens) or { return none }
	actual_layout := g.underlying_alias_type(actual_type)
	length := fastc_fixed_array_length_id(fastc_trim_pointer_type(actual_layout)) or { return none }
	element_type := g.array_element_type(actual_layout) or { return none }
	expected_element := g.array_element_type(expected_type_source_id) or { return none }
	if g.underlying_alias_type(element_type) != g.underlying_alias_type(expected_element) {
		return none
	}
	size := 'sizeof(${g.collection_storage_type(element_type)})'
	storage_tokens := fastc_strip_paren_tokens(tokens)
	if g.fixed_array_uses_raw_storage(storage_tokens) {
		// Fixed-array parameters use a wrapper value, but this conversion needs
		// the original field/global storage as its C-array source.
		raw := g.render_member_receiver(storage_tokens) or { return none }
		if view {
			return fastc_fixed_array_view(expected_type, length, size, raw)
		}
		return '((${expected_type})builtin__new_array_from_c_array(${length}, ${length}, ${size}, ${raw}))'
	}
	value := g.render_call_argument_expression(tokens, actual_type) or { return none }
	access := if flat.source_type_query(actual_layout).has(.c_pointer_suffix) { '->' } else { '.' }
	if view {
		return fastc_fixed_array_view(expected_type, length, size, '(${value})${access}data')
	}
	temporary := g.temporary_namespace('fixed_argument') + '_value'
	return '({ ${flat.source_type_name(actual_type)} ${temporary} = (${value}); ((${expected_type})builtin__new_array_from_c_array(${length}, ${length}, ${size}, ${temporary}${access}data)); })'
}

// fastc_fixed_array_view is the address of a dynamic array whose elements are the
// fixed array's own storage, for a `mut []T` parameter.
fn fastc_fixed_array_view(array_type string, length string, size string, storage string) string {
	return '(&(${array_type}){.data=(void*)(${storage}), .len=${length}, .cap=${length}, .element_size=${size}})'
}

fn fastc_array_values_call_source(element_type string, items []string, values_name string, call_source string) string {
	mut statements := ['${element_type} ${values_name}[${items.len}];']
	for i, item in items {
		statements << '${values_name}[${i}] = (${item});'
	}
	return '({ ${statements.join(' ')} ${call_source}; })'
}

// render_higher_order_method_expression lowers a trailing `.map/.filter/.any/.all/.count`
// closure method that appears inside a larger expression (`x in arr.map(it.f)`), rather than as
// the whole statement the streaming reader lowers inline. It renders the receiver and the
// `it`-closure from tokens and emits the same statement-expression the reader produces, so the
// magic array methods work as call arguments, membership collections and struct-field values.
fn (g &Parser) render_higher_order_method_expression(tokens []FastcExpressionToken) ?FastcRenderedExpression {
	if tokens.len < 5 || tokens.last().tok != .rpar {
		return none
	}
	// Find the `(` matching the final `)`.
	mut depth := 0
	mut open := -1
	for i := tokens.len - 1; i >= 0; i-- {
		match tokens[i].tok {
			.rpar { depth++ }
			.lpar {
				depth--
				if depth == 0 {
					open = i
					break
				}
			}
			else {}
		}
	}
	if open < 3 || tokens[open - 1].tok != .name || tokens[open - 2].tok != .dot {
		return none
	}
	method := tokens[open - 1].lit
	if method !in ['map', 'filter', 'any', 'all', 'count'] {
		return none
	}
	receiver_tokens := tokens[..open - 2]
	receiver_type := fastc_normalize_inferred_type(g.underlying_alias_type(g.infer_expression_type(receiver_tokens) or {
		return none
	}))
	is_fixed := flat.source_type_query(fastc_trim_pointer_type(receiver_type)).has(.c_fixed_array_prefix)
	if !flat.source_type_query(receiver_type).has(.c_array_prefix) && !is_fixed {
		return none
	}
	element_type := g.array_element_type(receiver_type) or { return none }
	mut closure_tokens := tokens[open + 1..tokens.len - 1].clone()
	if closure_tokens.len == 0 {
		return none
	}
	mut it_name := 'it'
	if closure_tokens[0].tok == .pipe {
		// Explicit closure header `|param|` names the element instead of implicit `it`.
		if closure_tokens.len < 4 || closure_tokens[1].tok != .name
			|| closure_tokens[2].tok != .pipe {
			return none
		}
		it_name = closure_tokens[1].lit
		closure_tokens = closure_tokens[3..].clone()
		if closure_tokens.len == 0 {
			return none
		}
	}
	mut w := unsafe { &Parser(g) }
	collection_type_id := if is_fixed {
		fastc_array_c_type_id(element_type)
	} else {
		fastc_trim_pointer_type(receiver_type)
	}
	collection_type := flat.source_type_name(collection_type_id)
	fastc_register_composite_type(collection_type_id, mut w.composite_types)
	receiver := g.render_method_receiver_expression(receiver_tokens) or { return none }
	receiver_source := receiver.source
	mut collection_source := if flat.source_type_query(receiver_type).has(.c_pointer_suffix) {
		'*(${receiver_source})'
	} else {
		receiver_source
	}
	mut fixed_setup := ''
	if is_fixed {
		name := w.temporary_name('fixed_collection')
		value := g.render_call_argument_expression(receiver_tokens, receiver_type) or { return none }
		fixed_setup = '${flat.source_type_name(receiver_type)} ${name} = (${value});'
		access := if fastc_is_pointer_type(receiver_type) { '->' } else { '.' }
		length := fastc_fixed_array_length_id(fastc_trim_pointer_type(receiver_type)) or { return none }
		collection_source = '((${collection_type}){.data=${name}${access}data, .len=${length}, .cap=${length}, .element_size=sizeof(${g.collection_storage_type(element_type)})})'
	}
	had_it := it_name in g.locals
	saved_it := g.locals[it_name] or { FastcLocal{} }
	it_c_name := fastc_c_identifier(it_name)
	w.locals[it_name] = FastcLocal{
		typ:    element_type
		c_name: it_c_name
	}
	// A closure with a flow-sensitive `&&` narrowing (`it.expr is AnonFn && it.expr.decl.…`) must
	// render through the narrowing renderer so the later conjunct reads the smart-cast member;
	// render_call_argument_expression alone would leave `it.expr.decl` on the un-narrowed boxed
	// value. (The reader's inline higher-order path already does this; this is the render-time path
	// used when the call is a sub-expression of a larger condition.)
	mut closure := ''
	if w.boolean_expression_has_narrowing(closure_tokens) {
		if narrowed := w.render_narrowing_boolean_expression(closure_tokens) {
			closure = narrowed
		}
	}
	if closure == '' {
		closure = g.render_call_argument_expression(closure_tokens, flat.source_type_id('')) or {
			if had_it {
				w.locals[it_name] = saved_it
			} else {
				w.locals.delete(it_name)
			}
			return none
		}
	}
	// A closure ending in a top-level `or {}` block (`arr.map(convert(it) or { it })`) yields
	// the option's value type; inferring the whole expression (which trails the `or`) wraps it
	// wrongly, so infer from the option-producing part before the `or`.
	mut closure_or := -1
	mut closure_or_depth := 0
	for j, ct in closure_tokens {
		match ct.tok {
			.lpar, .lsbr, .lcbr { closure_or_depth++ }
			.rpar, .rsbr, .rcbr { closure_or_depth-- }
			.key_or {
				if closure_or_depth == 0 && closure_or < 0 {
					closure_or = j
				}
			}
			else {}
		}
	}
	mut inferred_closure_type := u32(0)
	if closure_or > 0 {
		inferred_closure_type = g.option_value_type_for_expression(closure_tokens[..closure_or])
		if inferred_closure_type == 0 {
			inferred_closure_type = g.infer_expression_type(closure_tokens[..closure_or]) or { u32(0) }
		}
	} else {
		inferred_closure_type = g.infer_expression_type(closure_tokens) or { u32(0) }
	}
	mut closure_type := fastc_normalize_inferred_type(inferred_closure_type)
	// A bare function is applied to each element (`items.map(convert)`).
	if closure_tokens.len == 1 && closure_tokens[0].tok == .name
		&& closure_tokens[0].lit != it_name {
		function_key := w.unqualified_function_key(closure_tokens[0].lit)
		if signature := w.functions[function_key] {
			closure = '${closure}(${it_c_name})'
			closure_type = signature.return_type
		}
	}
	if had_it {
		w.locals[it_name] = saved_it
	} else {
		w.locals.delete(it_name)
	}
	if method == 'map' && closure_type == u32(0) {
		return none
	}
	src := w.temporary_name('collection')
	dst := w.temporary_name('mapped')
	idx := w.temporary_name('index')
	elem := w.temporary_name('element')
	mut lowered := ''
	mut result_type := collection_type_id
	element_storage_type := g.collection_storage_type(element_type)
	closure_storage_type := g.collection_storage_type(closure_type)
	index_type := fastc_output_c_type('int')
	if method == 'map' {
		result_type = fastc_array_c_type_id(closure_type)
		fastc_register_composite_type(result_type, mut w.composite_types)
		lowered = '({ ${collection_type} ${src} = (${collection_source}); ${flat.source_type_name(result_type)} ${dst} = (${flat.source_type_name(result_type)})builtin____new_array(0, ${src}.len, sizeof(${closure_storage_type})); for (${index_type} ${idx} = 0; ${idx} < ${src}.len; ${idx}++) { ${element_storage_type} ${it_c_name} = ((${element_storage_type} *)${src}.data)[${idx}]; ${closure_storage_type} ${elem} = (${closure}); builtin__array_push((array *)&${dst}, &${elem}); } ${dst}; })'
	} else if method == 'filter' {
		lowered = '({ ${collection_type} ${src} = (${collection_source}); ${collection_type} ${dst} = (${collection_type})builtin____new_array(0, ${src}.len, sizeof(${element_storage_type})); for (${index_type} ${idx} = 0; ${idx} < ${src}.len; ${idx}++) { ${element_storage_type} ${it_c_name} = ((${element_storage_type} *)${src}.data)[${idx}]; if (${closure}) { builtin__array_push((array *)&${dst}, &${it_c_name}); } } ${dst}; })'
	} else if method == 'count' {
		result_type = flat.source_type_int
		lowered = '({ ${collection_type} ${src} = (${collection_source}); ${index_type} ${dst} = 0; for (${index_type} ${idx} = 0; ${idx} < ${src}.len; ${idx}++) { ${element_storage_type} ${it_c_name} = ((${element_storage_type} *)${src}.data)[${idx}]; if (${closure}) { ${dst}++; } } ${dst}; })'
	} else {
		result_type = flat.source_type_bool
		initial := if method == 'all' { 'true' } else { 'false' }
		condition := if method == 'all' { '!(${closure})' } else { closure }
		matched := if method == 'all' { 'false' } else { 'true' }
		lowered = '({ ${collection_type} ${src} = (${collection_source}); bool ${dst} = ${initial}; for (${index_type} ${idx} = 0; ${idx} < ${src}.len; ${idx}++) { ${element_storage_type} ${it_c_name} = ((${element_storage_type} *)${src}.data)[${idx}]; if (${condition}) { ${dst} = ${matched}; } } ${dst}; })'
	}
	if fixed_setup != '' { lowered = '({ ${fixed_setup} ${lowered}; })' }
	return FastcRenderedExpression{
		source: lowered
		typ:    result_type
	}
}

// fastc_is_empty_fixed_array_literal reports whether the tokens are `[N]T{}` — a fixed-size array
// literal (a size between the brackets) with an empty, zeroing initializer.
fn fastc_is_empty_fixed_array_literal(tokens []FastcExpressionToken) bool {
	if tokens.len < 5 || tokens[0].tok != .lsbr || tokens[1].tok == .rsbr {
		return false
	}
	if tokens[tokens.len - 1].tok != .rcbr || tokens[tokens.len - 2].tok != .lcbr {
		return false
	}
	// A `]` must close the size brackets somewhere before the element type / `{}`.
	for t in tokens {
		if t.tok == .rsbr {
			return true
		}
	}
	return false
}

// global_fixed_array_is_raw reports whether the global `key` can be a fixed array in raw C
// storage. A global pointer to a fixed array (`__global p &[4]int`) holds a plain pointer.
fn (g &Parser) global_fixed_array_is_raw(key string) bool {
	typ := g.global_types.type_id(key) or { return true }
	return !flat.source_type_query(typ).has(.c_pointer_suffix)
}

fn (g &Parser) fixed_array_uses_raw_storage(tokens []FastcExpressionToken) bool {
	if tokens.len == 1 {
		if tokens[0].lit in g.locals {
			return false
		}
		key := g.unqualified_global_key(tokens[0].lit) or { return false }
		return g.global_fixed_array_is_raw(key)
	}
	if tokens.len >= 3 && tokens[tokens.len - 2].tok == .dot && tokens.last().tok == .name {
		// A module-qualified fixed array (`util.name_char_table`) mirrors the bare-name case: a
		// `__global` is raw C storage, but a const is a FixedArray struct indexed through `.data`.
		// Only a genuine struct-field fixed array is always raw C storage.
		if tokens.len == 3 && tokens[0].tok == .name && tokens[0].lit in g.imports
			&& tokens[0].lit !in g.locals {
			key := fastc_global_key(g.imports[tokens[0].lit], tokens[2].lit)
			return key in g.globals && g.global_fixed_array_is_raw(key)
		}
		if owner_type := g.infer_expression_type(tokens[..tokens.len - 2]) {
			if field := g.struct_field_metadata(owner_type, tokens.last().lit) {
				if flat.source_type_query(field.typ).has(.c_pointer_suffix) {
					return false
				}
				// A field typed by an alias of a fixed array (`m Mat` with
				// `type Mat = [16]f32`) is stored as the fixed-array struct.
				if !flat.source_type_query(field.typ).has(.c_fixed_array_prefix)
					&& g.declared_kinds[g.semantic_type_key(field.typ)] == .alias_ {
					return false
				}
			}
		}
		return true
	}
	if tokens.len >= 4 && tokens.last().tok == .rsbr {
		mut depth := 0
		for i := tokens.len - 1; i >= 0; i-- {
			if tokens[i].tok == .rsbr {
				depth++
			} else if tokens[i].tok == .lsbr {
				depth--
				if depth == 0 {
					if i <= 0 {
						return false
					}
					// An element of a dynamic array or of a map (`s.rows[i]` in `rows [][4]u32`)
					// is a FixedArray value, which keeps its elements in `.data`.
					base_type := g.infer_expression_type(tokens[..i]) or { u32(0) }
					if base_type != u32(0) {
						base_query := flat.source_type_query(fastc_trim_pointer_type(g.map_type_through_alias(base_type)))
						if base_query.has(.c_array_prefix) || base_query.has(.c_map_prefix) {
							return false
						}
					}
					// A fixed array nested inside a raw struct field remains raw C array
					// storage after indexing (`s[0]` in `u32 s[4][256]`).
					return g.fixed_array_uses_raw_storage(tokens[..i])
				}
			}
		}
	}
	return false
}

fn (g &Parser) render_array_access_expression(tokens []FastcExpressionToken) ?FastcRenderedExpression {
	if g.member_smartcasts.len > 0 {
		if path := fastc_indexed_member_chain_path(tokens) {
			if cast := g.member_smartcasts[path] {
				if cast.variants.ids.len <= 1 {
					return FastcRenderedExpression{ source: cast.source, typ: cast.typ }
				}
			}
		}
	}
	// A pre-rendered synthetic base atom (e.g. a string interpolation `'${x}'[0]`, folded into
	// one token carrying its C text in `.source`) is `.string`, not `.name`; accept it too so
	// the index applies to the rendered string rather than reaching the raw renderer.
	if tokens.len < 4 || (tokens[0].tok !in [.name, .string, .lpar, .lsbr] && !tokens[0].has_source()) || tokens.last().tok != .rsbr {
		return none
	}
	mut open := -1
	mut depth := 0
	for i := tokens.len - 1; i >= 0; i-- {
		if tokens[i].tok == .rsbr {
			depth++
		} else if tokens[i].tok == .lsbr {
			depth--
			if depth == 0 {
				open = i
				break
			}
		}
	}
	if open <= 0 {
		return none
	}
	mut prefix_depth := 0
	for prefix_index, item in tokens[..open] {
		if item.tok in [.lpar, .lsbr, .lcbr] {
			prefix_depth++
		} else if item.tok in [.rpar, .rsbr, .rcbr] {
			prefix_depth--
		} else if prefix_depth == 0 && (item.tok.is_assignment()
			|| (item.tok.is_infix() && !(prefix_index == 0 && item.tok in [.mul, .amp, .and, .plus,
				.minus]))
			|| item.tok in [.key_in, .not_in]) {
			// A trailing index binds to the final operand of `x + values[i]`,
			// rather than indexing the entire arithmetic or assignment prefix.
			return none
		} else if prefix_depth == 0 && prefix_index > 0 && item.tok in [.plus, .minus, .mul, .div,
			.mod, .left_shift, .right_shift, .right_shift_unsigned, .amp, .pipe, .xor, .eq, .ne,
			.lt, .gt, .le, .ge, .and, .logical_or]
			&& tokens[prefix_index - 1].tok in [.name, .number, .string, .char, .rpar, .rsbr, .rcbr] {
			// `'0x' + s[0..2]`: a binary operator after an operand leaves the brackets
			// indexing its right operand, not the whole expression before them.
			return none
		}
	}
	close := fastc_matching_delimiter(tokens, open, .lsbr, .rsbr) or { return none }
	if close != tokens.len - 1 {
		return none
	}
	// A fully-wrapping paren pair around the base (`(*names)[i]`) is stripped so the deref base
	// logic below sees `*names`; an interior group stays balanced.
	base_tokens := fastc_strip_paren_tokens(tokens[..open])
	// `cond && m[k]` / `a || arr[i]`: a top-level `&&`/`||` in the base means the `[…]` indexes
	// its right operand, not the whole boolean; leave it to the logical/map renderers so the
	// slice/index path does not treat `(cond && m)` as an array.
	if fastc_top_level_boolean_split(base_tokens, .and) != none || fastc_top_level_boolean_split(base_tokens, .logical_or) != none {
		return none
	}
	mut base_type := g.infer_expression_type(base_tokens) or { return none }
	// A `mut` reference local (`for mut word in words`, a `mut` parameter) is a C pointer to
	// the value it names, so `word[i]` indexes that value, not the pointer as a C array.
	mut is_reference_base := g.is_reference_local_base(base_tokens, base_type)
	if is_reference_base {
		pointee := flat.source_type_syntax(base_type).c_pointer_base()
		pointee_layout := g.underlying_alias_type(pointee)
		if flat.source_type_query(pointee_layout).has(.c_map_prefix) {
			// A map entry is not an array element; the map renderers read and update it.
			return none
		}
		if pointee_layout == flat.source_type_string {
			base_type = pointee
		} else {
			is_reference_base = false
		}
	}
	base_layout_type := g.underlying_alias_type(base_type)
	if flat.source_type_query(fastc_trim_pointer_type(base_layout_type)).has(.c_map_prefix) {
		// Pointer-to-map reads use map lookup, including compound keys in boolean operands.
		return none
	}
	base_source := if is_reference_base {
		'(*(${g.resolved_root_expression_name(base_tokens[0].lit)}))'
	} else if base_tokens.len == 1 && base_tokens[0].has_source() {
		// A pre-rendered synthetic base token (e.g. an `(x as T).field` group the reader
		// already lowered and folded into one token) carries its C text in `.source`, not
		// `.lit`; reading `.lit` here would yield an empty collection (`array_get(, i)`).
		base_tokens[0].source_text()
	} else if base_tokens.len == 1 && base_tokens[0].tok == .string {
		// A string-literal base (`"0123456789abcdef"[i]`): render the C string so the string
		// index below lowers to `string_at`, not a raw C index on the `string` struct.
		literal := fastc_c_string(base_tokens[0].lit) or { return none }
		if g.selfhost { '_S(${literal})' } else { literal }
	} else if g.selfhost && base_tokens.len > 1 && base_tokens.last().tok in [.not, .question]
		&& !fastc_trailing_not_marks_fixed_array_literal(base_tokens) {
		// `f(.a, b)![i]` indexes the propagated value of the call.
		propagation := g.render_option_propagation(base_tokens[..base_tokens.len - 1]) or {
			return none
		}
		propagation.source
	} else if base_tokens.len >= 2 && base_tokens[0].tok == .mul {
		// `(*names)[i]` indexes through a pointer-to-array; render the pointee array value.
		inner := g.render_member_receiver(base_tokens[1..]) or {
			g.render_raw_expression_tokens(base_tokens[1..]) or { return none }
		}
		'*(${inner})'
	} else if base_tokens.len == 1 {
		g.resolved_root_expression_name(base_tokens[0].lit)
	} else if literal_base := g.render_array_literal_argument(base_tokens, base_type) {
		literal_base.source
	} else if nested_base := g.render_array_access_expression(base_tokens) {
		nested_base.source
	} else if map_base := g.render_map_expression(base_tokens) {
		// A map lookup that yields an array (`m[k][i]`, `m[k].field`) is the index base;
		// its read value feeds the outer access.
		map_base.source
	} else if raw_base := g.render_raw_expression_tokens(base_tokens) {
		if method_base := g.render_method_call_expression(base_tokens, raw_base) {
			method_base.source
		} else if call_base := g.render_missing_call_arguments(base_tokens) {
			// A free-function-call receiver (`options_after(a, [x])#[1..]`) must have its
			// arguments lowered (array/map literals, propagation) rather than reused raw.
			call_base.source
		} else if member_base := g.render_member_receiver(base_tokens) {
			member_base
		} else {
			raw_base
		}
	} else if member_base := g.render_member_receiver(base_tokens) {
		member_base
	} else {
		return none
	}
	range_index := fastc_top_level_token_index(tokens, open + 1, close, .dotdot) or { -1 }
	if range_index >= 0 {
		start := if range_index == open + 1 {
			'0'
		} else {
			g.render_membership_candidate(tokens[open + 1..range_index], flat.source_type_id('int')) or { return none }
		}
		omitted_end := range_index + 1 == close
		is_fixed_array := flat.source_type_query(base_layout_type).has(.c_fixed_array_prefix)
		is_raw_fixed_array := is_fixed_array && g.fixed_array_uses_raw_storage(base_tokens)
		// The reader folds a call base (`make_values()[1..]`) into one token carrying its C
		// text. It is still an expression, so the omitted end reads the length from a
		// temporary instead of evaluating the call a second time.
		base_is_expression := base_tokens.len > 1 || (base_tokens[0].source_text().contains('(')
			&& !flat.source_type_query(base_type).has(.c_pointer_suffix))
		needs_receiver_temporary := omitted_end && base_is_expression && !is_raw_fixed_array
		receiver_name := '__vf_slice_receiver'
		receiver_source := if needs_receiver_temporary { receiver_name } else { base_source }
		receiver_is_pointer := flat.source_type_query(base_type).has(.c_pointer_suffix) && !needs_receiver_temporary
		access := if receiver_is_pointer { '->' } else { '.' }
		end := if omitted_end {
			if is_fixed_array {
				fastc_fixed_array_length_id(fastc_trim_pointer_type(base_layout_type)) or { return none }
			} else if base_layout_type == flat.source_type_string && !g.selfhost {
				'INT64_MAX'
			} else {
				'${receiver_source}${access}len'
			}
		} else {
			g.render_membership_candidate(tokens[range_index + 1..close], flat.source_type_id('int')) or { return none }
		}
		mut slice_type := if base_layout_type == flat.source_type_string {
			flat.source_type_string
		} else {
			fastc_trim_pointer_type(base_type)
		}
		// `a#[i..j]` counts a negative bound from the end and clamps instead of panicking.
		gated := tokens[open].lit == '#'
		if gated && is_fixed_array {
			return none
		}
		mut slice_source := if base_layout_type == flat.source_type_string {
			substr := if gated { 'builtin__string_substr_ni' } else { 'builtin__string_substr' }
			'${substr}(${if receiver_is_pointer { '*' } else { '' }}(${receiver_source}), ${start}, ${end})'
		} else if is_fixed_array {
			// Slicing a fixed array yields a NEW dynamic array copied from the element
			// range; the raw `u8 x[N]` / wrapped `.data` storage differs by receiver kind.
			element := g.array_element_type(fastc_trim_pointer_type(base_layout_type)) or { return none }
			norm_element := fastc_normalize_inferred_type(element)
			data_expr := if is_raw_fixed_array {
				'(${receiver_source})'
			} else {
				'(${receiver_source})${access}data'
			}
			slice_len := '((${end}) - (${start}))'
			slice_type = fastc_array_c_type_id(norm_element)
			mut w := unsafe { &Parser(g) }
			fastc_register_composite_type(slice_type, mut w.composite_types)
			'((${flat.source_type_name(slice_type)})builtin__new_array_from_c_array(${slice_len}, ${slice_len}, sizeof(${flat.source_type_name(norm_element)}), &((${data_expr})[${start}])))'
		} else {
			array_value := if receiver_is_pointer {
				'*(${receiver_source})'
			} else {
				receiver_source
			}
			if gated {
				'builtin__array_slice_ni(${array_value}, ${start}, ${end})'
			} else {
				'builtin__array_slice(${array_value}, ${start}, ${end})'
			}
		}
		if needs_receiver_temporary {
			receiver_decl_type := g.declaration_c_type(base_type, base_source)
			slice_source = '({ ${receiver_decl_type} ${receiver_name} = (${base_source}); ${slice_source}; })'
		}
		return FastcRenderedExpression{
			source: slice_source
			typ:    slice_type
		}
	}
	is_array_pointer := flat.source_type_query(base_type).has(.c_pointer_suffix) && g.array_element_type(base_type) != none
	element_type := if is_array_pointer {
		g.array_element_type(base_type) or { return none }
	} else if flat.source_type_query(base_type).has(.c_pointer_suffix) {
		flat.source_type_syntax(base_type).c_pointer_base()
	} else if base_layout_type == flat.source_type_string {
		flat.source_type_u8
	} else {
		g.array_element_type(base_type) or { return none }
	}
	index_source := g.render_membership_candidate(tokens[open + 1..close], flat.source_type_id('int')) or { return none }
	if base_layout_type == flat.source_type_string {
		if g.direct_array_access && !flat.source_type_query(base_type).has(.c_pointer_suffix) {
			return FastcRenderedExpression{
				source: '((${base_source}).str[${index_source}])'
				typ:    element_type
			}
		}
		return FastcRenderedExpression{
			source: 'builtin__string_at(${base_source}, ${index_source})'
			typ:    element_type
		}
	}
	is_raw_fixed_array := flat.source_type_query(base_type).has(.c_fixed_array_prefix) && g.fixed_array_uses_raw_storage(base_tokens)
	// An alias of a fixed array (`type Gf = [16]i64`) is laid out as the array it names.
	if fixed_length := fastc_fixed_array_length_id(g.underlying_alias_type(fastc_trim_pointer_type(base_type))) {
		checked_index := 'builtin__v_fixed_index(${index_source}, ${fixed_length})'
		if is_raw_fixed_array {
			return FastcRenderedExpression{
				source: '((${base_source})[${checked_index}])'
				typ:    element_type
			}
		}
		access := if flat.source_type_query(base_type).has(.c_pointer_suffix) { '->' } else { '.' }
		// `->` reads the trailing `*` as a pointer to the array (a `mut` fixed-array
		// parameter), so its element type is the array's, without that `*`.
		pointee_element_type := (g.fixed_array_pointee_element_type(base_type, base_tokens) or { element_type })
		return FastcRenderedExpression{
			source: '((${base_source})${access}data[${checked_index}])'
			typ:    pointee_element_type
		}
	}
	if is_raw_fixed_array {
		return FastcRenderedExpression{
			source: '((${base_source})[${index_source}])'
			typ:    element_type
		}
	}
	if flat.source_type_query(base_type).has(.c_pointer_suffix) && !is_array_pointer {
		return FastcRenderedExpression{
			source: '((${base_source})[${index_source}])'
			typ:    element_type
		}
	}
	array_value := if flat.source_type_query(base_type).has(.c_pointer_suffix) {
		'*(${base_source})'
	} else {
		base_source
	}
	if g.direct_array_access {
		return FastcRenderedExpression{
			source: '(((${g.collection_storage_type(element_type)} *)(${array_value}).data)[${index_source}])'
			typ:    element_type
		}
	}
	return FastcRenderedExpression{
		source: '(*(${g.collection_storage_type(element_type)} *)builtin__array_get(${array_value}, ${index_source}))'
		typ:    element_type
	}
}

// is_reference_local_base reports whether `base_tokens` name a `mut` reference local, whose C
// variable points at the V value it stands for and is dereferenced on use.
fn (g &Parser) is_reference_local_base(base_tokens []FastcExpressionToken, base_type u32) bool {
	if base_tokens.len != 1 || base_tokens[0].tok != .name || base_tokens[0].has_source()
		|| !flat.source_type_query(base_type).has(.c_pointer_suffix) {
		return false
	}
	local := g.locals[base_tokens[0].lit] or { return false }
	return local.is_reference
}

fn (g &Parser) render_array_inc_dec_expression(tokens []FastcExpressionToken) ?FastcRenderedExpression {
	if tokens.len < 5 || tokens.last().tok !in [.inc, .dec] {
		return none
	}
	indexed := g.render_array_access_expression(tokens[..tokens.len - 1]) or { return none }
	return FastcRenderedExpression{
		source: '${indexed.source}${tokens.last().tok.str()}'
		typ:    indexed.typ
	}
}

fn (g &Parser) render_nested_array_access_expression(tokens []FastcExpressionToken, rendered_expression string) ?FastcRenderedExpression {
	if tokens.len < 3 {
		return none
	}
	mut rendered := rendered_expression
	mut changed := false
	for i := tokens.len - 2; i >= 0; i-- {
		if tokens[i].tok != .name || tokens[i + 1].tok != .lsbr {
			continue
		}
		// A name after `.` is a field, not a new root expression. Treating it as
		// a local can replace the field suffix inside its owning expression. Render
		// the complete member-rooted access instead, preserving embedded promotion.
		if i > 0 && tokens[i - 1].tok == .dot {
			close := fastc_matching_delimiter(tokens, i + 1, .lsbr, .rsbr) or { continue }
			start := fastc_method_receiver_start(tokens, i + 1)
			if start >= i {
				continue
			}
			access_tokens := tokens[start..close + 1]
			raw_access := g.render_raw_expression_tokens(access_tokens) or { continue }
			replacement := g.render_array_access_expression(access_tokens) or { continue }
			mut needle := raw_access
			if !fastc_contains(rendered, needle) {
				// Pointer-member lowering may already have changed the base from dots to arrows
				// (`g.a.nodes[i]` -> `g->a->nodes[i]`) before the dynamic-array index is
				// rewritten. Reconstruct that spelling from the complete member base.
				if member_base := g.render_member_receiver(tokens[start..i + 1]) {
					index_source := g.render_membership_candidate(tokens[i + 2..close], flat.source_type_id('int')) or {
						continue
					}
					pointer_needle := '${member_base}[${index_source}]'
					if fastc_contains(rendered, pointer_needle) {
						needle = pointer_needle
					}
				}
			}
			replaced := fastc_replace_c_root_identifier(rendered, needle, replacement.source)
			if replaced != rendered {
				rendered = replaced
				changed = true
			}
			continue
		}
		close := fastc_matching_delimiter(tokens, i + 1, .lsbr, .rsbr) or { continue }
		if close <= i + 1 {
			continue
		}
		if fastc_expression_tokens_contain_range(tokens, i + 2, close, .dotdot) {
			access_tokens := tokens[i..close + 1]
			raw_access := g.render_raw_expression_tokens(access_tokens) or { continue }
			replacement := g.render_array_access_expression(access_tokens) or { continue }
			replaced := fastc_replace(rendered, raw_access, replacement.source)
			if replaced.str != rendered.str {
				rendered = replaced
				changed = true
			}
			continue
		}
		index_source := g.render_membership_candidate(tokens[i + 2..close], flat.source_type_id('int')) or { continue }
		base_source := g.resolved_root_expression_name(tokens[i].lit)
		mut needle := '${base_source}[${index_source}]'
		// `a[i][j]`: the chained indexes are one access.
		mut access_end := close
		for access_end + 1 < tokens.len && tokens[access_end + 1].tok == .lsbr {
			next_close := fastc_matching_delimiter(tokens, access_end + 1, .lsbr, .rsbr) or { break }
			if fastc_expression_tokens_contain_range(tokens, access_end + 2, next_close, .dotdot) {
				break
			}
			next_index := g.render_membership_candidate(tokens[access_end + 2..next_close], flat.source_type_id('int')) or {
				break
			}
			needle += '[${next_index}]'
			access_end = next_close
		}
		mut member_end := access_end + 1
		for member_end + 1 < tokens.len && tokens[member_end].tok == .dot
			&& tokens[member_end + 1].tok == .name {
			if member_end + 2 < tokens.len && tokens[member_end + 2].tok == .lpar { break }
			member_end += 2
		}
		mut replacement := g.render_array_access_expression(tokens[i..access_end + 1]) or { continue }
		if member_end > access_end + 1 {
			if member := g.render_indexed_member_receiver(tokens[i..member_end]) {
				for part in tokens[access_end + 1..member_end] {
					needle += if part.tok == .name { part.lit } else { part.tok.str() }
				}
				replacement = member
			}
		}
		if fastc_contains(rendered, needle) {
			// A method receiver may already contain the lowered direct access
			// `((s).str[i])`; the raw `s[i]` suffix there is a struct member, not
			// another root access to lower.
			replaced := fastc_replace_c_root_identifier(rendered, needle, replacement.source)
			if replaced != rendered {
				rendered = replaced
				changed = true
			}
		}
	}
	for open, item in tokens {
		if item.tok != .lsbr || open == 0 || tokens[open - 1].tok != .rpar {
			continue
		}
		close := fastc_matching_delimiter(tokens, open, .lsbr, .rsbr) or { continue }
		if close <= open + 1
			|| fastc_expression_tokens_contain_range(tokens, open + 1, close, .dotdot) {
			continue
		}
		start := fastc_method_receiver_start(tokens, open)
		if start >= open || tokens[start].tok != .name {
			continue
		}
		access_tokens := tokens[start..close + 1]
		replacement := g.render_array_access_expression(access_tokens) or { continue }
		raw_access := g.render_raw_expression_tokens(access_tokens) or { '' }
		if raw_access != '' && fastc_contains(rendered, raw_access) {
			rendered = fastc_replace(rendered, raw_access, replacement.source)
			changed = true
			continue
		}
		base_tokens := tokens[start..open]
		raw_base := g.render_raw_expression_tokens(base_tokens) or { continue }
		method_base := g.render_method_call_expression(base_tokens, raw_base) or { continue }
		index_source := g.render_membership_candidate(tokens[open + 1..close], flat.source_type_id('int')) or {
			continue
		}
		needle := '${method_base.source}[${index_source}]'
		replaced := fastc_replace(rendered, needle, replacement.source)
		if replaced.str != rendered.str {
			rendered = replaced
			changed = true
		}
	}
	if !changed {
		return none
	}
	// Index lowering can expose a pointer-valued element or pointer field later in
	// the same chain (`items[i].scope.parent`). Finish that promotion here so callers
	// that return this rewrite directly do not leave a C `.` on a pointer value.
	if pointer_members := g.render_pointer_member_access_expression(tokens, rendered) {
		rendered = pointer_members.source
	}
	inferred_type := (g.infer_expression_type(tokens) or { u32(0) })
	return FastcRenderedExpression{
		source: rendered
		typ:    inferred_type
	}
}

// render_indexed_member_receiver renders an index and the field chain that follows it while
// preserving the exact pointer type of each field (`branches[i].scope` where `scope` is `&Scope`).
fn (g &Parser) render_indexed_member_receiver(tokens []FastcExpressionToken) ?FastcRenderedExpression {
	mut close := -1
	for i := tokens.len - 1; i >= 0; i-- {
		if tokens[i].tok == .rsbr {
			close = i
			break
		}
	}
	if close < 0 {
		return none
	}
	indexed := g.render_array_access_expression(tokens[..close + 1]) or { return none }
	mut source := indexed.source
	mut current_type := indexed.typ
	mut i := close + 1
	for i < tokens.len {
		if i + 1 >= tokens.len || tokens[i].tok != .dot || tokens[i + 1].tok != .name {
			return none
		}
		field := g.struct_field_metadata(current_type, tokens[i + 1].lit) or { return none }
		for storage_name in field.storage_path {
			separator := if fastc_is_pointer_type(g.underlying_alias_type(current_type)) {
				'->'
			} else {
				'.'
			}
			source += separator + fastc_c_identifier(storage_name)
			current_type = g.struct_direct_member_type(current_type, storage_name)
			if current_type == u32(0) {
				return none
			}
		}
		separator := if fastc_is_pointer_type(g.underlying_alias_type(current_type)) {
			'->'
		} else {
			'.'
		}
		field_source := source + separator + fastc_c_identifier(field.name)
		source = if field.is_shared_pointer { '*(${field_source})' } else { field_source }
		current_type = field.typ
		i += 2
	}
	return FastcRenderedExpression{
		source: source
		typ:    current_type
	}
}

fn (g &Parser) resolved_root_expression_name(name string) string {
	if name in g.locals {
		return g.local_c_name(name)
	}
	if constant_name := g.constants[fastc_constant_key(g.module_name, name)] {
		return constant_name
	}
	if constant_name := g.constants[name] {
		return constant_name
	}
	if global_key := g.unqualified_global_key(name) {
		return g.globals[global_key]
	}
	// A local/parameter whose name is a C keyword (`short`, `default`) is emitted as
	// `__vf_keyword_<name>`; return that so an index base matches the render_raw buffer
	// spelling and its lowered `string_at`/`array_get` receiver is the real variable.
	return fastc_c_identifier(name)
}

// fastc_inline_array_element_equality compares two dynamic-array values element-wise as a
// statement-expression, used for `x in [][]T` membership where the array elements themselves
// cannot be compared with C `==`. The inner element type must be a scalar or string.
fn (g &Parser) fastc_inline_array_element_equality(array_type_source_id u32, left string, right string) !string {
	array_type := flat.source_type_name(array_type_source_id)
	inner_element := g.array_element_type(array_type_source_id) or { return error('no element type') }
	if flat.source_type_query(g.underlying_alias_type(inner_element)).has(.c_array_prefix) {
		// A further-nested array element would need another loop level; not supported yet.
		return error('nested array element')
	}
	inner_storage := g.collection_storage_type(inner_element)
	inner_comparison := if fastc_trim_pointer_type(g.underlying_alias_type(inner_element)) == flat.source_type_string {
		'builtin__string_eq(((${inner_storage} *)__vf_meq_l.data)[__vf_meq_k], ((${inner_storage} *)__vf_meq_r.data)[__vf_meq_k])'
	} else {
		'(((${inner_storage} *)__vf_meq_l.data)[__vf_meq_k] == ((${inner_storage} *)__vf_meq_r.data)[__vf_meq_k])'
	}
	return '({ ${array_type} __vf_meq_l = (${left}); ${array_type} __vf_meq_r = (${right}); bool __vf_meq = (__vf_meq_l.len == __vf_meq_r.len); for (int __vf_meq_k = 0; __vf_meq && __vf_meq_k < __vf_meq_l.len; __vf_meq_k++) { if (!${inner_comparison}) { __vf_meq = false; break; } } __vf_meq; })'
}

fn (g &Parser) render_membership_candidate(tokens []FastcExpressionToken, expected_type_source_id u32) ?string {
	return g.render_membership_candidate_with_raw(tokens, expected_type_source_id, '', false)
}

fn (g &Parser) render_membership_candidate_with_raw(tokens []FastcExpressionToken, expected_type_source_id u32, rendered_expression string, special_already_missed bool) ?string {
	rendered := g.render_membership_candidate_source(tokens, expected_type_source_id, rendered_expression, special_already_missed)?
	// A subject narrowed earlier in the same condition (`e is string && e !in xs`) reads
	// through the variant pointer; the membership test compares its value.
	if expected_type_source_id != 0 && !flat.source_type_query(expected_type_source_id).has(.c_pointer_suffix) && g.member_smartcasts.len > 0
		&& g.expression_uses_member_smartcast(tokens) {
		actual := fastc_normalize_inferred_type(g.infer_expression_type(tokens) or { u32(0) })
		if flat.source_type_query(actual).has(.c_pointer_suffix)
			&& flat.source_type_syntax(actual).c_pointer_base() == expected_type_source_id {
			return fastc_narrowed_variant_value(rendered, expected_type_source_id)
		}
	}
	return rendered
}

fn (g &Parser) render_membership_candidate_source(tokens []FastcExpressionToken, expected_type_source_id u32, rendered_expression string, special_already_missed bool) ?string {
	if tokens.len == 1 && tokens[0].has_source() {
		// A synthetic atom (an `or`-unwrap, interpolation, etc.) carries its complete C
		// spelling in `source`; use it verbatim rather than re-rendering its bare `lit`.
		return tokens[0].source_text()
	}
	if tokens.len == 2 && tokens[0].tok == .dot && tokens[1].tok == .name && g.declared_kinds[g.semantic_type_key(expected_type_source_id)] == .enum_ {
		return '${flat.source_type_name(fastc_trim_pointer_type(expected_type_source_id))}__${tokens[1].lit}'
	}
	if array_access := g.render_array_access_expression(tokens) {
		return array_access.source
	}
	raw := if special_already_missed {
		rendered_expression
	} else {
		g.render_raw_expression_tokens(tokens) or { return none }
	}
	if !special_already_missed {
		if special := g.render_special_expression(tokens, raw) {
			return special.source
		}
	}
	if map_expression := g.render_map_expression(tokens) {
		return map_expression.source
	}
	if method_expression := g.render_method_call_expression(tokens, raw) {
		return method_expression.source
	}
	if call_expression := g.render_missing_call_arguments(tokens) {
		return call_expression.source
	}
	if pointer_members := g.render_pointer_member_access_expression(tokens, raw) {
		return pointer_members.source
	}
	if member_source := g.render_member_receiver(tokens) {
		return member_source
	}
	if tokens.len >= 4 && tokens[0].tok == .name && tokens[1].tok == .lpar && tokens.last().tok == .rpar {
		if cast_type := fastc_primitive_c_type(tokens[0].lit) {
			close := fastc_matching_rpar(tokens, 1) or { return none }
			if close == tokens.len - 1 {
				inner := g.render_membership_candidate(tokens[2..close], flat.source_type_id('')) or { return none }
				return '((${fastc_output_c_type(cast_type)})(${inner}))'
			}
		}
	}
	if promoted := g.render_leading_member_chain_promotion(tokens, expected_type_source_id) {
		return promoted
	}
	return raw
}

// render_leading_member_chain_promotion handles a compound expression that begins
// with a member chain reaching an EMBEDDED field (`ss.pos + 2`), which the pure
// member-chain renderer rejects because of the trailing operator. It promotes the
// leading chain and renders the rest recursively. Returns none unless the leading
// chain is actually an embedded access, so every other expression keeps its
// byte-for-byte raw form.
fn (g &Parser) render_leading_member_chain_promotion(tokens []FastcExpressionToken, expected_type_source_id u32) ?string {
	if tokens.len < 4 || tokens[0].tok != .name {
		return none
	}
	mut chain_end := 1
	for chain_end + 1 < tokens.len && tokens[chain_end].tok == .dot && tokens[chain_end + 1].tok == .name {
		chain_end += 2
	}
	// Need `root.field` (chain_end >= 3) followed by an arithmetic operator; a pure
	// member chain (chain_end == tokens.len) has no trailing token and is handled
	// upstream, so bail before indexing past the end.
	if chain_end < 3 || chain_end >= tokens.len {
		return none
	}
	operator := tokens[chain_end]
	if operator.tok !in [.plus, .minus, .mul, .div, .mod] {
		return none
	}
	chain_source := g.render_member_receiver(tokens[..chain_end]) or { return none }
	if !fastc_contains(chain_source, '__embedded_') {
		return none
	}
	rest_source := g.render_membership_candidate(tokens[chain_end + 1..], expected_type_source_id) or {
		return none
	}
	return '${chain_source} ${operator.tok.str()} ${rest_source}'
}

fn (g &Parser) render_raw_expression_tokens(tokens []FastcExpressionToken) ?string {
	return g.render_raw_expression_tokens_impl(tokens, false)
}

fn (g &Parser) render_raw_expression_prefix(tokens []FastcExpressionToken) ?string {
	return g.render_raw_expression_tokens_impl(tokens, true)
}

fn (g &Parser) render_raw_expression_tokens_impl(tokens []FastcExpressionToken, allow_incomplete_casts bool) ?string {
	if direct := g.render_raw_local_direct_member(tokens) { return direct }
	if tokens.len == 1 {
		item := tokens[0]
		if item.has_source() {
			return item.source_text()
		}
		return match item.tok {
			.name { g.resolved_expression_name(item.lit, .unknown) }
			.number {
				if g.selfhost {
					fastc_c_selfhost_number(item.lit)
				} else {
					fastc_c_number(item.lit) or { return none }
				}
			}
			.string {
				literal := fastc_c_string(item.lit) or { return none }
				if g.selfhost { '_S(${literal})' } else { literal }
			}
			.char {
				if item.lit.starts_with('c:') {
					fastc_c_string("'" + item.lit['c:'.len..] + "'") or { return none }
				} else {
					fastc_c_rune(item.lit) or { return none }
				}
			}
			.key_true { '((bool)true)' }
			.key_false { '((bool)false)' }
			.key_nil { 'NULL' }
			.key_none { '(Option){.state=2}' }
			else {
				if item.lit == '' { item.tok.str() } else { item.lit }
			}
		}
	}
	mut result := strings.new_builder(32)
	mut cast_closes := []int{}
	mut cast_open := -1
	mut previous_module_separator := false
	mut skip_until := -1
	for i, item in tokens {
		if i <= skip_until {
			continue
		}
		mut piece := item.lit
		map_length_receiver_type := if item.tok == .dot {
			g.map_length_receiver_type(tokens, i) or { u32(0) }
		} else {
			u32(0)
		}
		if item.tok == .right_shift_unsigned {
			// V's logical right shift `>>>` has no C spelling; on the unsigned operand it is
			// always applied to (V code casts to an unsigned type first, e.g. `u64(x) >>> n`)
			// a plain C `>>` is the logical shift.
			piece = '>>'
		}
		module_separator := item.tok == .dot && g.expression_dot_is_module_separator(tokens, i)
		if item.tok in [.amp, .and] && fastc_token_is_prefix_operator(tokens, i) {
			mut cast_open_index := i + 1
			for cast_open_index < tokens.len && tokens[cast_open_index].tok in [.amp, .and, .name,
				.dot] {
				cast_open_index++
			}
			if cast_open_index < tokens.len && tokens[cast_open_index].tok == .lpar {
				if cast_end := fastc_matching_rpar(tokens, cast_open_index) {
					if cast := g.render_cast_expression(tokens[i..cast_end + 1]) {
						result.write_string(cast.source)
						skip_until = cast_end
						continue
					}
				}
			}
		}
		is_direct_pointer_cast := item.tok in [.amp, .and] && fastc_token_is_prefix_operator(tokens, i) && i + 2 < tokens.len && tokens[i + 1].tok == .name && tokens[i + 2].tok == .lpar && (fastc_primitive_c_type(tokens[i + 1].lit) != none || g.resolve_declared_type_key(tokens[i + 1].lit) != none)
		is_c_pointer_cast := item.tok in [.amp, .and] && fastc_token_is_prefix_operator(tokens, i) && i + 4 < tokens.len && tokens[i + 1].tok == .name && tokens[i + 1].lit == 'C' && tokens[i + 2].tok == .dot && tokens[i + 3].tok == .name && tokens[i + 4].tok == .lpar
		if item.tok == .key_sizeof && i + 1 < tokens.len && tokens[i + 1].tok == .lpar {
			piece = item.tok.str()
			if close := fastc_matching_rpar(tokens, i + 1) {
				if pointer_sizeof := g.render_pointer_type_sizeof(tokens[i..close + 1]) {
					piece = pointer_sizeof.source
					skip_until = close
				}
			}
		} else if item.has_source() {
			// Synthetic expression atoms (an `or` unwrap, interpolation, anonymous
			// function, etc.) carry their complete C spelling in `source`. Preserve it
			// when the atom is nested inside a larger binary or call expression.
			piece = item.source_text()
		} else if is_direct_pointer_cast || is_c_pointer_cast {
			piece = ''
		} else if item.tok == .name && i + 1 < tokens.len && tokens[i + 1].tok == .lpar {
			is_member_call := i > 0 && tokens[i - 1].tok == .dot
			mut cast_type := if is_member_call {
				''
			} else {
				fastc_primitive_c_type(item.lit) or { '' }
			}
			is_c_cast := i >= 2 && tokens[i - 2].tok == .name && tokens[i - 2].lit == 'C' && tokens[i - 1].tok == .dot && item.lit.len > 0 && 'C.${item.lit}' !in g.functions && fastc_call_has_one_argument(tokens, i + 1) && (item.lit[0].is_capital() || fastc_source_type_key_exists(g.declared_types, '#Cstruct#${item.lit}') || fastc_source_type_key_exists(g.declared_types, '#Ctypedef#${item.lit}'))
			if is_c_cast {
				cast_type = if fastc_source_type_key_exists(g.declared_types, '#Cstruct#${item.lit}') {
					'struct ${item.lit}'
				} else {
					item.lit
				}
			}
			if cast_type == '' && !is_member_call {
				if type_key := g.resolve_declared_type_key(item.lit) {
					cast_type = fastc_c_declared_type_name(flat.source_type_name(type_key))
				}
			}
			if cast_type != '' {
				pointer_token := if i > 0 && tokens[i - 1].tok in [.amp, .and] && fastc_token_is_prefix_operator(tokens, i - 1) {
					tokens[i - 1].tok
				} else if is_c_cast && i >= 3 && tokens[i - 3].tok in [.amp, .and] && fastc_token_is_prefix_operator(tokens, i - 3) {
					tokens[i - 3].tok
				} else {
					token.Token.unknown
				}
				pointer_suffix := '*'.repeat(if pointer_token == .and {
					2
				} else if pointer_token == .amp {
					1
				} else {
					0
				})
				physical_cast_type := if is_c_cast {
					cast_type
				} else {
					fastc_output_c_type(cast_type)
				}
				piece = '((${physical_cast_type}${pointer_suffix})('
				close := fastc_matching_rpar(tokens, i + 1) or {
					if !allow_incomplete_casts { return none }
					tokens.len
				}
				cast_open = i + 1
				cast_closes << close
			} else {
				previous := if i == 0 { token.Token.unknown } else { tokens[i - 1].tok }
				piece = if previous == .dot {
					item.lit
				} else {
					g.resolved_expression_name(item.lit, previous)
				}
			}
		} else if item.tok == .lpar && i == cast_open {
			piece = ''
		} else if item.tok == .rpar && i in cast_closes {
			piece = '))'
		} else if item.tok == .number {
			piece = if g.selfhost && i + 1 < tokens.len && tokens[i + 1].tok == .left_shift {
				fastc_shift_operand_number(fastc_c_selfhost_number(item.lit))
			} else if g.selfhost {
				fastc_c_selfhost_number(item.lit)
			} else {
				fastc_c_number(item.lit) or { return none }
			}
		} else if item.tok == .string {
			if item.has_source() {
				piece = item.source_text()
			} else {
				literal := fastc_c_string(item.lit) or { return none }
				piece = if g.selfhost { '_S(${literal})' } else { literal }
			}
		} else if item.tok == .char {
			piece = if item.lit.starts_with('c:') {
				fastc_c_string("'" + item.lit['c:'.len..] + "'") or { return none }
			} else {
				fastc_c_rune(item.lit) or { return none }
			}
		} else if item.tok == .key_true {
			piece = '((bool)true)'
		} else if item.tok == .key_false {
			piece = '((bool)false)'
		} else if item.tok == .key_nil {
			piece = 'NULL'
		} else if item.tok == .key_none {
			piece = '(Option){.state=2}'
		} else if item.tok == .name {
			previous := if i == 0 { token.Token.unknown } else { tokens[i - 1].tok }
			piece = if previous == .dot && item.lit == 'len'
				&& g.map_length_receiver_type(tokens, i - 1) != none {
				'count'
			} else if previous == .dot && i + 1 < tokens.len && tokens[i + 1].tok == .lpar {
				item.lit
			} else if previous == .dot && previous_module_separator {
				// The module prefix already makes a qualified keyword-named constant safe
				// (`orm.float` -> `orm__float`), so do not sanitize the member by itself.
				item.lit
			} else if i >= 2 && previous == .dot && tokens[i - 2].tok == .name && g.is_enum_type_name(tokens[i - 2].lit) {
				// An enum type prefix likewise makes keyword-named fields safe
				// (`TokenKind.float` -> `TokenKind__float`).
				item.lit
			} else if i >= 2 && previous == .dot && tokens[i - 2].tok == .name && tokens[i - 2].lit == 'C' {
				item.lit
			} else if previous == .dot {
				fastc_c_identifier(item.lit)
			} else if previous == .comma && fastc_token_is_offsetof_member(tokens, i) {
				fastc_c_identifier(item.lit)
			} else {
				g.resolved_expression_name(item.lit, previous)
			}
		} else if item.tok == .dot && map_length_receiver_type != u32(0) {
			piece = if flat.source_type_query(map_length_receiver_type).has(.c_pointer_suffix) {
				'->data->'
			} else {
				'.data->'
			}
		} else if item.tok == .dot && i > 0 && tokens[i - 1].tok == .name && tokens[i - 1].lit in g.imports && tokens[i - 1].lit !in g.locals && (i < 2 || tokens[i - 2].tok != .dot) {
			// An imported module name qualifies only at the start of a chain; `v.pref.os.str()`
			// accesses the field `os`, not the `os` module, even when that module is imported. A
			// LOCAL of the same name (`for token in … { token.starts_with(…) }`) shadows the module.
			piece = '__'
		} else if item.tok == .dot && i > 0 && tokens[i - 1].tok == .name && tokens[i - 1].lit == 'C' {
			piece = ''
		} else if item.tok == .dot && !module_separator && i >= 3 && tokens[i - 2].tok == .dot {
			start := fastc_method_receiver_start(tokens, i)
			receiver := tokens[start..i]
			if receiver_type_source_id := g.infer_member_access_type(receiver, 0, receiver.len) {
				receiver_type := receiver_type_source_id

				piece = if fastc_is_pointer_type(g.underlying_alias_type(receiver_type)) {
					'->'
				} else {
					'.'
				}
			} else {
				piece = '.'
			}
		} else if item.tok == .dot && i > 0 && tokens[i - 1].tok == .name && g.local_is_pointer(tokens[i - 1].lit) {
			piece = '->'
		} else if item.tok == .dot && i > 0 && tokens[i - 1].tok == .name && tokens[i - 1].lit !in g.locals && g.is_enum_type_name(tokens[i - 1].lit) {
			piece = '__'
		} else if item.tok == .dot && module_separator {
			piece = '__'
		} else if piece == '' {
			piece = item.tok.str()
		}
		if previous_module_separator && item.tok == .name && i + 1 < tokens.len
			&& tokens[i + 1].tok == .lpar {
			if compact_name, prefix_len := g.compact_qualified_function_call(tokens, i) {
				result.go_back(prefix_len)
				piece = compact_name
			}
		}
		if result.len > 0 && fastc_needs_space(result.last(), piece) && !module_separator && !previous_module_separator {
			result.write_u8(` `)
		}
		result.write_string(piece)
		previous_module_separator = module_separator
	}
	return g.render_enum_alias_member_references(tokens, fastc_take_string(mut result))
}

// __offsetof's second argument names a field even when a local or function has its name.
// Raw rendering is also used for nested calls and array elements, after the
// streaming expression reader has already resolved the field correctly.
fn fastc_token_is_offsetof_member(tokens []FastcExpressionToken, index int) bool {
	prefix := tokens[..index + 1]
	open := fastc_innermost_open_index(prefix)
	return open > 0 && prefix[open].tok == .lpar && prefix[open - 1].lit == '__offsetof'
		&& fastc_call_argument_index(prefix, open) == 1
}

fn (g &Parser) expression_dot_is_module_separator(tokens []FastcExpressionToken, index int) bool {
	if index <= 0 || index >= tokens.len || tokens[index].tok != .dot || tokens[index - 1].tok != .name {
		return false
	}
	previous_name := tokens[index - 1].lit
	// An imported module name is only a qualifier at the start of a member chain.
	// In `app.config.value`, `config` is a field even when the file imports `config`.
	// A LOCAL of the same name shadows the module (`for token in … { token.starts_with(…) }` with
	// the `token` module imported), so `token.method(…)` is a method call, not a module function.
	if (index < 2 || tokens[index - 2].tok != .dot) && previous_name !in g.locals && (previous_name in g.imports || previous_name == 'C' || g.is_enum_type_name(previous_name)) {
		return true
	}
	if index < 3 || tokens[index - 2].tok != .dot || tokens[index - 3].tok != .name {
		return false
	}
	imported_module := g.imports[tokens[index - 3].lit] or { return false }
	type_key := flat.source_type_existing_id(fastc_type_key(imported_module, previous_name)) or { return false }
	return g.underlying_enum_type_key(type_key) != none
}

fn fastc_token_is_prefix_operator(tokens []FastcExpressionToken, index int) bool {
	if index == 0 {
		return true
	}
	// `?` and `!` can start an optional cast / negation or propagate an
	// existing operand. Only the latter makes the following operator binary.
	if tokens[index - 1].tok in [.question, .not] {
		return fastc_token_is_prefix_operator(tokens, index - 1)
	}
	return !fastc_token_ends_operand(tokens[index - 1].tok)
}

fn (g &Parser) array_initializer_type(tokens []FastcExpressionToken) ?u32 {
	if tokens.len == 1 && tokens[0].tok == .name {
		if typ := g.type_from_expression_tokens(tokens) {
			query := flat.source_type_query(typ)
			if query.has(.c_array_prefix) || query.has(.c_fixed_array_prefix) { return typ }
		}
	}
	if tokens.len < 3 {
		return none
	}
	mut index := 0
	mut dimensions := 0
	mut fixed_length := ''
	if tokens.len >= 4 && tokens[0].tok == .lsbr && tokens[1].tok in [.name, .number] && tokens[2].tok == .rsbr {
		fixed_length = if tokens[1].tok == .name {
			constant_key := fastc_constant_key(g.module_name, tokens[1].lit)
			g.constants[constant_key] or { fastc_c_constant_name(g.module_name, tokens[1].lit) }
		} else {
			fastc_c_selfhost_number(tokens[1].lit)
		}
		dimensions = 1
		index = 3
	} else if tokens.len >= 5 && tokens[0].tok == .lsbr && tokens[1].tok in [.name, .number, .lpar] {
		// `[mod.size]T{}` spells its length as a type does; `[size + 1]T{}` folds it.
		close := fastc_matching_delimiter(tokens, 0, .lsbr, .rsbr) or { -1 }
		if close > 1 && close + 1 < tokens.len && tokens[close + 1].tok != .lcbr {
			size := tokens[1..close]
			length_source, position := fastc_fixed_length_expression(size, 0, 1, g.module_name, g.imports, g.declared_types) or { return none }
			if position != size.len { return none }
			fixed_length = length_source
			dimensions = 1
			index = close + 1
		}
	}
	for index + 1 < tokens.len && tokens[index].tok == .lsbr && tokens[index + 1].tok == .rsbr {
		dimensions++
		index += 2
	}
	if dimensions == 0 || index >= tokens.len {
		return none
	}
	mut element_type := g.type_from_expression_tokens(tokens[index..]) or {
		// Each fixed dimension is part of the initializer's element type.
		g.array_initializer_type(tokens[index..]) or { u32(0) }
	}
	if element_type == 0 && tokens[index].tok == .name && tokens[index].lit == 'thread' {
		// `[]thread` / `[]thread T` is an array of spawned-thread handles. All handles
		// share one C layout; the void handle for a bare `thread`, or one keyed by the
		// thread's value type `T` so `.wait()` recovers it.
		if index + 1 == tokens.len {
			element_type = flat.source_type_composition_one(.fastc_thread_handle, 0)
		} else if value_type_source_id := g.type_from_expression_tokens(tokens[index + 1..]) {
			value_type := value_type_source_id

			element_type = flat.source_type_composition_one(.fastc_thread_handle,
				fastc_normalize_inferred_type(value_type))
		}
	}
	if element_type == u32(0) {
		return none
	}
	if fixed_length != '' {
		// `[N][]T{}`: the dynamic dimensions after the fixed one are its element type.
		mut fixed_element_type := element_type
		for _ in 1 .. dimensions {
			fixed_element_type = fastc_array_c_type_id(fixed_element_type)
		}
		return fastc_fixed_array_type_id(fixed_length, fixed_element_type)
	}
	mut result := element_type
	for _ in 0 .. dimensions {
		result = fastc_array_c_type_id(result)
	}
	return result
}

fn fastc_initializer_type_start(tokens []FastcExpressionToken) int {
	mut depth := 0
	mut start := 0
	for i, item in tokens {
		if item.tok in [.lpar, .lsbr, .lcbr] {
			depth++
		} else if item.tok in [.rpar, .rsbr, .rcbr] {
			depth--
		} else if depth == 0 && (item.tok.is_assignment() || item.tok in [.left_shift, .right_shift,
			.right_shift_unsigned, .plus, .minus, .div, .mod, .eq, .ne, .lt, .gt, .le, .ge, .and,
			.logical_or, .comma, .key_return, .key_in, .not_in]) {
			// The literal's type spelling ends at the `{`; anything before an assignment,
			// binary operator, or separator (`c.cache << []i8{…}`) belongs to a preceding
			// operand and must not be folded into the type.
			start = i + 1
		}
	}
	return start
}

fn (g &Parser) map_initializer_type(tokens []FastcExpressionToken) ?u32 {
	map_type := g.type_from_expression_tokens(tokens) or { return none }
	if flat.source_type_query(map_type).has(.c_map_prefix) {
		return map_type
	}
	// `Counts{}` for `type Counts = map[string]int` makes an empty map too. It keeps the
	// alias as its type, so methods declared on the alias still apply.
	if aliased := g.map_type_of(map_type) {
		if !fastc_is_pointer_type(aliased) {
			return map_type
		}
	}
	return none
}

fn (g &Parser) type_from_expression_tokens(tokens []FastcExpressionToken) ?u32 {
	if typ := g.type_from_expression_tokens_bytes(tokens) {
		return flat.source_type_id(typ)
	}
	return none
}

// fixed_array_type_from_expression_tokens reads `[N]T`, the payload of an option cast
// such as `?[4]f32(none)`. Elsewhere `[N]T` starts an array initializer, not a type.
fn (g &Parser) fixed_array_type_from_expression_tokens(tokens []FastcExpressionToken) ?u32 {
	if tokens.len < 4 || tokens[0].tok != .lsbr || tokens[1].tok !in [.name, .number]
		|| tokens[2].tok != .rsbr {
		return none
	}
	element_type := g.type_from_expression_tokens(tokens[3..]) or { return none }
	length := if tokens[1].tok == .name {
		g.constants[fastc_constant_key(g.module_name, tokens[1].lit)] or {
			fastc_c_constant_name(g.module_name, tokens[1].lit)
		}
	} else {
		fastc_c_selfhost_number(tokens[1].lit)
	}
	return fastc_fixed_array_type_id(length, element_type)
}

fn (g &Parser) type_from_expression_tokens_bytes(tokens []FastcExpressionToken) ?string {
	if tokens.len == 0 {
		return none
	}
	mut pointers := 0
	mut start := 0
	for start < tokens.len && tokens[start].tok in [.amp, .and, .mul] {
		pointers += if tokens[start].tok == .and { 2 } else { 1 }
		start++
	}
	if start >= tokens.len {
		return none
	}
	remaining := tokens[start..]
	if remaining[0].tok == .question && remaining.len > 1 {
		payload := g.type_from_expression_tokens(remaining[1..]) or {
			g.fixed_array_type_from_expression_tokens(remaining[1..]) or { return none }
		}
		return fastc_typed_option_type(payload) + '*'.repeat(pointers)
	}
	if remaining.len >= 3 && remaining[0].tok == .lsbr && remaining[1].tok == .rsbr {
		element_type := g.type_from_expression_tokens_bytes(remaining[2..]) or {
			// `[][N]T`: a dynamic array of fixed arrays.
			flat.source_type_name(g.fixed_array_type_from_expression_tokens(remaining[2..]) or {
				return none
			})
		}
		return fastc_array_c_type(element_type) + '*'.repeat(pointers)
	}
	if remaining.len >= 5 && remaining[0].tok == .name && remaining[0].lit == 'map' && remaining[1].tok == .lsbr {
		close := fastc_matching_delimiter(remaining, 1, .lsbr, .rsbr) or { return none }
		if close <= 2 || close + 1 >= remaining.len {
			return none
		}
		key_type := g.type_from_expression_tokens_bytes(remaining[2..close]) or { return none }
		value_type := g.type_from_expression_tokens_bytes(remaining[close + 1..]) or { return none }
		return fastc_map_c_type(key_type, value_type) + '*'.repeat(pointers)
	}
	if remaining.len >= 2 && remaining[0].tok == .name && remaining[0].lit == 'chan' {
		// Channels use one erased runtime representation. Still validate the element
		// spelling so an arbitrary trailing expression is not accepted as a type.
		_ := g.type_from_expression_tokens_bytes(remaining[1..]) or { return none }
		return 'chan' + '*'.repeat(pointers)
	}
	if remaining[0].tok == .name && remaining[0].lit == 'thread' {
		value_type := if remaining.len == 1 {
			''
		} else if remaining.len == 2 && remaining[1].tok in [.not, .question] {
			if remaining[1].tok == .not { '__v_result' } else { 'Option' }
		} else {
			g.type_from_expression_tokens_bytes(remaining[1..]) or { return none }
		}
		return fastc_thread_type_name(value_type) + '*'.repeat(pointers)
	}
	if remaining.len == 1 && remaining[0].tok == .name {
		name := remaining[0].lit
		// Casts probe every called name (`f(x)`). The callable, array, map and option
		// spellings below are recognized by their text, so only those are interned.
		if name.starts_with('__vf_callable_')
			&& fastc_callable_signature(flat.source_type_id(name)) != none {
			return name + '*'.repeat(pointers)
		}
		mut base := fastc_primitive_c_type(name) or { '' }
		if base == '' {
			if type_key := g.resolve_declared_type_key(name) {
				base = fastc_c_declared_type_name(flat.source_type_name(type_key))
			} else if name.starts_with('Array_') || name.starts_with('Map_')
				|| name.starts_with('FixedArray_') || (name.starts_with('__vf_option_')
				&& fastc_typed_option_payload(flat.source_type_id(name)) != none) {
				base = name
			} else {
				return none
			}
		}
		return base + '*'.repeat(pointers)
	}
	if remaining.len == 3 && remaining[0].tok == .name && remaining[1].tok == .dot && remaining[2].tok == .name {
		if remaining[0].lit == 'C' {
			raw_type := remaining[2].lit
			if fastc_source_type_key_exists(g.declared_types, '#Cstruct#${raw_type}') {
				return 'struct ${raw_type}' + '*'.repeat(pointers)
			}
			if fastc_source_type_key_exists(g.declared_types, '#Ctypedef#${raw_type}') {
				return raw_type + '*'.repeat(pointers)
			}
			if 'C.${raw_type}' in g.functions {
				return none
			}
			if raw_type.len == 0 || !raw_type[0].is_capital() {
				return none
			}
			return raw_type + '*'.repeat(pointers)
		}
		module_name := g.imports[remaining[0].lit] or { return none }
		type_key := fastc_type_key(module_name, remaining[2].lit)
		if !fastc_source_type_key_exists(g.declared_types, type_key) {
			return none
		}
		return fastc_c_declared_type_name(type_key) + '*'.repeat(pointers)
	}
	return none
}

fn fastc_array_initializer_c_type(array_type_id u32) string {
	array_type := flat.source_type_name(array_type_id)
	length := fastc_fixed_array_length_id(array_type_id) or { return array_type }
	element_type := fastc_fixed_array_element_type(array_type_id) or { return array_type }
	return 'FixedArray_${fastc_fixed_array_length_part(length)}_${flat.source_type_name(fastc_composite_part_id(element_type))}'
}

// fastc_collect_referenced_fixed_array_types finds every `FixedArray_<len>_FASTC_ARRAY_OF_<elem>`
// type name that appears in already-emitted C and registers a typedef for it. Fixed arrays used
// only as a function return type, parameter, or struct field are spelled with this raw marker name
// by the signature scanner but — unlike array literals — never pass through the expression renderer
// that would register them, so their typedef would otherwise be missing.
fn fastc_collect_referenced_fixed_array_types(source string, mut fixed_array_types flat.TypeTextBindings) {
	mut i := 0
	for i < source.len {
		i = source.index_after('FixedArray_', i) or { break }
		if i > 0 && fastc_identifier_byte(source[i - 1]) {
			i += 'FixedArray_'.len
			continue
		}
		mut end := i + 'FixedArray_'.len
		for end < source.len && fastc_identifier_byte(source[end]) {
			end++
		}
		name := source[i..end]
		if fastc_contains(name, '_FASTC_ARRAY_OF_') && !fixed_array_types.contains(name) {
			// A registered nested initializer alias contains its element's marker;
			// it already names a valid wrapper, rather than a new scanner type.
			fastc_register_fixed_array_type(flat.source_type_id(name), mut fixed_array_types)
		}
		i = end
	}
}

// fastc_collect_referenced_fixed_array_type registers fixed-array identifier tokens in a type ID.
fn fastc_collect_referenced_fixed_array_type(type_id u32, mut fixed_array_types flat.TypeTextBindings) {
	for name_id in flat.source_type_syntax(type_id).words() {
		if flat.source_type_query(name_id).has(.c_fixed_array_prefix)
			&& flat.source_type_syntax(name_id).fastc_array_marker()
			&& !fixed_array_types.contains(flat.source_type_name(name_id)) {
			fastc_register_fixed_array_type(name_id, mut fixed_array_types)
		}
	}
}

// fastc_register_fixed_array_type includes the element wrappers of nested fixed arrays. A
// pointer to a fixed array (`&[4]int`) registers the wrapper that it points to.
fn fastc_register_fixed_array_type(typ u32, mut fixed_array_types flat.TypeTextBindings) {
	array_type := fastc_trim_pointer_type(typ)
	if _ := fastc_fixed_array_length_id(array_type) {
		element_type := fastc_fixed_array_element_type(array_type) or { return }
		fastc_register_fixed_array_type(element_type, mut fixed_array_types)
		// Use the expression renderer's key so declarations and literals share one typedef.
		key := fastc_array_initializer_c_type(array_type)
		if !fixed_array_types.contains(key) {
			fixed_array_types.set_id(key, array_type)
		}
	}
}

// fastc_generate_fixed_array_declarations returns the forward typedefs of the wrappers and
// their definitions. A struct that precedes the definitions can hold a pointer to a wrapper.
fn fastc_generate_fixed_array_declarations(fixed_array_types flat.TypeTextBindings) (string, string) {
	mut names := fixed_array_types.keys()
	names.sort()
	mut forward := strings.new_builder(256)
	mut out := strings.new_builder(256)
	mut emitted := map[string]bool{}
	for name in names {
		fastc_write_fixed_array_declaration(name, fixed_array_types, mut emitted, mut forward, mut out)
	}
	if out.len > 0 {
		out.writeln('')
	}
	return fastc_take_string(mut forward), fastc_take_string(mut out)
}

fn fastc_write_fixed_array_declaration(name string, fixed_array_types flat.TypeTextBindings, mut emitted map[string]bool, mut forward strings.Builder, mut out strings.Builder) {
	if name in emitted {
		return
	}
	array_type := fixed_array_types.value_id(name)
	length := fastc_fixed_array_length_id(array_type) or { return }
	element_type := fastc_fixed_array_element_type(array_type) or { return }
	element_key := fastc_array_initializer_c_type(fastc_trim_pointer_type(element_type))
	if fixed_array_types.contains(element_key) {
		fastc_write_fixed_array_declaration(element_key, fixed_array_types, mut emitted, mut forward, mut out)
	}
	declaration_name := if flat.source_type_composition_one(.fastc_composite_part, array_type) == array_type {
		flat.source_type_name(array_type)
	} else {
		name
	}
	forward.writeln('typedef struct ${declaration_name} ${declaration_name};')
	out.writeln('struct ${declaration_name} { ${fastc_output_c_type(flat.source_type_name(element_type))} data[${length}]; };')
	if name != declaration_name {
		forward.writeln('typedef ${declaration_name} ${name};')
	}
	emitted[name] = true
}

fn fastc_expression_list_items(tokens []FastcExpressionToken, start int, end int) ![][]FastcExpressionToken {
	if start == end {
		return [][]FastcExpressionToken{}
	}
	mut result := [][]FastcExpressionToken{}
	mut item_start := start
	mut parens := 0
	mut brackets := 0
	mut braces := 0
	for i in start .. end {
		match tokens[i].tok {
			.lpar {
				parens++
			}
			.rpar {
				parens--
			}
			.lsbr {
				brackets++
			}
			.rsbr {
				brackets--
			}
			.lcbr {
				braces++
			}
			.rcbr {
				braces--
			}
			.comma, .semicolon {
				if parens == 0 && brackets == 0 && braces == 0 {
					if item_start == i {
						if tokens[i].tok == .semicolon {
							item_start = i + 1
							continue
						}
						return error('empty expression-list item')
					}
					// Items are consumed while `tokens` is alive and never mutated, so views are safe.
					item := unsafe { tokens[item_start..i] }
					result << item
					item_start = i + 1
				}
			}
			else {}
		}
	}
	if item_start == end {
		return result
	}
	item := unsafe { tokens[item_start..end] }
	result << item
	return result
}

// constant_integer_sum folds `a + b - c` over constant_integer_term from `start`, returning
// the value and the position after it.
fn (g &Parser) constant_integer_sum(tokens []FastcExpressionToken, start int) ?(int, int) {
	mut value, mut position := g.constant_integer_term(tokens, start)?
	for position < tokens.len && tokens[position].tok in [.plus, .minus] {
		operator := tokens[position].tok
		right, next := g.constant_integer_term(tokens, position + 1)?
		value = fastc_constant_integer_binary(value, right, operator)?
		position = next
	}
	return value, position
}

// constant_integer_term folds `a * b / c % d` over integer literals, constants and
// parenthesized sums.
fn (g &Parser) constant_integer_term(tokens []FastcExpressionToken, start int) ?(int, int) {
	mut value, mut position := g.constant_integer_factor(tokens, start)?
	for position < tokens.len && tokens[position].tok in [.mul, .div, .mod] {
		operator := tokens[position].tok
		right, next := g.constant_integer_factor(tokens, position + 1)?
		value = fastc_constant_integer_binary(value, right, operator)?
		position = next
	}
	return value, position
}

fn (g &Parser) constant_integer_factor(tokens []FastcExpressionToken, start int) ?(int, int) {
	if start >= tokens.len {
		return none
	}
	item := tokens[start]
	if item.tok in [.plus, .minus] {
		value, next := g.constant_integer_factor(tokens, start + 1)?
		if item.tok == .minus {
			return fastc_constant_integer_binary(0, value, .minus)?, next
		}
		return value, next
	}
	if item.tok == .lpar {
		value, close := g.constant_integer_sum(tokens, start + 1)?
		if close >= tokens.len || tokens[close].tok != .rpar {
			return none
		}
		return value, close + 1
	}
	if item.tok == .number {
		value := strconv.parse_int(item.lit.replace('_', ''), 0, 64) or { return none }
		return int(value), start + 1
	}
	if item.tok != .name {
		return none
	}
	if start + 1 < tokens.len && tokens[start + 1].tok == .lpar && item.lit in ['u8', 'u16', 'u32',
		'u64', 'i8', 'i16', 'i32', 'i64', 'int', 'uint', 'usize', 'isize'] && item.lit !in g.locals {
		value, close := g.constant_integer_sum(tokens, start + 2)?
		if close >= tokens.len || tokens[close].tok != .rpar { return none }
		converted := match item.lit {
			'u8' { int(u8(value)) }
			'u16' { int(u16(value)) }
			'u32' { int(u32(value)) }
			'i8' { int(i8(value)) }
			'i16' { int(i16(value)) }
			'i32' { int(i32(value)) }
			'uint', 'usize' {
				if g.prefs.target.pointer_bits == 32 { return int(u32(value)), close + 1 }
				if g.prefs.target.pointer_bits != 64 { return none }
				if value < 0 { return none }
				value
			}
			'isize' {
				if g.prefs.target.pointer_bits == 32 { return int(i32(value)), close + 1 }
				if g.prefs.target.pointer_bits != 64 { return none }
				value
			}
			'u64' {
				if value < 0 { return none }
				value
			}
			else { value }
		}
		return converted, close + 1
	}
	mut module_name := g.module_name
	mut name := item.lit
	mut next := start + 1
	if next + 1 < tokens.len && tokens[next].tok == .dot && tokens[next + 1].tok == .name
		&& item.lit in g.imports {
		module_name = g.imports[item.lit]
		name = tokens[next + 1].lit
		next += 2
	}
	c_name := g.constants[fastc_constant_key(module_name, name)] or {
		fastc_c_constant_name(module_name, name)
	}
	value := g.fixed_array_length_value(c_name)?
	return value, next
}

fn fastc_constant_integer_binary(left int, right int, operator token.Token) ?int {
	maximum := max_int
	minimum := -maximum - 1
	match operator {
		.plus {
			if (right > 0 && left > maximum - right) || (right < 0 && left < minimum - right) {
				return none
			}
			return left + right
		}
		.minus {
			if (right > 0 && left < minimum + right) || (right < 0 && left > maximum + right) {
				return none
			}
			return left - right
		}
		.mul {
			if left == 0 || right == 0 { return 0 }
			if left > 0 {
				if (right > 0 && left > maximum / right) || (right < 0 && right < minimum / left) {
					return none
				}
			} else if (right > 0 && left < minimum / right) || (right < 0 && left < maximum / right) {
				return none
			}
			return left * right
		}
		.div, .mod {
			if right == 0 || (left == minimum && right == -1) { return none }
			return if operator == .div { left / right } else { left % right }
		}
		else { return none }
	}
}
