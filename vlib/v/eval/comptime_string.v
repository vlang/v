module eval

import strings
import v.flat
import v.types as vtypes

const comptime_string_max_len = 16 * 1024 * 1024

enum ComptimeStringContext {
	plain
	array_element
	map_element
	struct_field
}

fn comptime_string_attribute(attrs []string, name string, value string) bool {
	for attr in attrs {
		if attr.all_before(':').trim_space() == name
			&& attr.all_after(':').trim_space().trim('\'"') == value {
			return true
		}
	}
	return false
}

fn comptime_string_append(mut out strings.Builder, piece string) ! {
	if piece.len > comptime_string_max_len - out.len {
		return error('vmeta: compile-time string exceeds the 16 MiB value limit')
	}
	out.write_string(piece)
}

fn comptime_string_wrap(prefix string, value string, suffix string) !string {
	mut out := strings.new_builder(64)
	comptime_string_append(mut out, prefix)!
	comptime_string_append(mut out, value)!
	comptime_string_append(mut out, suffix)!
	return out.str()
}

fn comptime_string_display_name(typ u32) string {
	query := flat.source_type_query(flat.source_type_syntax(typ).unqualified())
	if query.has(.anon_struct_prefix) { return 'struct ' }
	if query.has(.anon_union_prefix) { return 'union ' }
	name := flat.source_type_name(typ)
	return if name.starts_with('main.') { name['main.'.len..] } else { name }
}

fn (e &Eval) comptime_map_float_array(typ u32) bool {
	if typ in [flat.source_type_id('[]f32'), flat.source_type_id('[]f64')] { return true }
	return is_fixed_array_type_name(typ)
		&& e.comptime_unaliased_type(fixed_array_elem_type_name(typ)) in [
			flat.source_type_f32,
			flat.source_type_f64,
		]
}

fn (e &Eval) comptime_string_method(typ u32) ?FunctionDef {
	mut qualified := e.qualify_nested_type_name(e.current_module_name(), typ)
	mut seen := map[u32]bool{}
	for qualified != 0 && qualified !in seen {
		seen[qualified] = true
		syntax := flat.source_type_syntax(qualified)
		module_name := if flat.source_type_shape(qualified).has(.dotted) {
			flat.source_type_name(syntax.qualifier())
		} else {
			e.current_module_name()
		}
		for name in ['${flat.source_type_name(qualified)}.str',
			'${flat.source_type_name(syntax.unqualified())}.str'] {
			if target := e.functions[module_name][name] { return target }
		}
		if target := e.generic_method_target(qualified, 'str') { return target }
		if alias := e.type_alias_info_in_module(qualified, module_name) {
			qualified = e.qualify_declared_type_name(alias.module_name, alias.file_name, alias.target)
		} else {
			break
		}
	}
	return none
}

fn (mut e Eval) comptime_string(value Value, source_type u32, context ComptimeStringContext,
	parents []u32, depth int) !string {
	e.comptime_step()!
	if depth >= comptime_max_depth {
		return error('vmeta: compile-time string conversion depth exceeded ${comptime_max_depth}')
	}
	mut typ := e.comptime_bound_type(source_type)
	if typ == 0 { typ = e.runtime_type_id(value) }
	underlying := e.comptime_unaliased_type(typ)
	text := e.comptime_string_value(value, typ, context, parents, depth)!
	if text.len > comptime_string_max_len {
		return error('vmeta: compile-time string exceeds the 16 MiB value limit')
	}
	if context in [.array_element, .map_element] {
		if underlying == flat.source_type_string {
			return comptime_string_wrap("'", text, "'")
		}
		if underlying == flat.source_type_rune {
			return comptime_string_wrap('`', text, '`')
		}
	}
	if context == .struct_field && typ in [flat.source_type_string,
		flat.source_type_id('builtin.string')] {
		return comptime_string_wrap("'", text, "'")
	}
	return text
}

fn (mut e Eval) comptime_string_value(value Value, typ u32, context ComptimeStringContext,
	parents []u32, depth int) !string {
	underlying := e.comptime_unaliased_type(typ)
	shape := flat.source_type_shape(underlying)
	if shape.has(.pointer) || underlying in [flat.source_type_voidptr, flat.source_type_byteptr,
		flat.source_type_charptr] {
		return error('vmeta: pointer string conversion is not supported at compile time')
	}
	if underlying in [eval_type_ierror, flat.source_type_id('builtin.IError')] {
		if value is VoidValue { return 'nil' }
		actual := comptime_nominal_value_type(value)
		message := e.call_value_method(value, actual, 'msg', [])!
		if message.value !is string {
			return error('vmeta: an error msg method must return a string')
		}
		code := e.call_value_method(value, actual, 'code', [])!
		number := e.value_as_int(code.value)!
		text := message.value as string
		return if number > 0 {
			comptime_string_wrap('', text, '; code: ${number}')!
		} else {
			text
		}
	}
	if shape.has(.option_type) {
		if value is VoidValue || !e.value_is_truthy(value) { return 'Option(none)' }
		payload_type := flat.source_type_syntax(underlying).raw_base()
		payload := e.comptime_string(e.unwrap_option_like(value), payload_type, .struct_field,
			parents, depth + 1)!
		return comptime_string_wrap('Option(', payload, ')')
	}
	// The runtime map helper formats primitive storage and float arrays directly,
	// including aliases, and widens f32 values before converting them to strings.
	map_scalar := context == .map_element && (comptime_is_integer_type(underlying)
		|| underlying in [flat.source_type_string, flat.source_type_f32, flat.source_type_f64,
			flat.source_type_bool] || e.comptime_map_float_array(underlying))
	if !map_scalar && !is_builtin_str_receiver_type_name(typ) {
		if target := e.comptime_string_method(typ) {
			if target.module_name != 'builtin' {
				function := e.node(target.node)
				if function.children_count > 0 && e.child_node(function, 0).is_mut {
					return error('vmeta: implicit conversion with a mutable str receiver is not supported; call .str() explicitly')
				}
				result := e.call_method_target(value, target, [])!
				if result.value is string { return result.value as string }
				return error('vmeta: a str method must return a string')
			}
		}
	}
	if _ := e.type_alias_info_in_module(typ, e.current_module_name()) {
		if map_scalar {
			return e.comptime_string_value(value, underlying, context, parents, depth)
		}
		text := e.comptime_string(value, underlying, .plain, parents, depth + 1)!
		if !map_scalar && (context == .struct_field || value is ArrayValue || value is MapValue
			|| value is StructValue || value is SumValue || value is InterfaceValue) {
			return comptime_string_wrap('${comptime_string_display_name(typ)}(', text, ')')
		}
		return text
	}
	if !isnil(e.comptime_type_checker) && !is_builtin_str_receiver_type_name(typ) {
		mut checker := *e.comptime_type_checker
		checker.cur_module = e.current_module_name()
		checker.cur_file = e.current_file_name()
		if checker.parse_type(typ) is vtypes.Interface {
			inner := if value is InterfaceValue { *value.payload } else { value }
			if inner is VoidValue { return 'nil' }
			actual := comptime_nominal_value_type(inner)
			if actual == 0 {
				return error('vmeta: string conversion of a scalar interface value is not supported at compile time')
			}
			text := e.comptime_string(inner, actual, .array_element, parents, depth + 1)!
			if 'str' in checker.interface_abstract_method_names(typ) { return text }
			name := flat.source_type_name(flat.source_type_syntax(typ).unqualified())
			return comptime_string_wrap('${name}(', text, ')')
		}
	}
	match value {
		i64 {
			if underlying in e.enum_fields {
				return e.enum_value_string(EnumValue{ type_name: underlying, value: value })
			}
			numeric := e.comptime_numeric_type(typ)
			converted := if comptime_is_integer_type(numeric) {
				e.comptime_integer_cast(value, numeric)
			} else {
				value
			}
			if numeric == flat.source_type_char && converted > 127 {
				return error('vmeta: non-ASCII char string conversion depends on target C char signedness; use rune')
			}
			if numeric in [flat.source_type_u64, flat.source_type_uint] {
				return u64(converted).str()
			}
			if numeric == flat.source_type_rune { return rune(converted).str() }
			if numeric == flat.source_type_char && context != .map_element {
				return rune(converted).str()
			}
			return converted.str()
		}
		f64 {
			return if underlying == flat.source_type_f32 && context != .map_element {
				f32(value).str()
			} else {
				value.str()
			}
		}
		bool, string, EnumValue { return e.value_string(value) }
		ArrayValue {
			mut element_type := array_elem_type_name_from_type(underlying)
			if element_type == 0 { element_type = value.elem_type_name }
			mut out := strings.new_builder(64)
			comptime_string_append(mut out, '[')!
			for i, item in e.array_values(value)! {
				if i > 0 { comptime_string_append(mut out, ', ')! }
				mut text := ''
				if item is StructValue && parents.len > 0
					&& e.resolve_struct_type_name(item.type_name) == parents.last()
					&& !e.struct_info(item.type_name).autostr_recurse {
					e.comptime_step()!
					text = '<circular>'
				} else {
					item_context := if context == .map_element
						&& e.comptime_map_float_array(underlying) {
						ComptimeStringContext.map_element
					} else {
						ComptimeStringContext.array_element
					}
					text = e.comptime_string(item, element_type, item_context, parents, depth + 1)!
				}
				comptime_string_append(mut out, text)!
			}
			comptime_string_append(mut out, ']')!
			return out.str()
		}
		MapValue {
			mut key_type, mut value_type := split_map_type(underlying)
			if key_type == 0 { key_type = value.key_type_name }
			if value_type == 0 { value_type = value.value_type_name }
			mut out := strings.new_builder(64)
			comptime_string_append(mut out, '{')!
			for i, entry in value.map_entries() {
				if i > 0 { comptime_string_append(mut out, ', ')! }
				comptime_string_append(mut out, e.comptime_string(entry.key, key_type, .map_element,
					parents, depth + 1)!)!
				comptime_string_append(mut out, ': ')!
				comptime_string_append(mut out, e.comptime_string(entry.value, value_type,
					.map_element, parents, depth + 1)!)!
			}
			comptime_string_append(mut out, '}')!
			return out.str()
		}
		StructValue { return e.comptime_struct_string(value, parents, depth) }
		InterfaceValue {
			return e.comptime_string(*value.payload, value.concrete_type, context, parents, depth + 1)
		}
		SumValue {
			variants := e.sum_types.type_ids(value.type_name) or { []u32{} }
			mut selected := u32(0)
			for variant in variants {
				base := e.comptime_unaliased_type(variant)
				if !e.value_matches_type_name(*value.payload, base) { continue }
				if selected != 0 {
					return error('vmeta: sum variant identity is ambiguous during string conversion')
				}
				selected = variant
			}
			if selected == 0 {
				return error('vmeta: sum variant identity is unavailable during string conversion')
			}
			base := e.comptime_unaliased_type(selected)
			if flat.source_type_syntax(base).named_variant() {
				return error('vmeta: named sum variant string conversion is not supported at compile time')
			}
			mut text := e.comptime_string(*value.payload, base, .array_element, parents, depth + 1)!
			if base != selected && base !in [flat.source_type_string, flat.source_type_rune] {
				alias_name := flat.source_type_name(flat.source_type_syntax(selected).unqualified())
				text = comptime_string_wrap('${alias_name}(', text, ')')!
			}
			name := flat.source_type_name(flat.source_type_syntax(value.type_name).unqualified())
			return comptime_string_wrap('${name}(', text, ')')
		}
		else {
			return error('vmeta: implicit string conversion of `${e.runtime_type_name(value)}` is not supported; use a V str method')
		}
	}
}

fn (mut e Eval) comptime_struct_string(value StructValue, parents []u32, depth int) !string {
	info := e.struct_info(value.type_name)
	if info.name == 0 {
		return error('vmeta: unknown struct `${value.type_name_text()}` during string conversion')
	}
	if info.is_union {
		return error('vmeta: union string conversion is not supported at compile time')
	}
	typ := e.resolve_struct_type_name(value.type_name)
	mut repeats := 0
	for parent in parents { if parent == typ { repeats++ } }
	if repeats >= if info.autostr_recurse { 3 } else { 2 } { return '<circular>' }
	name := comptime_string_display_name(value.type_name)
	if info.fields.len == 0 { return '${name}{}' }
	mut ancestors := parents.clone()
	ancestors << typ
	mut out := strings.new_builder(64)
	comptime_string_append(mut out, '${name}{\n')!
	for field in info.fields {
		if field.str_skip { continue }
		field_value := value.fields[field.name] or {
			return error('vmeta: missing struct field `${field.name}` during string conversion')
		}
		field_type := e.qualify_declared_type_name(field.module_name, field.file_name, field.typ)
		mut text := e.comptime_string(field_value, field_type, .struct_field, ancestors, depth + 1)!
		if e.comptime_string_field_needs_indent(field_type) {
			if text.count('\n') > (comptime_string_max_len - text.len) / 4 {
				return error('vmeta: compile-time string exceeds the 16 MiB value limit')
			}
			text = text.replace('\n', '\n    ')
		}
		comptime_string_append(mut out, '    ${field.name}: ')!
		comptime_string_append(mut out, text)!
		comptime_string_append(mut out, '\n')!
	}
	comptime_string_append(mut out, '}')!
	return out.str()
}

fn (e &Eval) comptime_string_field_needs_indent(source_type u32) bool {
	mut typ := e.comptime_bound_type(source_type)
	for flat.source_type_shape(typ).has(.optional) {
		typ = flat.source_type_syntax(typ).raw_base()
	}
	if flat.source_type_syntax(typ).fixed_array_type() { return false }
	if _ := e.type_alias_info_in_module(typ, e.current_module_name()) { return false }
	if typ in e.enum_types || is_builtin_str_receiver_type_name(typ) { return false }
	if target := e.comptime_string_method(typ) {
		if target.module_name != 'builtin' { return false }
	}
	return true
}
