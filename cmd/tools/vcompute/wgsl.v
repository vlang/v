module main

import compute
import os
import strconv

// compile_wgsl validates `source_path` with naga and writes SPIR-V to
// `spirv_path`.
fn compile_wgsl(naga string, source_path string, spirv_path string) ! {
	result := os.exec([naga, source_path, spirv_path])
	if result.exit_code != 0 {
		return error('naga failed for ${source_path} (exit ${result.exit_code}): ' +
			tool_output(result.output))
	}
}

// wgsl_validator_version reports the naga version, or an empty string when the
// tool does not report one.
fn wgsl_validator_version(naga string) string {
	return tool_version(naga, ['--version']) or { '' }
}

// wgsl_reflection_source removes line and nested block comments without
// changing the source sent to the shader compiler.
fn wgsl_reflection_source(source string) !string {
	mut out := []u8{cap: source.len}
	mut depth := 0
	mut i := 0
	for i < source.len {
		if i + 1 < source.len {
			pair := source[i..i + 2]
			if depth == 0 && pair == '//' {
				for i < source.len && source[i] !in [`\r`, `\n`] {
					i++
				}
				continue
			}
			if pair == '/*' {
				out << ` `
				depth++
				i += 2
				continue
			}
			if depth > 0 && pair == '*/' {
				depth--
				i += 2
				continue
			}
		}
		if depth == 0 {
			out << source[i]
		}
		i++
	}
	if depth != 0 {
		return error('WGSL: unterminated block comment')
	}
	return out.bytestr().fields().join(' ').replace('@ ', '@').replace(' (', '(').replace(' <', '<')
}

// wgsl_literal accepts decimal integer literals, including explicit WGSL suffixes.
fn wgsl_literal(value string) ?int {
	mut text := value.trim_space()
	if text.ends_with('u') || text.ends_with('i') {
		text = text[..text.len - 1]
	}
	if text.len == 0 || !text.bytes().all(it.is_digit()) {
		return none
	}
	return int(strconv.parse_uint(text, 10, 31) or { return none })
}

// attribute_number reads the integer argument of `@name(...)` from a WGSL
// declaration.
fn attribute_number(declaration string, attribute string) ?int {
	start := declaration.index(attribute + '(') or { return none }
	rest := declaration[start + attribute.len + 1..]
	end := rest.index(')') or { return none }
	return wgsl_literal(rest[..end])
}

// wgsl_element_type reduces a WGSL resource type to its element type name.
fn wgsl_element_type(type_text string) string {
	text := type_text.trim_space()
	if text.starts_with('array<') && text.ends_with('>') {
		inner := text[6..text.len - 1]
		mut depth := 0
		mut parens := 0
		for i, ch in inner {
			// Parenthesized counts can use shift operators such as (1 << 2).
			if ch == `(` {
				parens++
			} else if ch == `)` {
				parens--
			} else if parens == 0 {
				if ch == `<` {
					depth++
				} else if ch == `>` {
					depth--
				} else if ch == `,` && depth == 0 {
					return inner[..i].trim_space()
				}
			}
		}
		return inner.trim_space()
	}
	return text
}

// parse_wgsl_bindings extracts the resource bindings of a WGSL module. WGSL
// declares bindings explicitly with @group and @binding, so the source is the
// authority for them.
fn parse_wgsl_bindings(source string) ![]compute.ResourceInfo {
	mut resources := []compute.ResourceInfo{}
	for segment in source.split(';') {
		declaration := segment.all_after_last('}')
		if !declaration.contains('@group') && !declaration.contains('@binding') {
			continue
		}
		group := attribute_number(declaration, '@group') or {
			return error('WGSL: expected a literal @group index')
		}
		binding := attribute_number(declaration, '@binding') or {
			return error('WGSL: expected a literal @binding index')
		}
		pos := declaration.index('var') or { return error('WGSL: missing binding variable') }
		mut variable := declaration[pos + 3..].trim_space()
		mut kind := ''
		mut access := 'read'
		if variable.starts_with('<') {
			close := variable.index('>') or { return error('WGSL: missing address space delimiter') }
			classes := variable[1..close].split(',').map(it.trim_space())
			kind = match classes[0] {
				'uniform' { 'uniformBuffer' }
				'storage' { 'storageBuffer' }
				else { return error('WGSL: unsupported binding address space') }
			}
			if classes.len > 1 {
				access = classes[1]
			}
			variable = variable[close + 1..]
		}
		colon := variable.index(':') or { return error('WGSL: missing resource type') }
		name := variable[..colon].trim_space()
		typ := variable[colon + 1..].trim_space()
		if name == '' || typ == '' {
			return error('WGSL: incomplete resource binding')
		}
		if kind == '' {
			kind = typ.all_before('<').trim_space()
			if kind.starts_with('texture_storage_') {
				access = typ.all_after_last(',').all_before('>').trim_space()
				if access !in ['read', 'write', 'read_write'] {
					return error('WGSL: unsupported storage texture access')
				}
			} else if !kind.starts_with('texture_') && kind !in ['sampler', 'sampler_comparison'] {
				return error('WGSL: unsupported resource type ${typ}')
			}
		}
		resources << compute.ResourceInfo{
			name:         name
			kind:         kind
			access:       access
			group_or_set: group
			binding:      binding
			element_type: wgsl_element_type(typ)
		}
	}
	return resources
}

// parse_wgsl_workgroup_size extracts the @workgroup_size of entry point
// `entry`, padded to three dimensions. It returns an empty list when the
// declaration has no workgroup size.
fn parse_wgsl_workgroup_size(source string, entry string) []u32 {
	entry_index := source.index('fn ${entry}(') or { return []u32{} }
	head := source[..entry_index].all_after_last('}').all_after_last(';')
	if !head.contains('@compute') {
		return []u32{}
	}
	start := head.last_index('@workgroup_size') or { return []u32{} }
	open := head[start..].index('(') or { return []u32{} }
	close := head[start + open..].index(')') or { return []u32{} }
	arguments_text := head[start + open + 1..start + open + close]
	mut dimensions := []u32{}
	for argument in arguments_text.split(',') {
		text := argument.trim_space()
		if text == '' {
			continue
		}
		size := wgsl_literal(text) or { return []u32{} }
		if size == 0 || dimensions.len == 3 {
			return []u32{}
		}
		dimensions << u32(size)
	}
	if dimensions.len == 0 {
		return []u32{}
	}
	for dimensions.len < 3 {
		dimensions << u32(1)
	}
	return dimensions[..3]
}
