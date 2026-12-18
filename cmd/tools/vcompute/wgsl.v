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

// attribute_number reads the integer argument of `@name(...)` from a WGSL
// declaration.
fn attribute_number(declaration string, attribute string) ?int {
	start := declaration.index(attribute + '(') or { return none }
	rest := declaration[start + attribute.len + 1..]
	end := rest.index(')') or { return none }
	value := strconv.atoi(rest[..end].trim_space()) or { return none }
	return value
}

// wgsl_element_type reduces a WGSL resource type to its element type name.
fn wgsl_element_type(type_text string) string {
	text := type_text.trim_space()
	if text.starts_with('array<') && text.ends_with('>') {
		inner := text[6..text.len - 1]
		if comma := inner.index(',') {
			return inner[..comma].trim_space()
		}
		return inner.trim_space()
	}
	return text
}

// parse_wgsl_bindings extracts the resource bindings of a WGSL module. WGSL
// declares bindings explicitly with @group and @binding, so the source is the
// authority for them.
fn parse_wgsl_bindings(source string) []compute.ResourceInfo {
	mut resources := []compute.ResourceInfo{}
	for declaration in source.split(';') {
		if !declaration.contains('@group') || !declaration.contains('@binding')
			|| !declaration.contains('var<') {
			continue
		}
		group := attribute_number(declaration, '@group') or { continue }
		binding := attribute_number(declaration, '@binding') or { continue }
		open := declaration.index('var<') or { continue }
		rest := declaration[open + 4..]
		close := rest.index('>') or { continue }
		classes := rest[..close].split(',').map(it.trim_space())
		after := rest[close + 1..]
		colon := after.index(':') or { continue }
		name := after[..colon].trim_space()
		if name == '' {
			continue
		}
		resource_kind := if classes[0] == 'uniform' { 'uniformBuffer' } else { 'storageBuffer' }
		access := if classes.len > 1 { classes[1] } else { 'read' }
		resources << compute.ResourceInfo{
			name:         name
			kind:         resource_kind
			access:       access
			group_or_set: group
			binding:      binding
			element_type: wgsl_element_type(after[colon + 1..])
		}
	}
	return resources
}

// parse_wgsl_workgroup_size extracts the @workgroup_size of entry point
// `entry`, padded to three dimensions. It returns an empty list when the
// declaration has no workgroup size.
fn parse_wgsl_workgroup_size(source string, entry string) []u32 {
	entry_index := source.index('fn ${entry}(') or { return []u32{} }
	head := source[..entry_index]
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
		dimensions << u32(strconv.atoi(text) or { 1 })
	}
	if dimensions.len == 0 {
		return []u32{}
	}
	for dimensions.len < 3 {
		dimensions << u32(1)
	}
	return dimensions[..3]
}
