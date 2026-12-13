module parser

import v.pref

fn test_cached_header_preserves_export_metadata_and_attributes() {
	mut p := Parser.new(pref.new_preferences())
	mut expected_exports := map[string]string{}
	for module_name in ['exportprobe', 'builtin', 'main'] {
		name := 'callback_${module_name}'
		symbol := 'native_callback_${module_name}'
		first_node := p.a.nodes.len
		first_export := p.export_records.len
		a := p.parse_text('${module_name}.vh', "module ${module_name}
@[export: '${symbol}'; weak]
pub fn ${name}() int
fn ordinary_${module_name}() int
")
		assert p.diagnostics.len == 0, p.diagnostics.str()
		qualified_name := if module_name == 'exportprobe' {
			'${module_name}.${name}'
		} else {
			name
		}
		expected_exports[qualified_name] = symbol
		assert a.export_fn_names == expected_exports
		assert p.export_records.len == first_export + 1
		assert p.export_records[first_export] == ExportRecord{
			name:  name
			qname: qualified_name
			value: symbol
		}
		functions := a.nodes[first_node..].filter(it.kind == .fn_decl)
		assert functions.len == 2
		assert functions.all(it.is_mut)
		attributes := a.nodes[first_node..].filter(it.kind == .directive
			&& it.value.starts_with('@attributes:'))
		assert attributes.len == 1
		assert attributes[0].generic_params() == ["export: '${symbol}'", 'weak']
	}

	export_count := p.export_records.len
	a := p.parse_text('disabled_export.vh', "module exportprobe
@[if false; export: 'disabled_callback']
pub fn disabled() int
fn ordinary_disabled() int
")
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert 'exportprobe.disabled' in a.disabled_fns
	assert a.export_fn_names == expected_exports
	assert p.export_records.len == export_count
}
