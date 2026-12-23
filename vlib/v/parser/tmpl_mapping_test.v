module parser

import v.token

fn tmpl_mapping_test_file(raw_line string) (&token.File, []string) {
	mut file_set := token.FileSet.new()
	mut file := file_set.add_file('t.html', raw_line.len)
	file.index_lines(raw_line)
	return file, [raw_line]
}

fn test_html_explicit_span_maps_to_template_expression() {
	raw_line := r'<p>${lit} @{missing}</p>'
	file, lines := tmpl_mapping_test_file(raw_line)
	mapping := TemplateLineMapping{
		spans:              [TemplateInterpolationSpan{
			generated_start: 2
			generated_end:   20
			template_start:  12
			template_end:    19
		}]
		use_explicit_spans: true
	}
	pos := template_mapped_pos(file, lines, 1, r'xx${helper(missing)}', 12, 7, 1, true, mapping)
	assert pos.reported_column() == 14
	assert pos.offset == 12
	assert pos.end == 19
}

fn test_html_explicit_span_fallback_does_not_use_heuristic() {
	raw_line := r'<p>${lit} @{missing}</p>'
	file, lines := tmpl_mapping_test_file(raw_line)
	mapping := TemplateLineMapping{
		spans:              [TemplateInterpolationSpan{
			generated_start: 2
			generated_end:   20
			template_start:  12
			template_end:    19
		}]
		use_explicit_spans: true
	}
	pos := template_mapped_pos(file, lines, 1, r'xx${helper(missing)}', 2, 1, 1, true, mapping)
	assert pos.reported_column() == 2
	assert pos.offset == 1
	assert pos.end == 2
}

fn test_html_explicit_span_inline_body_fallback_uses_template_offset() {
	raw_line := '@if ok { <p>abc</p> }'
	file, lines := tmpl_mapping_test_file(raw_line)
	mapping := TemplateLineMapping{
		span_generated_offset: 2
		template_offset:       9
		use_explicit_spans:    true
	}
	pos := template_mapped_pos(file, lines, 1, 'xxabc', 4, 1, 1, true, mapping)
	assert pos.reported_column() == 11
	assert pos.offset == 10
	assert pos.end == 11
}
