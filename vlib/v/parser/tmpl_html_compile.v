module parser

import os
import strings
import v.flat

// report_typed_html_text_diagnostics checks one non-raw template text slice using the
// same diagnostics as the legacy line scanner, with offsets shifted back to the line.
fn (mut p Parser) report_typed_html_text_diagnostics(path string, line int, text string, offset int, simple_text bool) {
	if text.len == 0 {
		return
	}
	if !simple_text && text.contains('@') {
		mut issues := []HtmlInterpolationIssue{}
		html_interpolation_issues_in(text, offset, mut issues)
		for issue in issues {
			p.pending_template_diagnostics << TemplateDiagnostic{
				path:    path
				line:    line
				start:   issue.start
				end:     issue.end
				message: issue.message
			}
		}
	}
	for issue in nested_template_call_issues(text) {
		p.pending_template_diagnostics << TemplateDiagnostic{
			path:    path
			line:    line
			start:   offset + issue.start
			end:     offset + issue.end
			message: issue.message
		}
	}
}

// render_html_text renders one `$html` text slice, expanding `@include(...)` calls.
fn (mut p Parser) render_html_text(text string, source_file string, line_no int, helper string, simple_text bool, report bool, base_offset int) string {
	mut spans := []TemplateInterpolationSpan{}
	return p.render_html_text_impl(text, source_file, line_no, helper, simple_text, report,
		base_offset, false, mut spans)
}

// render_html_text_with_spans renders one `$html` text slice, expanding `@include(...)`
// calls and recording each generated interpolation span in `spans`.
fn (mut p Parser) render_html_text_with_spans(text string, source_file string, line_no int, helper string, simple_text bool, report bool, base_offset int, mut spans []TemplateInterpolationSpan) string {
	return p.render_html_text_impl(text, source_file, line_no, helper, simple_text, report,
		base_offset, true, mut spans)
}

fn (mut p Parser) render_html_text_impl(text string, source_file string, line_no int, helper string, simple_text bool, report bool, base_offset int, collect_spans bool, mut spans []TemplateInterpolationSpan) string {
	if report {
		p.report_typed_html_text_diagnostics(source_file, line_no, text, base_offset, simple_text)
	}
	expanded := p.expand_html_template_calls_mapped(text, source_file, line_no, report, base_offset)
	if !collect_spans {
		return tmpl_line_content(expanded.text, .html, helper)
	}
	mut expanded_spans := []TemplateInterpolationSpan{}
	rendered := tmpl_html_line_content_with_spans(expanded.text, helper, 0, mut expanded_spans)
	for span in expanded_spans {
		original_start, original_end := map_html_expansion_span(expanded.spans, span.template_start,
			span.template_end)
		spans << TemplateInterpolationSpan{
			generated_start: span.generated_start
			generated_end:   span.generated_end
			template_start:  base_offset + original_start
			template_end:    base_offset + original_end
		}
	}
	return rendered
}

// render_typed_html_segments_with_spans renders one `$html` line plan and records the
// generated interpolation spans relative to the returned string.
fn (mut p Parser) render_typed_html_segments_with_spans(plan TypedHtmlLinePlan, helper string, simple_text bool, report bool, mut spans []TemplateInterpolationSpan) string {
	return p.render_typed_html_segments_impl(plan, helper, simple_text, report, true, 0, mut spans)
}

fn (mut p Parser) render_typed_html_segments_impl(plan TypedHtmlLinePlan, helper string, simple_text bool, report bool, collect_spans bool, base_offset int, mut spans []TemplateInterpolationSpan) string {
	mut out := strings.new_builder(plan.text.len + 16)
	for seg in plan.segments {
		text := plan.text[seg.start..seg.end]
		match seg.kind {
			.comment {
				out.write_string(escape_tmpl_comment_line(text, .html))
			}
			.raw {
				if !collect_spans {
					out.write_string(tmpl_line_content(text, .html, helper))
					continue
				}
				base := out.len
				mut seg_spans := []TemplateInterpolationSpan{}
				rendered := tmpl_html_line_content_with_spans(text, helper, base_offset + seg.start,
					mut seg_spans)
				for span in seg_spans {
					spans << TemplateInterpolationSpan{
						generated_start: base + span.generated_start
						generated_end:   base + span.generated_end
						template_start:  span.template_start
						template_end:    span.template_end
					}
				}
				out.write_string(rendered)
			}
			.text {
				base := out.len
				mut seg_spans := []TemplateInterpolationSpan{}
				rendered := p.render_html_text_impl(text, plan.path, plan.line, helper,
					simple_text, report, base_offset + seg.start, collect_spans, mut seg_spans)
				for span in seg_spans {
					spans << TemplateInterpolationSpan{
						generated_start: base + span.generated_start
						generated_end:   base + span.generated_end
						template_start:  span.template_start
						template_end:    span.template_end
					}
				}
				out.write_string(rendered)
			}
		}
	}
	return out.str()
}

// render_typed_html_segments renders the segments of one line plan, concatenating them
// into one V string chunk. Text segments expand `@include(...)`; raw segments keep it
// literal; comment segments are escaped without interpolation.
fn (mut p Parser) render_typed_html_segments(plan TypedHtmlLinePlan, mode TmplMode, helper string, simple_text bool, report bool) string {
	if mode == .html {
		mut spans := []TemplateInterpolationSpan{}
		return p.render_typed_html_segments_impl(plan, helper, simple_text, report, false, 0,
			mut spans)
	}
	mut out := strings.new_builder(plan.text.len + 16)
	for seg in plan.segments {
		text := plan.text[seg.start..seg.end]
		match seg.kind {
			.comment {
				out.write_string(escape_tmpl_comment_line(text, mode))
			}
			.raw {
				out.write_string(tmpl_line_content(text, mode, helper))
			}
			.text {
				if report {
					p.report_typed_html_text_diagnostics(plan.path, plan.line, text, seg.start,
						simple_text)
				}
				expanded := p.expand_html_template_calls_offset(text, plan.path, plan.line,
					report, seg.start)
				out.write_string(tmpl_line_content(expanded, mode, helper))
			}
		}
	}
	return out.str()
}

fn (mut p Parser) render_html_inline_body(body string, source_file string, line_no int, helper string, simple_text bool, report bool, base_offset int, collect_spans bool, mut spans []TemplateInterpolationSpan) string {
	plan := TypedHtmlLinePlan{
		path:     source_file
		line:     line_no
		text:     body
		segments: typed_html_inline_body_segments(body, simple_text)
	}
	return p.render_typed_html_segments_impl(plan, helper, simple_text, report, collect_spans,
		base_offset, mut spans)
}

fn (mut p Parser) render_typed_html_inline_body(plan TypedHtmlLinePlan, body string, mode TmplMode, helper string, simple_text bool) string {
	if body.len == 0 {
		return ''
	}
	mut offset := plan.directive.inline_body_pos
	if offset < 0 {
		offset = 0
	}
	if mode == .html {
		mut spans := []TemplateInterpolationSpan{}
		return p.render_html_inline_body(body, plan.path, plan.line, helper, simple_text, true,
			offset, false, mut spans)
	}
	p.report_typed_html_text_diagnostics(plan.path, plan.line, body, offset, simple_text)
	expanded := p.expand_html_template_calls_offset(body, plan.path, plan.line, true, offset)
	return tmpl_line_content(expanded, mode, helper)
}

// typed_html_plans_for_remap returns one plan per source line for source mapping.
// The normal path reads the plans cached by compile_html_template_file. A cache miss
// re-reads the real template so header lines keep their original line numbers and a
// `<script>` inside a header comment cannot switch the body into raw-text mode.
fn (mut p Parser) typed_html_plans_for_remap(root_path string, source_lines []TemplateSourceLine, simple_text bool) []TypedHtmlLinePlan {
	mut html_plans := []TypedHtmlLinePlan{cap: source_lines.len}
	mut plans_from_cache := true
	for source_line in source_lines {
		cached := p.typed_html_plans[source_line.path] or {
			plans_from_cache = false
			break
		}
		if source_line.line <= 0 || source_line.line > cached.len {
			plans_from_cache = false
			break
		}
		html_plans << cached[source_line.line - 1]
	}
	if plans_from_cache {
		return html_plans
	}
	root_lines := os.read_lines(root_path) or { []string{} }
	if root_lines.len > 0 {
		// `source_lines` omits header import lines, so those are the only file lines
		// that must be skipped while re-parsing. Align the result by original line
		// number, exactly like the cache branch above.
		mut represented := map[int]bool{}
		for source_line in source_lines {
			if source_line.line > 0 {
				represented[source_line.line] = true
			}
		}
		mut skip_lines := map[int]bool{}
		for line_index in 0 .. root_lines.len {
			if (line_index + 1) !in represented {
				skip_lines[line_index + 1] = true
			}
		}
		all_plans := parse_typed_html_lines(root_path, root_lines, skip_lines, simple_text).lines
		mut aligned := []TypedHtmlLinePlan{cap: source_lines.len}
		for source_line in source_lines {
			if source_line.line > 0 && source_line.line <= all_plans.len {
				aligned << all_plans[source_line.line - 1]
			} else {
				aligned << TypedHtmlLinePlan{
					path: source_line.path
					line: source_line.line
					text: source_line.text
				}
			}
		}
		return aligned
	}
	mut raw_texts := []string{cap: source_lines.len}
	for source_line in source_lines {
		raw_texts << source_line.text
	}
	return parse_typed_html_lines(root_path, raw_texts, map[int]bool{}, simple_text).lines
}

// compile_html_template_file is the cursor/plan based compiler for typed `$html`
// templates. Legacy `$tmpl`/`$veb.html` compilation stays on the original line parser.
fn (mut p Parser) compile_html_template_file(template_file string, bname string, mode TmplMode, helper string, header TemplateHeader, preloaded_lines []string) (string, []TemplateSourceLine) {
	raw_lines := if preloaded_lines.len > 0 {
		preloaded_lines
	} else {
		os.read_lines(template_file) or {
			p.record_diagnostic('reading from template ${template_file} failed', p.tok_pos)
			return "mut ${bname} := ''\n", []TemplateSourceLine{}
		}
	}
	root_path := os.real_path(template_file)
	p.add_node(flat.typed_template_input_node(root_path))
	simple_text := !is_html_template_path(template_file)
	mut skip_lines := map[int]bool{}
	for line in header.import_lines {
		skip_lines[line] = true
	}
	parsed := parse_typed_html_lines(root_path, raw_lines, skip_lines, simple_text)
	p.typed_html_plans[root_path] = parsed.lines
	for diagnostic in parsed.diagnostics {
		p.pending_template_diagnostics << diagnostic
	}
	mut source_lines := []TemplateSourceLine{cap: raw_lines.len}
	for plan in parsed.lines {
		if plan.line in header.import_lines || plan.kind == .skip {
			continue
		}
		source_lines << TemplateSourceLine{
			text:  plan.text
			path:  plan.path
			line:  plan.line
			state: if simple_text { .simple } else { .html }
		}
	}
	output := parts_template_output(bname)
	tmpl_str_start := output.str_start
	tmpl_str_end := output.str_end
	mut source := strings.new_builder(1024)
	source.writeln(output.init)
	source.write_string(tmpl_str_start)
	for plan in parsed.lines {
		if plan.line in header.import_lines || plan.kind == .skip {
			continue
		}
		if plan.kind == .content {
			content := p.render_typed_html_segments(plan, mode, helper, simple_text, true)
			source.writeln(content)
			continue
		}
		d := plan.directive
		prefix := p.render_typed_html_segments(plan, mode, helper, simple_text, true)
		if prefix.trim_space().len > 0 {
			source.writeln(prefix)
		}
		match d.kind {
			.if_, .for_ {
				keyword := if d.kind == .if_ { 'if' } else { 'for' }
				source.writeln(tmpl_str_end)
				source.writeln('${keyword} ${d.header} {')
				source.write_string(tmpl_str_start)
				if d.has_inline_body {
					source.writeln(p.render_typed_html_inline_body(plan, d.inline_body, mode,
						helper, simple_text))
				}
				if d.closes_inline_block {
					source.writeln(tmpl_str_end)
					source.writeln('}')
					source.write_string(tmpl_str_start)
				}
			}
			.else_ {
				source.writeln(tmpl_str_end)
				source.writeln('} ${d.header} {')
				source.write_string(tmpl_str_start)
				if d.has_inline_body {
					source.writeln(p.render_typed_html_inline_body(plan, d.inline_body, mode,
						helper, simple_text))
				}
				if d.closes_inline_block {
					source.writeln(tmpl_str_end)
					source.writeln('}')
					source.write_string(tmpl_str_start)
				}
			}
			.end_, .brace_close {
				source.writeln(tmpl_str_end)
				source.writeln('}')
				source.write_string(tmpl_str_start)
			}
		}
	}
	source.writeln(tmpl_str_end)
	source.writeln(output.finish)
	if 'gcboehm' !in p.prefs.user_defines && 'vgc' !in p.prefs.user_defines
		&& 'autofree' !in p.prefs.user_defines {
		// join copies the bytes. Free only the array storage since chunks can be borrowed.
		source.writeln('unsafe { (&array(&${bname}_parts)).free() }')
	}
	return source.str(), source_lines
}
