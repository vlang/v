// This file holds the `$html`-specific parts of the template compiler: the directives
// `$html` accepts, the diagnostics it reports for veb spellings, typed `@params`/`@include`
// templates, and the path resolver shared by `$html` and `@include`. `$tmpl`/`$veb.html` keep
// their own behavior in tmpl.v.
module parser

import os
import strings
import v.flat
import v.pref
import v.token
import v.util
import hash

// Internal synthetic module that owns typed `$html` template functions. One module
// keeps the namespace small; each template is a separate synthetic file inside it.
pub const internal_template_module_name = flat.hidden_template_module_name
const internal_template_module_alias = '__v_html_templates'
const internal_html_alias = '__v_html'

// is_internal_template_file reports whether `path` is the synthetic file marker
// of a compiler-generated template function, not a real source file.
pub fn is_internal_template_file(path string) bool {
	return flat.is_internal_template_file(path)
}

// internal_template_source_path returns the real template path encoded in a synthetic
// internal template file name, or '' when `path` is not such a file.
pub fn internal_template_source_path(path string) string {
	return flat.internal_template_source_path(path)
}

// resolve_html_template_path_in resolves the path written in a `$html('...')` call or an
// `@include(...)` call to an existing template file. The path names the file exactly:
// nothing is appended, so the extension is required. `base_dir` is the calling source
// file's directory for `$html` and the including template's directory for `@include`.
// Returns none when no candidate exists.
fn resolve_html_template_path_in(base_dir string, path string) ?string {
	for candidate in html_template_path_candidates(base_dir, path) {
		if os.is_file(candidate) {
			return candidate
		}
	}
	return none
}

// is_html_template_path reports whether path uses the HTML template mode. `.html` and
// `.htm` templates parse tags, comments and raw-text elements; every other extension uses
// simple text mode.
fn is_html_template_path(path string) bool {
	ex := os.file_ext(path).to_lower_ascii()
	return ex == '.html' || ex == '.htm'
}

// html_template_path_candidates lists, in order, the places a `$html`/`@include` path may
// point to: the path as written when absolute, then relative to `base_dir`, to its
// `templates/` subdirectory, to the nearest `templates/` root (veb keeps shared partials
// there), and to the nearest `v.mod` root, both directly and under `templates/`.
fn html_template_path_candidates(base_dir string, path string) []string {
	if os.is_abs_path(path) {
		return [path]
	}
	mut candidates := []string{cap: 6}
	if base_dir.len > 0 {
		candidates << os.join_path_single(base_dir, path)
		candidates << os.join_path_single(os.join_path_single(base_dir, 'templates'), path)
	}
	if root := nearest_templates_root(base_dir) {
		candidates << os.join_path_single(root, path)
	}
	if root := util.nearest_vmod_root(base_dir) {
		candidates << os.join_path_single(root, path)
		candidates << os.join_path_single(os.join_path_single(root, 'templates'), path)
	}
	return candidates
}

// html_template_missing_extension returns the extension (`.html` or `.htm`) that makes
// `path` resolve when it omits one. Used to turn a plain "not found" into an actionable
// hint.
fn html_template_missing_extension(base_dir string, path string) string {
	if os.file_ext(path).len > 0 {
		return ''
	}
	for ext in ['.html', '.htm'] {
		if resolve_html_template_path_in(base_dir, path + ext) != none {
			return ext
		}
	}
	return ''
}

// next_html_template_call skips escaped sigils and `@{...}` expressions in template text.
fn next_html_template_call(line string, start int) ?int {
	mut i := start
	for i + 1 < line.len {
		if line[i] == `@` && line[i + 1] == `@` {
			i += 2
			continue
		}
		if line[i] == `@` && line[i + 1] == `{` {
			end := find_tmpl_balanced_end(line, i + 1, `{`, `}`)
			if end > i {
				i = end
				continue
			}
		}
		if line[i..].starts_with('@include(') {
			return i
		}
		i++
	}
	return none
}

// expand_html_template_calls replaces `@include('path', args)` with an interpolation of the
// generated typed-template function. A partial without `@params` is a zero-argument
// function; passing arguments to it is rejected.
// `report` selects the two consumers: compiling a template reports each rejected call and
// emits the partial's function, while remapping a generated line only needs the same text
// and must stay silent (a second report would duplicate every diagnostic, and a second
// emission would duplicate the function).
struct HtmlTemplateExpansionSpan {
	expanded_start int
	expanded_end   int
	original_start int
	original_end   int
	is_replacement bool
}

struct HtmlTemplateExpansion {
	text  string
	spans []HtmlTemplateExpansionSpan
}

// map_html_expansion_span translates a span in the expanded template text back to the
// original template text. Unchanged chunks map byte-for-byte; an `@include` replacement
// maps to the original call range.
fn map_html_expansion_span(spans []HtmlTemplateExpansionSpan, start int, end int) (int, int) {
	for span in spans {
		if start >= span.expanded_start && start < span.expanded_end {
			if !span.is_replacement {
				delta := start - span.expanded_start
				mut mapped_end := end - span.expanded_start
				if mapped_end < 0 {
					mapped_end = 0
				}
				max_end := span.original_end - span.original_start
				if mapped_end > max_end {
					mapped_end = max_end
				}
				return span.original_start + delta, span.original_start + mapped_end
			}
			return span.original_start, span.original_end
		}
	}
	return start, end
}

fn (mut p Parser) expand_html_template_calls_offset(line string, source_file string, line_no int, report bool, base_offset int) string {
	return p.expand_html_template_calls_mapped(line, source_file, line_no, report, base_offset).text
}

fn (mut p Parser) expand_html_template_calls_mapped(line string, source_file string, line_no int, report bool, base_offset int) HtmlTemplateExpansion {
	if !line.contains('@include(') {
		return HtmlTemplateExpansion{
			text:  line
			spans: [HtmlTemplateExpansionSpan{
				expanded_start: 0
				expanded_end:   line.len
				original_start: 0
				original_end:   line.len
			}]
		}
	}
	root := os.real_path(source_file)
	base_dir := os.dir(root)
	mut out := strings.new_builder(line.len + 32)
	mut spans := []HtmlTemplateExpansionSpan{}
	mut i := 0
	for {
		pos := next_html_template_call(line, i) or {
			if i < line.len {
				start := out.len
				out.write_string(line[i..])
				spans << HtmlTemplateExpansionSpan{
					expanded_start: start
					expanded_end:   out.len
					original_start: i
					original_end:   line.len
				}
			}
			break
		}
		if pos > i {
			start := out.len
			out.write_string(line[i..pos])
			spans << HtmlTemplateExpansionSpan{
				expanded_start: start
				expanded_end:   out.len
				original_start: i
				original_end:   pos
			}
		}
		open := pos + '@include'.len
		close := find_tmpl_balanced_end(line, open, `(`, `)`)
		if close < 0 {
			if report {
				p.pending_template_diagnostics << TemplateDiagnostic{
					path:    source_file
					line:    line_no
					start:   pos + base_offset
					end:     line.len + base_offset
					message: "`@include` requires a call, e.g. `@include('path', args)`"
				}
			}
			start := out.len
			out.write_string(line[pos..])
			spans << HtmlTemplateExpansionSpan{
				expanded_start: start
				expanded_end:   out.len
				original_start: pos
				original_end:   line.len
			}
			break
		}
		call_args := line[open + 1..close - 1]
		parts := split_template_params(call_args)
		if parts.len == 0 {
			if report {
				p.pending_template_diagnostics << TemplateDiagnostic{
					path:    source_file
					line:    line_no
					start:   pos + base_offset
					end:     close + base_offset
					message: "`@include` requires a template path, e.g. `@include('path', args)`"
				}
			}
			start := out.len
			out.write_string(line[pos..close])
			spans << HtmlTemplateExpansionSpan{
				expanded_start: start
				expanded_end:   out.len
				original_start: pos
				original_end:   close
			}
			i = close
			continue
		}
		path_part := parts[0].trim_space()
		if path_part.len < 2 || path_part[0] !in [`'`, `"`]
			|| path_part[path_part.len - 1] != path_part[0] {
			if report {
				p.pending_template_diagnostics << TemplateDiagnostic{
					path:    source_file
					line:    line_no
					start:   pos + base_offset
					end:     close + base_offset
					message: "`@include` template path must be a string literal, e.g. `@include('path', args)`"
				}
			}
			start := out.len
			out.write_string(line[pos..close])
			spans << HtmlTemplateExpansionSpan{
				expanded_start: start
				expanded_end:   out.len
				original_start: pos
				original_end:   close
			}
			i = close
			continue
		}
		path := unescape_string(path_part[1..path_part.len - 1])
		args := if parts.len > 1 { parts[1..].join(', ') } else { '' }
		resolved := resolve_html_template_path_in(base_dir, path) or { '' }
		if resolved.len == 0 {
			if report {
				mut message := '`@include` template "${path}" not found'
				ext := html_template_missing_extension(base_dir, path)
				if ext.len > 0 {
					message += '; the path must include the file extension, did you mean "${path}${ext}"?'
				}
				p.pending_template_diagnostics << TemplateDiagnostic{
					path:    source_file
					line:    line_no
					start:   pos + base_offset
					end:     close + base_offset
					message: message
				}
			}
			i = close
			continue
		}
		params := p.template_params_cached(resolved)
		if params.text.len == 0 && args.trim_space().len > 0 {
			if report {
				p.pending_template_diagnostics << TemplateDiagnostic{
					path:    source_file
					line:    line_no
					start:   pos + base_offset
					end:     close + base_offset
					message: '`@include` template "${path}" has no `@params`; extra arguments are not supported'
				}
			}
			i = close
			continue
		}
		identity := p.template_identity_key(resolved, .html)
		if identity in p.html_template_stack {
			if report {
				p.pending_template_diagnostics << TemplateDiagnostic{
					path:    source_file
					line:    line_no
					start:   pos + base_offset
					end:     close + base_offset
					message: 'A recursive @include call is being made on template "${path}"'
				}
			}
			i = close
			continue
		}
		fn_name := if report {
			p.ensure_typed_template(resolved)
		} else {
			// Compiling the template already recorded the function; look the name up so a
			// remap reproduces the same text without emitting it again.
			if req := p.template_requests[identity] {
				req.fn_name
			} else {
				''
			}
		}
		if fn_name.len == 0 {
			start := out.len
			out.write_string(line[pos..close])
			spans << HtmlTemplateExpansionSpan{
				expanded_start: start
				expanded_end:   out.len
				original_start: pos
				original_end:   close
			}
			i = close
			continue
		}
		start := out.len
		out.write_string('@{${fn_name}(${args})}')
		spans << HtmlTemplateExpansionSpan{
			expanded_start: start
			expanded_end:   out.len
			original_start: pos + 1
			original_end:   close
			is_replacement: true
		}
		i = close
	}
	return HtmlTemplateExpansion{
		text:  out.str()
		spans: spans
	}
}

// html_template_directives are the `@name` spellings that are directives in `$html`.
// Any other bare `@name` is veb interpolation shorthand, which `$html` rejects.
const html_template_directives = ['if', 'else', 'for', 'end', 'endif', 'endfor', 'include', 'import',
	'params']

// HtmlTextSegment is a slice of a template line that is rendered as text, not V code.
struct HtmlTextSegment {
	text   string
	offset int
}

// HtmlInterpolationIssue is one unsupported interpolation spelling (`@(...)`, bare `@name`,
// or a malformed `@include`) found in `$html` template text, with the span to report.
struct HtmlInterpolationIssue {
	start   int
	end     int
	message string
}

// html_template_text_segments splits a line into the parts that are template text.
// Control directives (`@if`, `@for`, `@else`) contribute only their prefix and inline
// body; the header is V code, so a `@` inside a condition string is not template syntax.
fn html_template_text_segments(line string) []HtmlTextSegment {
	if has_tmpl_directive(line, '@if', []) {
		return control_template_segments(parse_tmpl_control_line(line, '@if'))
	}
	if has_tmpl_directive(line, '@for', []) {
		return control_template_segments(parse_tmpl_control_line(line, '@for'))
	}
	if has_tmpl_directive(line, '@else', []) {
		return control_template_segments(parse_tmpl_else_line(line))
	}
	if has_tmpl_directive(line, '@end', ['if', 'for']) {
		return []
	}
	return [HtmlTextSegment{ text: line, offset: 0 }]
}

fn control_template_segments(control TmplControlLine) []HtmlTextSegment {
	mut segments := []HtmlTextSegment{}
	if control.prefix.len > 0 {
		segments << HtmlTextSegment{ text: control.prefix, offset: 0 }
	}
	if control.has_inline_body && control.inline_body.len > 0 && control.inline_body_pos >= 0 {
		segments << HtmlTextSegment{ text: control.inline_body, offset: control.inline_body_pos }
	}
	return segments
}

// html_interpolation_issues finds unsupported interpolation spellings in the template
// text of a line. `$html` uses `@{...}` for values; `@(...)` and bare `@name` are veb
// spellings and are reported instead of being silently rendered. `@{...}` bodies are
// skipped: a `@` inside a V expression is not template syntax.
fn html_interpolation_issues(line string) []HtmlInterpolationIssue {
	if !line.contains('@') {
		return []
	}
	mut issues := []HtmlInterpolationIssue{}
	for segment in html_template_text_segments(line) {
		html_interpolation_issues_in(segment.text, segment.offset, mut issues)
	}
	return issues
}

fn html_interpolation_issues_in(text string, offset int, mut issues []HtmlInterpolationIssue) {
	mut i := 0
	for i < text.len {
		ch := text[i]
		if ch == `@` && i + 1 < text.len && text[i + 1] == `{` {
			end := find_tmpl_balanced_end(text, i + 1, `{`, `}`)
			if end != -1 {
				i = end
				continue
			}
		}
		if ch == `@` && i + 1 < text.len && text[i + 1] == `(` {
			end := find_tmpl_balanced_end(text, i + 1, `(`, `)`)
			if end != -1 {
				issues << HtmlInterpolationIssue{
					start:   offset + i
					end:     offset + end
					message: '`@(...)` is not supported in `$html`; use `@{...}`'
				}
				i = end
				continue
			}
		}
		if ch != `@` {
			i++
			continue
		}
		if i + 1 < text.len && text[i + 1] == `@` {
			i += 2
			continue
		}
		if i + 1 < text.len && is_tmpl_ident_start(text[i + 1]) {
			mut end := i + 2
			for end < text.len && is_tmpl_ident_part(text[end]) {
				end++
			}
			ident := text[i + 1..end]
			// Only a `@` at a word boundary is interpolation syntax; this keeps
			// `user@example.com` and other in-word `@` literal.
			at_boundary := i == 0 || (!is_tmpl_ident_part(text[i - 1])
				&& text[i - 1] !in [`.`, `-`])
			if at_boundary && ident == 'include' {
				if end < text.len && text[end] == `(` {
					call_end := find_tmpl_balanced_end(text, end, `(`, `)`)
					if call_end != -1 {
						i = call_end
						continue
					}
					// Expansion reports an unterminated call once.
					i = text.len
					continue
				}
				issues << HtmlInterpolationIssue{
					start:   offset + i
					end:     offset + end
					message: "`@include` must be called as `@include('path', args)`"
				}
				i = end
				continue
			}
			if at_boundary && ident == 'html' {
				issues << HtmlInterpolationIssue{
					start:   offset + i
					end:     offset + end
					message: "`@html` is not supported in `$html`; use `@include('path', args)`"
				}
				i = end
				continue
			}
			if at_boundary && (ident == 'import' || ident == 'params')
				&& text[..i].trim_space().len == 0 {
				rest := text[i..]
				if (ident == 'import' && is_template_import_line(rest))
					|| (ident == 'params' && is_template_params_line(rest)) {
					i = text.len
					continue
				}
			}
			if ident !in html_template_directives {
				if at_boundary {
					message := if ident in ['js', 'css'] {
						'`@${ident}` is not supported in `$html`; write the HTML tag explicitly'
					} else {
						'`@${ident}` is not supported in `$html`; use `@{${ident}}` (or `@@${ident}` for a literal `@`)'
					}
					issues << HtmlInterpolationIssue{
						start:   offset + i
						end:     offset + end
						message: message
					}
				}
			}
			i = end
			continue
		}
		i++
	}
}

fn nested_template_call_in_expr(body string) string {
	calls := ['$html(', '$tmpl(', '$veb.html(']
	mut i := 0
	for i < body.len {
		ch := body[i]
		if ch in [`'`, `"`, `\``] {
			raw_prefix := ch != `\`` && i > 0 && body[i - 1] == `r`
				&& (i == 1 || !is_tmpl_ident_part(body[i - 2]))
			quote := ch
			i++
			for i < body.len {
				if !raw_prefix && body[i] == `\\` {
					i += 2
					continue
				}
				if body[i] == quote {
					i++
					break
				}
				i++
			}
			continue
		}
		if ch == `/` && i + 1 < body.len {
			if body[i + 1] == `/` {
				i += 2
				for i < body.len && body[i] != `\n` {
					i++
				}
				continue
			}
			if body[i + 1] == `*` {
				i += 2
				for i + 1 < body.len && !(body[i] == `*` && body[i + 1] == `/`) {
					i++
				}
				i += 2
				continue
			}
		}
		for call in calls {
			if body[i..].starts_with(call) {
				return call
			}
		}
		i++
	}
	return ''
}

// nested_template_call_issues finds `$html(...)`, `$tmpl(...)` and `$veb.html(...)` inside
// an `@{...}` interpolation body. V does not parse a `$` intrinsic inside a string
// interpolation, so the generated code would call `html(...)`/`tmpl(...)` and fail
// (with a confusing message and expensive error recovery). `@include` is the supported
// way to nest a typed partial.
fn nested_template_call_issues(line string) []HtmlInterpolationIssue {
	mut issues := []HtmlInterpolationIssue{}
	mut i := 0
	for i < line.len {
		if line[i] == `@` && i + 1 < line.len && line[i + 1] == `{` {
			end := find_tmpl_balanced_end(line, i + 1, `{`, `}`)
			if end != -1 {
				body := line[i + 2..end - 1]
				call := nested_template_call_in_expr(body)
				if call.len > 0 {
					issues << HtmlInterpolationIssue{
						start:   i
						end:     end
						message: '`${call.trim_right('(')}` inside an interpolation is not supported; use `@include` for typed partials'
					}
				}
				i = end
				continue
			}
		}
		i++
	}
	return issues
}

// TemplateParams is a typed template's `@params` declaration: the parameter list text and
// where it is written, so a diagnostic about the declaration can point at the template line
// instead of at the generated function.
struct TemplateParams {
	text   string
	path   string
	line   int // 1-based line of `@params` in `path`
	column int // 1-based column of `text` within that line
}

// TemplateImportSpan is one selectively imported name with its exact line span.
struct TemplateImportSpan {
	name  string
	start int // offset of the name within the template line
	end   int // offset after the name within the template line
}

// TemplateImport is one resolved `@import` directive from a typed template header.
struct TemplateImport {
mut:
	module_path     string
	alias           string // effective alias: explicit `as` alias or the last module segment
	selective       []string
	selective_spans []TemplateImportSpan
	resolved_dir    string
	line            int // 1-based line of `@import` in the template
	column          int // 1-based column of `@import` in that line
	start           int // offset of `@import` within the line
	end             int // offset after the directive within the line
}

// TemplateHeader is the typed template header: its `@params` declaration and `@import`s.
struct TemplateHeader {
mut:
	params       TemplateParams
	imports      []TemplateImport
	import_lines []int // 1-based line numbers of header `@import` directives
}

// TemplateHeaderDiagnosticKind identifies a template header diagnostic without matching
// on its message text.
enum TemplateHeaderDiagnosticKind {
	params_duplicate
	params_misplaced
	import_invalid
	import_duplicate
	import_misplaced
	import_not_found
}

// TemplateHeaderDiagnostic is a header parse/resolve diagnostic before it is attached to a
// source path and queued for deferred reporting.
struct TemplateHeaderDiagnostic {
	kind    TemplateHeaderDiagnosticKind
	line    int
	start   int
	end     int
	message string
}

// TemplateHeaderCacheEntry stores a parsed template header, its diagnostics and the
// source text for the lifetime of one Parser, so repeated calls and remaps do not reread
// the template file.
struct TemplateHeaderCacheEntry {
	header        TemplateHeader
	diagnostics   []TemplateHeaderDiagnostic
	source        string
	source_loaded bool
}

// TemplateSignature maps the generated `fn ...(...)` line back to the `@params` line of the
// template, so a parse or type error inside the parameter list is reported at the template.
// `action` is the veb action name used in the `(veb action: ...)` suffix; it is captured at
// the `$html` call site, where the enclosing function is still known.
struct TemplateSignature {
	path             string
	line             int // 1-based line of `@params`
	generated_column int // 1-based column of the parameter text in the generated signature
	template_column  int // 1-based column of the parameter text in the template line
	action           string
}

// is_template_import_line reports whether a trimmed line starts an `@import` directive.
fn is_template_import_line(trimmed string) bool {
	if !trimmed.starts_with('@import') {
		return false
	}
	return trimmed.len == '@import'.len || trimmed['@import'.len].is_space()
}

// is_css_style_import reports whether an `@import` line is a CSS import that must stay
// literal template text, not a template-local V module import.
fn is_css_style_import(trimmed string) bool {
	rest := trimmed['@import'.len..].trim_space()
	if rest.len == 0 {
		return false
	}
	return rest[0] in [`'`, `"`] || rest.starts_with('url(')
}

// template_parser_probe returns a reusable parser used for small template probes
// (`@import` lines and `@params` lists), so each template does not allocate a full Parser.
fn (mut p Parser) template_parser_probe() &Parser {
	if isnil(p.template_parser_probe) {
		mut probe := Parser.new(p.prefs)
		probe.defer_typed_templates = true
		p.template_parser_probe = probe
	}
	return p.template_parser_probe
}

// reset_template_probe clears the AST, diagnostics and accumulated per-file parser
// state of a reusable probe parser, so probes never leak into later template headers.
fn reset_template_probe(mut probe &Parser) {
	probe.diagnostics.clear()
	probe.diagnostic_limit_reached = false
	probe.pending_template_diagnostics.clear()
	probe.imported_module_names.clear()
	probe.imported_module_aliases.clear()
	probe.parsed_v_files = 0
	probe.parsed_v_file_paths.clear()
	probe.parsed_v_header_files = 0
	probe.parsed_v_header_file_paths.clear()
	probe.template_headers.clear()
	probe.template_identity_cache.clear()
	probe.tmpl_import_cache.clear()
	probe.typed_html_plans.clear()
	probe.template_param_names_cache.clear()
	probe.reported_template_diagnostics.clear()
	probe.deferred_header_diagnostics.clear()
	probe.emitted_typed_templates.clear()
	probe.template_requests.clear()
	probe.typed_template_sources.clear()
	probe.html_template_stack.clear()
	probe.accepted_line_directives.clear()
	probe.has_template_module_import = false
	probe.template_module_call_alias = ''
	probe.has_veb_template = false
	probe.in_generated_template = false
	// reset_file_state() collects pending diagnostics from the scanner state, so clear
	// the scanner too; otherwise a previous probe's lexical errors leak into the next one.
	probe.s.diagnostics.clear()
	probe.s.line_directive_offsets.clear()
	probe.s.line_directives = false
	mut fresh_ast := flat.FlatAst.new()
	probe.a = &fresh_ast
	probe.pending_children = []flat.NodeId{}
}

// parse_template_import_line parses one header `@import` line through the compiler's
// own import parser, so aliases, selective imports, keywords and diagnostics match V.
// The caller supplies a reusable probe Parser to avoid allocating one per header line.
fn parse_template_import_line(mut probe &Parser, path string, trimmed string, line_no int, line_start int) (TemplateImport, string) {
	directive := strip_template_line_comment(trimmed)
	rest := directive['@import'.len..].trim_space()
	if rest.len == 0 {
		return TemplateImport{}, '`@import` requires a module path, e.g. `@import views`'
	}
	// Parse `import ...` (without the template `@`) with the probe parser. The `.vh`
	// suffix suppresses the normal V rule against underscore-prefixed aliases: template
	// code may legitimately import a module as `__v_html`, and the synthetic import node
	// is emitted directly rather than through the normal file-level import validator.
	snippet := directive[1..]
	reset_template_probe(mut probe)
	probe.reset_file_state(path + '.vh')
	mut file_set := token.FileSet.new()
	mut file := file_set.add_file(path, snippet.len)
	file.index_line_starts(snippet)
	probe.a.source_files[probe.cur_file_id] = file
	probe.a.source_buffers << snippet
	probe.s.init(file, snippet)
	probe.next()
	if probe.tok != .key_import {
		return TemplateImport{}, '`@import` requires a module path, e.g. `@import views`'
	}
	node_id := probe.import_stmt()
	if probe.diagnostics.len > 0 {
		return TemplateImport{}, probe.diagnostics[0].message
	}
	if probe.tok != .eof {
		return TemplateImport{}, 'unexpected text after `@import`; use `@import module`, `@import module as alias` or `@import module { Name }`'
	}
	node := probe.a.nodes[int(node_id)]
	module_path := node.value
	alias := node.typ_text()
	mut selective := []string{}
	mut selective_spans := []TemplateImportSpan{}
	line_offset := line_start + 1 // snippet starts just after `@`
	for ci in 0 .. node.children_count {
		child := probe.a.nodes[int(probe.a.child(&node, ci))]
		selective << child.value
		selective_spans << TemplateImportSpan{
			name:  child.value
			start: line_offset + child.pos.offset
			end:   line_offset + child.pos.end
		}
	}
	return TemplateImport{
		module_path:     module_path
		alias:           alias
		selective:       selective
		selective_spans: selective_spans
		line:            line_no
		column:          line_start + 1
		start:           line_start
		end:             line_start + directive.len
	}, ''
}

// parse_template_header parses the leading header of a typed template: blank lines,
// comments, `@import` directives and the optional `@params` declaration, in any order before
// the first content line. CSS `@import` lines stay literal content.
fn parse_template_header(path string) (TemplateHeader, []TemplateHeaderDiagnostic) {
	source := os.read_file(path) or { return TemplateHeader{}, []TemplateHeaderDiagnostic{} }
	mut probe := Parser.new(pref.new_preferences())
	return parse_template_header_lines_with_probe(path, source.split_into_lines(), mut probe)
}

fn parse_template_header_lines(path string, lines []string) (TemplateHeader, []TemplateHeaderDiagnostic) {
	mut probe := Parser.new(pref.new_preferences())
	return parse_template_header_lines_with_probe(path, lines, mut probe)
}

// header_skip_lines_for_content_plans marks header lines that must not be scanned as
// template content when computing opaque ranges. Without it a `<script>` inside an
// `@import` trailing comment or a `//` header comment would switch the whole body to
// raw-text mode for the misplaced-directive checks.
fn header_skip_lines_for_content_plans(lines []string, simple_text bool) map[int]bool {
	mut skip := map[int]bool{}
	mut in_comment := false
	for line_index, line in lines {
		trimmed := line.trim_space()
		if !simple_text && in_comment {
			skip[line_index + 1] = true
			if trimmed.contains('-->') {
				in_comment = false
			}
			continue
		}
		if !simple_text && trimmed.starts_with('<!--') {
			skip[line_index + 1] = true
			if !trimmed.contains('-->') {
				in_comment = true
			}
			continue
		}
		if trimmed.len == 0 || trimmed.starts_with('//') {
			skip[line_index + 1] = true
			continue
		}
		if is_template_params_line(trimmed) {
			skip[line_index + 1] = true
			continue
		}
		if is_template_import_line(trimmed) {
			skip[line_index + 1] = true
			if is_css_style_import(trimmed) {
				break
			}
			continue
		}
		break
	}
	return skip
}

fn parse_template_header_lines_with_probe(path string, lines []string, mut probe &Parser) (TemplateHeader, []TemplateHeaderDiagnostic) {
	mut header := TemplateHeader{}
	mut diagnostics := []TemplateHeaderDiagnostic{}
	mut in_comment := false
	mut in_header := true
	simple_text := !is_html_template_path(path)
	mut content_plans := []TypedHtmlLinePlan{}
	mut content_plans_ready := false
	mut params_seen := false
	mut seen_imports := map[string]bool{}
	for line_index, line in lines {
		trimmed := line.trim_space()
		if !simple_text && in_comment {
			if trimmed.contains('-->') {
				in_comment = false
			}
			continue
		}
		if !simple_text && trimmed.starts_with('<!--') {
			if !trimmed.contains('-->') {
				in_comment = true
			}
			continue
		}
		if trimmed.len == 0 || trimmed.starts_with('//') {
			continue
		}
		line_start := line.index(trimmed) or { 0 }
		is_misplaced_import := is_template_import_line(trimmed) && !is_css_style_import(trimmed)
		is_misplaced_params := is_template_params_line(trimmed)
		if !in_header && (is_misplaced_import || is_misplaced_params) {
			if !content_plans_ready {
				content_plans = parse_typed_html_lines(path, lines,
					header_skip_lines_for_content_plans(lines, simple_text), simple_text).lines
				content_plans_ready = true
			}
			if line_index < content_plans.len
				&& typed_html_offset_in_opaque(content_plans[line_index], line_start) {
				// Raw-text elements and comments contain literal text, not template directives.
				continue
			}
		}
		if in_header {
			if is_template_params_line(trimmed) {
				if params_seen {
					diagnostics << TemplateHeaderDiagnostic{
						kind:    .params_duplicate
						line:    line_index + 1
						start:   line_start
						end:     line_start + trimmed.len
						message: 'template "${os.file_name(path)}" must declare `@params` only once'
					}
				} else {
					params_seen = true
					text := strip_template_line_comment(trimmed['@params'.len..].trim_space())
					mut column := 1
					if text.len > 0 {
						if at := line.index(text) {
							column = at + 1
						}
					}
					header.params = TemplateParams{
						text:   text
						path:   path
						line:   line_index + 1
						column: column
					}
				}
				continue
			}
			if is_template_import_line(trimmed) {
				if is_css_style_import(trimmed) {
					in_header = false
					continue
				}
				// Every header `@import` line is consumed by the header parser,
				// including malformed and duplicate ones, so it is never rendered as
				// template content even when a diagnostic is emitted for it.
				header.import_lines << line_index + 1
				imp, message := parse_template_import_line(mut probe, path, trimmed,
					line_index + 1, line_start)
				if message.len > 0 {
					diagnostics << TemplateHeaderDiagnostic{
						kind:    .import_invalid
						line:    line_index + 1
						start:   line_start
						end:     line_start + trimmed.len
						message: message
					}
				} else if seen_imports[imp.module_path] {
					diagnostics << TemplateHeaderDiagnostic{
						kind:    .import_duplicate
						line:    line_index + 1
						start:   line_start
						end:     line_start + trimmed.len
						message: 'template imports module "${imp.module_path}" more than once'
					}
				} else {
					seen_imports[imp.module_path] = true
					header.imports << imp
				}
				continue
			}
			in_header = false
		}
		if is_misplaced_import {
			diagnostics << TemplateHeaderDiagnostic{
				kind:    .import_misplaced
				line:    line_index + 1
				start:   line_start
				end:     line_start + trimmed.len
				message: '`@import` directives must be in the template header, before the first content line'
			}
		} else if is_misplaced_params {
			diagnostics << TemplateHeaderDiagnostic{
				kind:    .params_misplaced
				line:    line_index + 1
				start:   line_start
				end:     line_start + trimmed.len
				message: '`@params` must be in the template header, before the first content line'
			}
		}
	}
	return header, diagnostics
}

fn clone_template_header(header TemplateHeader) TemplateHeader {
	mut imports := []TemplateImport{cap: header.imports.len}
	for imp in header.imports {
		imports << TemplateImport{
			module_path:     imp.module_path
			alias:           imp.alias
			selective:       imp.selective.clone()
			selective_spans: imp.selective_spans.clone()
			resolved_dir:    imp.resolved_dir
			line:            imp.line
			column:          imp.column
			start:           imp.start
			end:             imp.end
		}
	}
	return TemplateHeader{
		params:       header.params
		imports:      imports
		import_lines: header.import_lines.clone()
	}
}

fn (mut p Parser) parse_template_header_cached(path string) (TemplateHeader, []TemplateHeaderDiagnostic) {
	key := os.real_path(path)
	if entry := p.template_headers[key] {
		return clone_template_header(entry.header), entry.diagnostics.clone()
	}
	source := os.read_file(key) or {
		p.template_headers[key] = TemplateHeaderCacheEntry{}
		return TemplateHeader{}, []TemplateHeaderDiagnostic{}
	}
	mut probe := p.template_parser_probe()
	mut header, diagnostics := parse_template_header_lines_with_probe(key,
		source.split_into_lines(), mut probe)
	if header.params.text.len > 0 {
		header.params = TemplateParams{
			...header.params
			path: key
		}
	}
	p.template_headers[key] = TemplateHeaderCacheEntry{
		header:        clone_template_header(header)
		diagnostics:   diagnostics.clone()
		source:        source
		source_loaded: true
	}
	return header, diagnostics
}

fn (mut p Parser) template_params_cached(path string) TemplateParams {
	key := os.real_path(path)
	if entry := p.template_headers[key] {
		return entry.header.params
	}
	p.parse_template_header_cached(path)
	if entry := p.template_headers[key] {
		return entry.header.params
	}
	return TemplateParams{}
}

fn template_header_diagnostic_key(path string, diagnostic TemplateHeaderDiagnostic) string {
	return '${path}\x00${int(diagnostic.kind)}\x00${diagnostic.line}\x00${diagnostic.start}\x00${diagnostic.end}'
}

// report_template_header_diagnostics records header diagnostics to be emitted once after
// parsing and parallel-worker merge. Deferring them avoids duplicate reports when several
// workers or the finalizing parser diagnose the same template line.
fn (mut p Parser) report_template_header_diagnostics(path string, diagnostics []TemplateHeaderDiagnostic) {
	root := os.real_path(path)
	for diagnostic in diagnostics {
		key := template_header_diagnostic_key(root, diagnostic)
		if p.reported_template_diagnostics[key] {
			continue
		}
		p.reported_template_diagnostics[key] = true
		p.deferred_header_diagnostics[key] = TemplateDiagnostic{
			path:    root
			line:    diagnostic.line
			start:   diagnostic.start
			end:     diagnostic.end
			message: diagnostic.message
		}
	}
}

// append_template_source_diagnostic maps a template source line/column span to a parser
// diagnostic. Header and body diagnostics share this so their spans stay identical.
fn (mut p Parser) append_template_source_diagnostic(registered RegisteredTemplateSource, file string, line int, start int, end int, message string) {
	if line <= 0 || line > registered.lines.len {
		return
	}
	line_text := registered.lines[line - 1]
	line_start := registered.file.line_start(line)
	start_column := int_max(0, int_min(start, line_text.len))
	end_column := int_max(start_column + 1, int_min(end, line_text.len))
	p.append_diagnostic(Diagnostic{
		file:    file
		pos:     token.new_span(registered.id, line_start + start_column, line_start + end_column)
		line:    line
		column:  start + 1
		message: message
	})
}

// flush_deferred_header_diagnostics maps recorded header diagnostics to the real template
// source and appends them to the parser diagnostics exactly once.
fn (mut p Parser) flush_deferred_header_diagnostics() {
	if p.deferred_header_diagnostics.len == 0 {
		return
	}
	mut diagnostics := p.deferred_header_diagnostics.values()
	diagnostics.sort_with_compare(compare_template_diagnostics)
	for diagnostic in diagnostics {
		registered := p.ensure_typed_template_source(diagnostic.path) or { continue }
		p.append_template_source_diagnostic(registered, diagnostic.path, diagnostic.line,
			diagnostic.start, diagnostic.end, diagnostic.message)
	}
	p.deferred_header_diagnostics.clear()
}

// report_misplaced_params_diagnostics reports a misplaced `@params` diagnostic from the
// cached header without cloning the whole header for every `$html` call.
fn (mut p Parser) report_misplaced_params_diagnostics(path string) bool {
	key := os.real_path(path)
	if entry := p.template_headers[key] {
		misplaced := entry.diagnostics.filter(it.kind == .params_misplaced)
		if misplaced.len > 0 {
			p.report_template_header_diagnostics(key, misplaced)
			return true
		}
	}
	return false
}

// load_template_header parses a template header, resolves its `@import` directives against
// the real template file path (never the caller's location), and optionally queues header
// diagnostics for deferred reporting.
fn (mut p Parser) load_template_header(path string, report bool) TemplateHeader {
	mut header, diagnostics := p.parse_template_header_cached(path)
	root := os.real_path(path)
	for i in 0 .. header.imports.len {
		mut imp := header.imports[i]
		imp.resolved_dir = p.resolve_template_import(root, imp.module_path)
		header.imports[i] = imp
		if imp.resolved_dir.len == 0 {
			diagnostics << TemplateHeaderDiagnostic{
				kind:    .import_not_found
				line:    imp.line
				start:   imp.start
				end:     imp.end
				message: 'template import "${imp.module_path}" not found'
			}
		}
	}
	if report {
		p.report_template_header_diagnostics(root, diagnostics)
	}
	return header
}

// resolve_template_import resolves a template `@import` as if written in the real template
// file, and caches the result by template path and import text.
fn (mut p Parser) resolve_template_import(real_template_path string, module_path string) string {
	key := '${real_template_path}\n${module_path}'
	if key in p.tmpl_import_cache {
		return p.tmpl_import_cache[key]
	}
	resolved := p.prefs.get_module_path(module_path, real_template_path)
	normalized := if resolved.len > 0 { os.real_path(resolved) } else { '' }
	p.tmpl_import_cache[key] = normalized
	return normalized
}

// is_template_params_line reports whether a trimmed line declares `@params`, accepting
// any whitespace after the keyword (a tab, not only a space).
fn is_template_params_line(trimmed string) bool {
	if !trimmed.starts_with('@params') {
		return false
	}
	return trimmed.len == '@params'.len || trimmed['@params'.len].is_space()
}

// strip_template_line_comment removes a trailing `// ...` comment from a `@params`
// declaration without touching `//` inside a quoted default value.
fn strip_template_line_comment(s string) string {
	mut in_sq := false
	mut in_dq := false
	mut i := 0
	for i + 1 < s.len {
		ch := s[i]
		if ch == `\\` {
			i += 2
			continue
		}
		if in_sq {
			if ch == `'` {
				in_sq = false
			}
			i++
			continue
		}
		if in_dq {
			if ch == `"` {
				in_dq = false
			}
			i++
			continue
		}
		if ch == `'` {
			in_sq = true
			i++
			continue
		}
		if ch == `"` {
			in_dq = true
			i++
			continue
		}
		if ch == `/` && s[i + 1] == `/` {
			return s[..i].trim_space()
		}
		i++
	}
	return s
}

// template_module_alias returns the in-file alias of x.templating.html, or '' when the
// file does not import it. When the module is imported under several aliases, prefer the
// canonical `html` alias, then the lexicographically first alias for determinism.
fn (p &Parser) template_module_alias() string {
	mut aliases := []string{}
	for alias, path in p.imported_module_aliases {
		if path == 'x.templating.html' && alias != '_' {
			aliases << alias
		}
	}
	if aliases.len == 0 {
		return ''
	}
	if 'html' in aliases {
		return 'html'
	}
	aliases.sort()
	return aliases[0]
}

// split_template_params splits a `@params` declaration on top-level commas, ignoring
// commas inside `()`, `[]`, `{}` and quoted strings.
fn split_template_params(params string) []string {
	mut parts := []string{}
	mut depth := 0
	mut start := 0
	mut in_quote := false
	mut quote := u8(0)
	mut i := 0
	for i < params.len {
		ch := params[i]
		if in_quote {
			if ch == `\\` {
				i += 2
				continue
			}
			if ch == quote {
				in_quote = false
			}
			i++
			continue
		}
		if ch in [`'`, `"`] {
			in_quote = true
			quote = ch
			i++
			continue
		}
		match ch {
			`(`, `[`, `{` {
				depth++
			}
			`)`, `]`, `}` {
				if depth > 0 {
					depth--
				}
			}
			`,` {
				if depth == 0 {
					parts << params[start..i].trim_space()
					start = i + 1
				}
			}
			else {}
		}
		i++
	}
	if start < params.len {
		parts << params[start..].trim_space()
	}
	return parts
}

// template_param_names returns the declared names of a `@params` list, so the generated
// function can mark each as used and avoid an `unused parameter` notice for a slot the
// template does not read yet.
fn (mut p Parser) template_param_names(params string) []string {
	trimmed := params.trim_space()
	if trimmed.len == 0 {
		return []string{}
	}
	if cached := p.template_param_names_cache[trimmed] {
		return cached
	}
	// Parse the parameter list through the compiler parser first, so parameter
	// attributes, mut, variadics and complex type syntax follow V's own grammar.
	mut probe := p.template_parser_probe()
	reset_template_probe(mut probe)
	src := 'module main\nfn __v_html_params(${trimmed}) {}\n'
	ast := probe.parse_text('<template-params>.v', src)
	if probe.diagnostics.len == 0 {
		for node in ast.nodes {
			if node.kind != .fn_decl || node.value != '__v_html_params' {
				continue
			}
			mut names := []string{}
			for ci in 0 .. node.children_count {
				child := ast.nodes[int(ast.child(&node, ci))]
				if child.kind != .param {
					break
				}
				if child.value.len > 0 && child.value != '_' {
					names << child.value
				}
			}
			p.template_param_names_cache[trimmed] = names
			return names
		}
	}
	// Fallback for syntax that only makes sense in the generated signature context.
	mut names := []string{}
	for part in split_template_params(params) {
		tokens := part.fields()
		if tokens.len == 0 {
			continue
		}
		mut i := 0
		if tokens[i] == 'mut' {
			i++
		}
		if i < tokens.len {
			name := tokens[i]
			if name != '_' {
				names << name
			}
		}
	}
	p.template_param_names_cache[trimmed] = names
	return names
}

// template_identity_key returns the stable identity key of a typed template:
// its real template path (made checkout-independent when it lies under vroot, the
// project root or the working directory) and its mode. It never includes the caller,
// parse order or body.
fn (mut p Parser) template_identity_key(path string, mode TmplMode) string {
	cache_key := '${path}\n${int(mode)}'
	if key := p.template_identity_cache[cache_key] {
		return key
	}
	real := os.real_path(path)
	sep := os.path_separator
	mut identity := real
	vroot := if p.prefs.vroot.len > 0 { os.real_path(p.prefs.vroot) } else { '' }
	if vroot.len > 0 && real.starts_with(vroot + sep) {
		identity = 'vroot:' + real[vroot.len + sep.len..]
	} else if p.prefs.module_resolution_root.len > 0 {
		root := os.real_path(p.prefs.module_resolution_root)
		if root.len > 0 && real.starts_with(root + sep) {
			identity = 'project:' + real[root.len + sep.len..]
		}
	} else {
		root := os.real_path(os.getwd())
		if root.len > 0 && real.starts_with(root + sep) {
			identity = 'cwd:' + real[root.len + sep.len..]
		}
	}
	key := '${identity}\n${int(mode)}'
	p.template_identity_cache[cache_key] = key
	return key
}

// template_identity_hash hashes one component of a typed-template function name. The
// JS fallback keeps the parser usable on a backend where hash.wyhash is not implemented.
fn template_identity_hash(key string, seed u64) u64 {
	$if js {
		mut hash_value := seed ^ u64(1469598103934665603)
		for byte_value in key.bytes() {
			hash_value = (hash_value ^ u64(byte_value)) * u64(1099511628211)
		}
		return hash_value
	} $else {
		return hash.sum64_string(key, seed)
	}
}

// typed_template_fn_name returns the stable private function name of a typed template.
// The name depends only on the template's identity, never on its callers or body edits.
fn (mut p Parser) typed_template_fn_name(path string) string {
	key := p.template_identity_key(path, .html)
	if req := p.template_requests[key] {
		return req.fn_name
	}
	h1 := template_identity_hash(key, 0)
	h2 := template_identity_hash(key, 0x9e3779b9)
	name := '__v_html_${h1:016x}${h2:016x}'
	p.template_requests[key] = TemplateRequest{
		path:    os.real_path(path)
		mode:    .html
		fn_name: name
	}
	return name
}

// ensure_typed_template records a template request for the current file and returns its
// stable function name. During finalization it also emits the template (and nested @include
// partials) immediately, so cycle detection sees the active template stack.
fn (mut p Parser) ensure_typed_template(path string) string {
	fn_name := p.typed_template_fn_name(path)
	if !p.finalizing_typed_templates {
		p.has_template_module_import = true
		return fn_name
	}
	key := p.template_identity_key(path, .html)
	if key !in p.emitted_typed_templates {
		if req := p.template_requests[key] {
			p.emit_typed_template_request(req)
		}
	}
	return fn_name
}

// has_typed_template_requests reports whether parsing recorded typed template work that
// finalize_typed_templates would emit.
pub fn (p &Parser) has_typed_template_requests() bool {
	return p.template_requests.len > 0 || p.has_template_module_import
}

// finalize_typed_templates emits every requested typed template function once, in stable
// identity order. It runs after parsing and parallel-worker merge, before the checker.
pub fn (mut p Parser) finalize_typed_templates() {
	if p.prefs.is_fmt {
		p.flush_deferred_header_diagnostics()
		return
	}
	p.finalizing_typed_templates = true
	defer {
		p.finalizing_typed_templates = false
	}
	diag_start := p.diagnostics.len
	mut keys := p.template_requests.keys()
	keys.sort()
	for key in keys {
		// Nested @include calls emit their own requests synchronously, so one sorted
		// pass reaches every template that was requested before or during it.
		if key !in p.emitted_typed_templates {
			if req := p.template_requests[key] {
				p.emit_typed_template_request(req)
			}
		}
	}
	p.flush_deferred_header_diagnostics()
	if p.diagnostics.len - diag_start > 1 {
		mut emitted_diagnostics := p.diagnostics[diag_start..].clone()
		emitted_diagnostics.sort_with_compare(compare_parser_diagnostics)
		for i, diagnostic in emitted_diagnostics {
			p.diagnostics[diag_start + i] = diagnostic
		}
	}
}

// template_contains_identifier reports whether `text` contains `name` as a whole
// identifier, not merely as a prefix of a longer identifier.
fn template_contains_identifier(text string, name string) bool {
	if name.len == 0 || name.len > text.len {
		return false
	}
	mut start := 0
	for {
		pos := text.index_after(name, start) or { return false }
		before_ok := pos == 0 || !is_tmpl_ident_part(text[pos - 1])
		after_ok := pos + name.len == text.len || !is_tmpl_ident_part(text[pos + name.len])
		if before_ok && after_ok {
			return true
		}
		start = pos + 1
	}
}

// template_identifier_in_use reports whether a generated builder identifier could
// collide with a template parameter, header import, body identifier or caller source.
fn template_identifier_in_use(name string, header TemplateHeader, lines []string, caller_src string) bool {
	if template_contains_identifier(caller_src, name) {
		return true
	}
	if template_contains_identifier(header.params.text, name) {
		return true
	}
	for imp in header.imports {
		if imp.alias == name || imp.selective.any(it == name) {
			return true
		}
	}
	for line in lines {
		if template_contains_identifier(line, name) {
			return true
		}
	}
	return false
}

// next_template_builder_name returns a collision-free builder base name and the next
// counter value. Both `<bname>` and `<bname>_parts` are checked.
fn next_template_builder_name(prefix string, counter int, header TemplateHeader, lines []string, caller_src string) (string, int) {
	mut name := '${prefix}${counter}'
	for template_identifier_in_use(name, header, lines, caller_src)
		|| template_identifier_in_use('${name}_parts', header, lines, caller_src) {
		name += '_'
	}
	return name, counter + 1
}

// emit_typed_template_request compiles one template request and adds its synthetic file
// to the internal template module. Nested @include calls recursively emit their own requests.
fn (mut p Parser) emit_typed_template_request(req TemplateRequest) {
	stack_key := p.template_identity_key(req.path, req.mode)
	if stack_key in p.emitted_typed_templates {
		return
	}
	saved_pending := p.pending_template_diagnostics.clone()
	p.pending_template_diagnostics.clear()
	defer {
		p.pending_template_diagnostics = saved_pending
	}
	header := p.load_template_header(req.path, true)
	registered := p.ensure_typed_template_source(req.path) or {
		p.emitted_typed_templates[stack_key] = true
		p.append_diagnostic(Diagnostic{
			file:    req.path
			line:    1
			column:  1
			message: 'reading from template ${req.path} failed'
		})
		return
	}
	p.emitted_typed_templates[stack_key] = true
	bname, next_counter := next_template_builder_name('__v_html_buf_',
		p.veb_tmpl_counter, header, registered.lines, '')
	p.veb_tmpl_counter = next_counter
	p.html_template_stack << stack_key
	defer {
		p.html_template_stack.pop()
	}
	private_html_alias := template_private_html_alias(header, registered.lines)
	escape_helper := '${private_html_alias}.filter'
	body, source_lines := p.compile_template_file(req.path, bname, req.mode, escape_helper,
		header, registered.lines)
	signature_prefix := 'pub fn ${req.fn_name}('
	mut src := strings.new_builder(body.len + 128)
	src.writeln('${signature_prefix}${header.params.text}) ${private_html_alias}.Html {')
	for name in p.template_param_names(header.params.text) {
		src.writeln('\t_ = ${name}')
	}
	src.write_string(body)
	src.writeln('return ${private_html_alias}.raw(${bname})')
	src.writeln('}')
	signature := TemplateSignature{
		path:             header.params.path
		line:             header.params.line
		generated_column: signature_prefix.len + 1
		template_column:  header.params.column
		action:           req.fn_name
	}
	p.emit_typed_template_file(req, registered, src.str(), source_lines, header, escape_helper,
		private_html_alias, signature)
}

fn (mut p Parser) parse_typed_template_call(path string, args_src string, args_start int, call_start int) flat.NodeId {
	call_pos := p.span_to(call_start)
	fn_name := p.ensure_typed_template(path)
	call_name := '${p.template_call_alias()}.${fn_name}'
	saved := p.save_template_parser_state()
	_, _, first_node, first_diagnostic := p.begin_generated_source('${call_name}(${args_src})',
		'<veb-template>', call_pos)
	id := p.expr(.lowest)
	p.restore_template_parser_state(saved)
	// The checker reads a struct literal's type from its source span. Translate the
	// verbatim argument offsets back to V source, keeping call diagnostics on $html.
	delta := args_start - call_name.len - 1
	for i in first_node .. p.a.nodes.len {
		node := p.a.nodes[i]
		pos := if node.kind == .struct_init && node.pos.offset > call_name.len {
			token.new_span(call_pos.id, node.pos.offset + delta, node.pos.end + delta)
		} else {
			call_pos
		}
		p.a.nodes[i] = flat.Node{
			...node
			pos: pos
		}
	}
	for i in first_diagnostic .. p.diagnostics.len {
		p.diagnostics[i] = p.template_call_site_diagnostic(p.diagnostics[i], call_pos)
	}
	return id
}

// template_user_call_site follows `template_call_sites` until the position names a real
// source file. A nested `@include` records its call site against the parent template's
// generated file, so the recorded position is not always user-facing.
fn (p &Parser) template_user_call_site(call_pos token.Pos) token.Pos {
	mut pos := call_pos
	mut visited := map[int]bool{}
	for {
		if pos.id in visited {
			return pos
		}
		visited[pos.id] = true
		pos = p.a.template_call_sites[pos.id] or { return pos }
	}
}

// template_call_span builds a span at `call_pos` that covers the whole call when the
// recorded call span is longer than `span_len`, so a diagnostic without a template line
// underlines the `$html`/`@include` call it came from.
fn template_call_span(call_pos token.Pos, span_len int) token.Pos {
	mut end := call_pos.offset + int_max(1, span_len)
	if call_pos.end > end {
		end = call_pos.end
	}
	return token.new_span(call_pos.id, call_pos.offset, end)
}

// template_call_site_diagnostic moves a diagnostic that has no template line to the
// `$html`/`@include` call that produced the generated code, keeping its message and details.
fn (p &Parser) template_call_site_diagnostic(diagnostic Diagnostic, call_pos token.Pos) Diagnostic {
	pos := template_call_span(call_pos, diagnostic.pos.end - diagnostic.pos.offset)
	call_file := p.a.source_files[call_pos.id] or {
		return Diagnostic{
			...diagnostic
			pos: pos
		}
	}
	position := call_file.position(call_pos)
	return Diagnostic{
		...diagnostic
		pos:    pos
		file:   call_file.name
		line:   position.line
		column: position.column
	}
}

// ensure_typed_template_source registers (or returns) the real template file as a token
// source file for typed template nodes. Header import nodes and the generated body nodes
// share this file id so unused-import checks see them in the same file.
fn (mut p Parser) ensure_typed_template_source(path string) ?RegisteredTemplateSource {
	root_path := os.real_path(path)
	if registered := p.typed_template_sources[root_path] {
		return registered
	}
	mut source := ''
	mut loaded := false
	if entry := p.template_headers[root_path] {
		if entry.source_loaded {
			source = entry.source
			loaded = true
		}
	}
	if !loaded {
		source = os.read_file(root_path) or { return none }
	}
	mut file_set := token.FileSet.new()
	mut file := file_set.add_file(root_path, source.len)
	file.index_lines(source)
	id := p.next_file_id
	p.next_file_id++
	p.a.source_files[id] = file
	registered := RegisteredTemplateSource{
		file:  file
		lines: source.split_into_lines()
		id:    id
	}
	p.typed_template_sources[root_path] = registered
	return registered
}

// add_typed_template_import_node creates an import declaration inside a typed template's
// synthetic file. Header imports carry the template header line span; implicit compiler
// imports have no source span so they are not reported as unused.
fn (mut p Parser) add_typed_template_import_node(module_path string, alias string, selective []TemplateImportSpan, registered RegisteredTemplateSource, imp ?TemplateImport) flat.NodeId {
	mut pos := token.Pos{}
	mut line_start := 0
	if header_import := imp {
		line_start = registered.file.line_start(header_import.line)
		// The checker validates the span as V source; start after the template `@` so
		// `@import x` reads as `import x`.
		pos = token.new_span(registered.id, line_start + header_import.start + 1, line_start + header_import.end)
	}
	mut child_ids := []flat.NodeId{}
	for span in selective {
		child_pos := if imp != none && span.start < span.end {
			token.new_span(registered.id, line_start + span.start, line_start + span.end)
		} else {
			pos
		}
		child_ids << p.add_node(flat.Node{
			kind:  .ident
			value: span.name
			pos:   child_pos
		})
	}
	children_start := if child_ids.len > 0 { p.add_children(child_ids) } else { 0 }
	node := flat.Node{
		kind:           .import_decl
		value:          module_path
		typ:            flat.source_type_id(alias)
		payload:        flat.node_payload([module_path])
		pos:            pos
		children_start: children_start
		children_count: flat.child_count(child_ids.len)
	}
	if pos.is_valid() {
		return p.add_node(node)
	}
	return p.a.add_node(node)
}

// template_private_html_alias returns the alias used by compiler-generated template code.
// It must not collide with any alias the template header declares or any identifier
// appearing in the template source.
fn template_private_html_alias(header TemplateHeader, lines []string) string {
	mut alias := internal_html_alias
	for header.imports.any(it.alias == alias) || lines.any(it.contains(alias)) {
		alias += '_'
	}
	return alias
}

// template_call_alias returns the per-file alias of the hidden internal template module.
// It avoids every identifier spelling present in the caller file, so a user local,
// global or import with the same name cannot collide with the hidden import.
fn (mut p Parser) template_call_alias() string {
	if p.template_module_call_alias.len > 0 {
		return p.template_module_call_alias
	}
	mut alias := internal_template_module_alias
	for alias == p.cur_module || alias in p.imported_module_names
		|| alias in p.imported_module_aliases || p.s.src.contains(alias) {
		alias += '_'
	}
	p.template_module_call_alias = alias
	return alias
}

// TypedTemplateParserContext saves the per-file parser state that must not leak into a
// typed template body: the template has its own module, imports and type namespace.
struct TypedTemplateParserContext {
	spec_predicates                   map[string]SpecPredicate
	spec_interface_methods            map[string][]SpecInterfaceMethod
	spec_struct_interfaces            map[string][]string
	spec_struct_nodes                 map[string]flat.NodeId
	spec_inherited_methods            map[string]bool
	parsing_spec_interface            bool
	cur_file                          string
	cur_module                        string
	is_translated                     bool
	is_generated                      bool
	cur_fn                            string
	cur_fn_offset                     int
	unclosed_fn_offset                int
	cur_fn_generic_params             []string
	inside_type_fn                    bool
	public_type_fn                    bool
	cur_veb_ctx_name                  string
	has_veb_template                  bool
	may_have_local_types              bool
	cur_struct                        string
	cur_method_is_static              bool
	unsafe_depth                      int
	defer_unsafe_depth                int
	comptime_for_vars                 []string
	comptime_method_var               string
	comptime_const_values             map[string]string
	defer_depth                       int
	defer_result_allowed              bool
	nested_block_depth                int
	pending_flag                      bool
	pending_json_as_number            bool
	pending_params                    bool
	pending_typedef                   bool
	pending_export                    string
	pending_noreturn                  bool
	pending_soa                       bool
	pending_has_aligned               bool
	pending_aligned                   string
	skip_next_decl                    bool
	disable_fn_body                   bool
	pending_decl_pub                  bool
	pending_decl_attrs                []string
	pending_decl_attr_kinds           []int
	pending_decl_attr_sources         []string
	pending_decl_has_non_plain_attrs  bool
	in_for_container                  bool
	in_map_value                      int
	parsing_inferred_fixed_array_type bool
	parsing_struct_field_type         bool
	in_const_value                    bool
	parsing_c_struct_fields           bool
	comptime_local_values             map[string]string
	comptime_string_consts            map[string]bool
	comptime_string_imports           map[string]string
	comptime_value_undos              []ComptimeValueUndo
	comptime_value_scopes             []int
	local_binding_counts              map[string]int
	local_binding_undos               []LocalBindingUndo
	local_binding_scopes              []int
	active_lambda_param_counts        map[string]int
	imported_module_names             map[string]bool
	imported_module_aliases           map[string]string
	named_variant_import_types        map[u64]bool
	named_variant_import_scans        map[string]bool
	global_names                      map[string]bool
	pending_children                  []flat.NodeId
	translated_sizeof_type_names      map[u64]bool
	translated_sizeof_const_names     map[string]bool
	translated_sizeof_global_names    map[string]bool
	translated_sizeof_scanned_modules map[string]bool
	file_type_names                   map[u32]bool
	file_type_names_indexed           int
	local_type_names                  flat.TypeTextBindings
	local_type_scopes                 []LocalTypeScope
	local_type_decls_by_block         map[int][]string
	local_type_decls_indexed          bool
	parsed_type_decls                 map[u64]bool
	parsed_type_decls_end             int
	parsed_type_decls_dir             string
	parsed_type_decls_module          string
	parsed_type_decls_context         u32
	type_declaration_context_file     string
	type_declaration_context_module   string
	type_declaration_context          u32
	file_method_names                 map[string]bool
	in_select_branch_condition        int
	in_match_branch_condition         int
	in_array_literal                  int
	inside_array_init_type_expr       bool
	in_struct_init_value              int
	in_enum_field_value               int
	unsupported_inline_asm_guards     map[int]bool
	cross_asm_arch                    string
	cross_asm_pair                    bool
	seen_default_param_value          bool
	anonymous_struct_types            AnonymousStructShapeCache
	anonymous_union_types             AnonymousStructShapeCache
	anonymous_struct_count            int
	anonymous_aggregate_scope         string
	anonymous_aggregate_scope_file    string
	sql_query_data_aliases            map[string]bool
	export_records                    []ExportRecord
	accepted_line_directives          map[int]bool
}

fn (mut p Parser) enter_typed_template_parser_context(synthetic_name string, header TemplateHeader, private_html_alias string) TypedTemplateParserContext {
	saved := TypedTemplateParserContext{
		spec_predicates:                   p.spec_predicates
		spec_interface_methods:            p.spec_interface_methods
		spec_struct_interfaces:            p.spec_struct_interfaces
		spec_struct_nodes:                 p.spec_struct_nodes
		spec_inherited_methods:            p.spec_inherited_methods
		parsing_spec_interface:            p.parsing_spec_interface
		cur_file:                          p.cur_file
		cur_module:                        p.cur_module
		is_translated:                     p.is_translated
		is_generated:                      p.is_generated
		cur_fn:                            p.cur_fn
		cur_fn_offset:                     p.cur_fn_offset
		unclosed_fn_offset:                p.unclosed_fn_offset
		cur_fn_generic_params:             p.cur_fn_generic_params
		inside_type_fn:                    p.inside_type_fn
		public_type_fn:                    p.public_type_fn
		cur_veb_ctx_name:                  p.cur_veb_ctx_name
		has_veb_template:                  p.has_veb_template
		may_have_local_types:              p.may_have_local_types
		cur_struct:                        p.cur_struct
		cur_method_is_static:              p.cur_method_is_static
		unsafe_depth:                      p.unsafe_depth
		defer_unsafe_depth:                p.defer_unsafe_depth
		comptime_for_vars:                 p.comptime_for_vars
		comptime_method_var:               p.comptime_method_var
		comptime_const_values:             p.comptime_const_values
		defer_depth:                       p.defer_depth
		defer_result_allowed:              p.defer_result_allowed
		nested_block_depth:                p.nested_block_depth
		pending_flag:                      p.pending_flag
		pending_json_as_number:            p.pending_json_as_number
		pending_params:                    p.pending_params
		pending_typedef:                   p.pending_typedef
		pending_export:                    p.pending_export
		pending_noreturn:                  p.pending_noreturn
		pending_soa:                       p.pending_soa
		pending_has_aligned:               p.pending_has_aligned
		pending_aligned:                   p.pending_aligned
		skip_next_decl:                    p.skip_next_decl
		disable_fn_body:                   p.disable_fn_body
		pending_decl_pub:                  p.pending_decl_pub
		pending_decl_attrs:                p.pending_decl_attrs
		pending_decl_attr_kinds:           p.pending_decl_attr_kinds
		pending_decl_attr_sources:         p.pending_decl_attr_sources
		pending_decl_has_non_plain_attrs:  p.pending_decl_has_non_plain_attrs
		in_for_container:                  p.in_for_container
		in_map_value:                      p.in_map_value
		parsing_inferred_fixed_array_type: p.parsing_inferred_fixed_array_type
		parsing_struct_field_type:         p.parsing_struct_field_type
		in_const_value:                    p.in_const_value
		parsing_c_struct_fields:           p.parsing_c_struct_fields
		comptime_local_values:             p.comptime_local_values
		comptime_string_consts:            p.comptime_string_consts
		comptime_string_imports:           p.comptime_string_imports
		comptime_value_undos:              p.comptime_value_undos
		comptime_value_scopes:             p.comptime_value_scopes
		local_binding_counts:              p.local_binding_counts
		local_binding_undos:               p.local_binding_undos
		local_binding_scopes:              p.local_binding_scopes
		active_lambda_param_counts:        p.active_lambda_param_counts
		imported_module_names:             p.imported_module_names
		imported_module_aliases:           p.imported_module_aliases
		named_variant_import_types:        p.named_variant_import_types
		named_variant_import_scans:        p.named_variant_import_scans
		global_names:                      p.global_names
		pending_children:                  p.pending_children
		translated_sizeof_type_names:      p.translated_sizeof_type_names
		translated_sizeof_const_names:     p.translated_sizeof_const_names
		translated_sizeof_global_names:    p.translated_sizeof_global_names
		translated_sizeof_scanned_modules: p.translated_sizeof_scanned_modules
		file_type_names:                   p.file_type_names
		file_type_names_indexed:           p.file_type_names_indexed
		local_type_names:                  p.local_type_names
		local_type_scopes:                 p.local_type_scopes
		local_type_decls_by_block:         p.local_type_decls_by_block
		local_type_decls_indexed:          p.local_type_decls_indexed
		parsed_type_decls:                 p.parsed_type_decls
		parsed_type_decls_end:             p.parsed_type_decls_end
		parsed_type_decls_dir:             p.parsed_type_decls_dir
		parsed_type_decls_module:          p.parsed_type_decls_module
		parsed_type_decls_context:         p.parsed_type_decls_context
		type_declaration_context_file:     p.type_declaration_context_file
		type_declaration_context_module:   p.type_declaration_context_module
		type_declaration_context:          p.type_declaration_context
		file_method_names:                 p.file_method_names
		in_select_branch_condition:        p.in_select_branch_condition
		in_match_branch_condition:         p.in_match_branch_condition
		in_array_literal:                  p.in_array_literal
		inside_array_init_type_expr:       p.inside_array_init_type_expr
		in_struct_init_value:              p.in_struct_init_value
		in_enum_field_value:               p.in_enum_field_value
		unsupported_inline_asm_guards:     p.unsupported_inline_asm_guards
		cross_asm_arch:                    p.cross_asm_arch
		cross_asm_pair:                    p.cross_asm_pair
		seen_default_param_value:          p.seen_default_param_value
		anonymous_struct_types:            p.anonymous_struct_types
		anonymous_union_types:             p.anonymous_union_types
		anonymous_struct_count:            p.anonymous_struct_count
		anonymous_aggregate_scope:         p.anonymous_aggregate_scope
		anonymous_aggregate_scope_file:    p.anonymous_aggregate_scope_file
		sql_query_data_aliases:            p.sql_query_data_aliases
		export_records:                    p.export_records
		accepted_line_directives:          p.accepted_line_directives
	}
	p.spec_predicates = map[string]SpecPredicate{}
	p.spec_interface_methods = map[string][]SpecInterfaceMethod{}
	p.spec_struct_interfaces = map[string][]string{}
	p.spec_struct_nodes = map[string]flat.NodeId{}
	p.spec_inherited_methods = map[string]bool{}
	p.parsing_spec_interface = false
	p.cur_file = synthetic_name
	p.cur_module = internal_template_module_name
	p.is_translated = false
	p.is_generated = false
	p.cur_fn = ''
	p.cur_fn_offset = -1
	p.unclosed_fn_offset = -1
	p.cur_fn_generic_params = []string{}
	p.inside_type_fn = false
	p.public_type_fn = false
	p.cur_veb_ctx_name = ''
	p.has_veb_template = false
	p.may_have_local_types = false
	p.cur_struct = ''
	p.cur_method_is_static = false
	p.unsafe_depth = 0
	p.defer_unsafe_depth = 0
	p.comptime_for_vars = []string{}
	p.comptime_method_var = ''
	p.comptime_const_values = map[string]string{}
	p.defer_depth = 0
	p.defer_result_allowed = false
	p.nested_block_depth = 0
	p.pending_flag = false
	p.pending_json_as_number = false
	p.pending_params = false
	p.pending_typedef = false
	p.pending_export = ''
	p.pending_noreturn = false
	p.pending_soa = false
	p.pending_has_aligned = false
	p.pending_aligned = ''
	p.skip_next_decl = false
	p.disable_fn_body = false
	p.pending_decl_pub = false
	p.pending_decl_attrs = []string{}
	p.pending_decl_attr_kinds = []int{}
	p.pending_decl_attr_sources = []string{}
	p.pending_decl_has_non_plain_attrs = false
	p.in_for_container = false
	p.in_map_value = 0
	p.parsing_inferred_fixed_array_type = false
	p.parsing_struct_field_type = false
	p.in_const_value = false
	p.parsing_c_struct_fields = false
	p.comptime_local_values = map[string]string{}
	p.comptime_string_consts = map[string]bool{}
	p.comptime_string_imports = map[string]string{}
	p.comptime_value_undos = []ComptimeValueUndo{}
	p.comptime_value_scopes = []int{}
	p.local_binding_counts = map[string]int{}
	p.local_binding_undos = []LocalBindingUndo{}
	p.local_binding_scopes = []int{}
	p.active_lambda_param_counts = map[string]int{}
	p.imported_module_names = map[string]bool{}
	p.imported_module_aliases = map[string]string{}
	p.named_variant_import_types = map[u64]bool{}
	p.named_variant_import_scans = map[string]bool{}
	p.global_names = map[string]bool{}
	p.pending_children = []flat.NodeId{}
	p.translated_sizeof_type_names = map[u64]bool{}
	p.translated_sizeof_const_names = map[string]bool{}
	p.translated_sizeof_global_names = map[string]bool{}
	p.translated_sizeof_scanned_modules = map[string]bool{}
	for imp in header.imports {
		p.imported_module_names[imp.alias] = true
		p.imported_module_aliases[imp.alias] = imp.module_path
	}
	p.imported_module_names[private_html_alias] = true
	p.imported_module_aliases[private_html_alias] = 'x.templating.html'
	if !header.imports.any(it.alias == 'html') {
		p.imported_module_names['html'] = true
		p.imported_module_aliases['html'] = 'x.templating.html'
	}
	p.file_type_names = map[u32]bool{}
	p.file_type_names_indexed = p.a.nodes.len
	p.local_type_names = flat.TypeTextBindings{}
	p.local_type_scopes = []LocalTypeScope{}
	p.local_type_decls_by_block = map[int][]string{}
	p.local_type_decls_indexed = false
	p.parsed_type_decls = map[u64]bool{}
	p.parsed_type_decls_end = p.a.nodes.len
	p.parsed_type_decls_dir = ''
	p.parsed_type_decls_module = ''
	p.parsed_type_decls_context = 0
	p.type_declaration_context_file = ''
	p.type_declaration_context_module = ''
	p.type_declaration_context = 0
	p.file_method_names = map[string]bool{}
	p.in_select_branch_condition = 0
	p.in_match_branch_condition = 0
	p.in_array_literal = 0
	p.inside_array_init_type_expr = false
	p.in_struct_init_value = 0
	p.in_enum_field_value = 0
	p.unsupported_inline_asm_guards = map[int]bool{}
	p.cross_asm_arch = ''
	p.cross_asm_pair = false
	p.seen_default_param_value = false
	p.anonymous_struct_types = AnonymousStructShapeCache{}
	p.anonymous_union_types = AnonymousStructShapeCache{}
	p.anonymous_struct_count = 0
	p.anonymous_aggregate_scope = ''
	p.anonymous_aggregate_scope_file = ''
	p.sql_query_data_aliases = map[string]bool{}
	p.export_records = []ExportRecord{}
	p.accepted_line_directives = map[int]bool{}
	return saved
}

fn (mut p Parser) leave_typed_template_parser_context(saved TypedTemplateParserContext) {
	p.spec_predicates = saved.spec_predicates
	p.spec_interface_methods = saved.spec_interface_methods
	p.spec_struct_interfaces = saved.spec_struct_interfaces
	p.spec_struct_nodes = saved.spec_struct_nodes
	p.spec_inherited_methods = saved.spec_inherited_methods
	p.parsing_spec_interface = saved.parsing_spec_interface
	p.cur_file = saved.cur_file
	p.cur_module = saved.cur_module
	p.is_translated = saved.is_translated
	p.is_generated = saved.is_generated
	p.cur_fn = saved.cur_fn
	p.cur_fn_offset = saved.cur_fn_offset
	p.unclosed_fn_offset = saved.unclosed_fn_offset
	p.cur_fn_generic_params = saved.cur_fn_generic_params
	p.inside_type_fn = saved.inside_type_fn
	p.public_type_fn = saved.public_type_fn
	p.cur_veb_ctx_name = saved.cur_veb_ctx_name
	p.has_veb_template = saved.has_veb_template
	p.may_have_local_types = saved.may_have_local_types
	p.cur_struct = saved.cur_struct
	p.cur_method_is_static = saved.cur_method_is_static
	p.unsafe_depth = saved.unsafe_depth
	p.defer_unsafe_depth = saved.defer_unsafe_depth
	p.comptime_for_vars = saved.comptime_for_vars
	p.comptime_method_var = saved.comptime_method_var
	p.comptime_const_values = saved.comptime_const_values
	p.defer_depth = saved.defer_depth
	p.defer_result_allowed = saved.defer_result_allowed
	p.nested_block_depth = saved.nested_block_depth
	p.pending_flag = saved.pending_flag
	p.pending_json_as_number = saved.pending_json_as_number
	p.pending_params = saved.pending_params
	p.pending_typedef = saved.pending_typedef
	p.pending_export = saved.pending_export
	p.pending_noreturn = saved.pending_noreturn
	p.pending_soa = saved.pending_soa
	p.pending_has_aligned = saved.pending_has_aligned
	p.pending_aligned = saved.pending_aligned
	p.skip_next_decl = saved.skip_next_decl
	p.disable_fn_body = saved.disable_fn_body
	p.pending_decl_pub = saved.pending_decl_pub
	p.pending_decl_attrs = saved.pending_decl_attrs
	p.pending_decl_attr_kinds = saved.pending_decl_attr_kinds
	p.pending_decl_attr_sources = saved.pending_decl_attr_sources
	p.pending_decl_has_non_plain_attrs = saved.pending_decl_has_non_plain_attrs
	p.in_for_container = saved.in_for_container
	p.in_map_value = saved.in_map_value
	p.parsing_inferred_fixed_array_type = saved.parsing_inferred_fixed_array_type
	p.parsing_struct_field_type = saved.parsing_struct_field_type
	p.in_const_value = saved.in_const_value
	p.parsing_c_struct_fields = saved.parsing_c_struct_fields
	p.comptime_local_values = saved.comptime_local_values
	p.comptime_string_consts = saved.comptime_string_consts
	p.comptime_string_imports = saved.comptime_string_imports
	p.comptime_value_undos = saved.comptime_value_undos
	p.comptime_value_scopes = saved.comptime_value_scopes
	p.local_binding_counts = saved.local_binding_counts
	p.local_binding_undos = saved.local_binding_undos
	p.local_binding_scopes = saved.local_binding_scopes
	p.active_lambda_param_counts = saved.active_lambda_param_counts
	p.imported_module_names = saved.imported_module_names
	p.imported_module_aliases = saved.imported_module_aliases
	p.named_variant_import_types = saved.named_variant_import_types
	p.named_variant_import_scans = saved.named_variant_import_scans
	p.global_names = saved.global_names
	p.pending_children = saved.pending_children
	p.translated_sizeof_type_names = saved.translated_sizeof_type_names
	p.translated_sizeof_const_names = saved.translated_sizeof_const_names
	p.translated_sizeof_global_names = saved.translated_sizeof_global_names
	p.translated_sizeof_scanned_modules = saved.translated_sizeof_scanned_modules
	p.file_type_names = saved.file_type_names
	p.file_type_names_indexed = saved.file_type_names_indexed
	p.local_type_names = saved.local_type_names
	p.local_type_scopes = saved.local_type_scopes
	p.local_type_decls_by_block = saved.local_type_decls_by_block
	p.local_type_decls_indexed = saved.local_type_decls_indexed
	p.parsed_type_decls = saved.parsed_type_decls
	p.parsed_type_decls_end = saved.parsed_type_decls_end
	p.parsed_type_decls_dir = saved.parsed_type_decls_dir
	p.parsed_type_decls_module = saved.parsed_type_decls_module
	p.parsed_type_decls_context = saved.parsed_type_decls_context
	p.type_declaration_context_file = saved.type_declaration_context_file
	p.type_declaration_context_module = saved.type_declaration_context_module
	p.type_declaration_context = saved.type_declaration_context
	p.file_method_names = saved.file_method_names
	p.in_select_branch_condition = saved.in_select_branch_condition
	p.in_match_branch_condition = saved.in_match_branch_condition
	p.in_array_literal = saved.in_array_literal
	p.inside_array_init_type_expr = saved.inside_array_init_type_expr
	p.in_struct_init_value = saved.in_struct_init_value
	p.in_enum_field_value = saved.in_enum_field_value
	p.unsupported_inline_asm_guards = saved.unsupported_inline_asm_guards
	p.cross_asm_arch = saved.cross_asm_arch
	p.cross_asm_pair = saved.cross_asm_pair
	p.seen_default_param_value = saved.seen_default_param_value
	p.anonymous_struct_types = saved.anonymous_struct_types
	p.anonymous_union_types = saved.anonymous_union_types
	p.anonymous_struct_count = saved.anonymous_struct_count
	p.anonymous_aggregate_scope = saved.anonymous_aggregate_scope
	p.anonymous_aggregate_scope_file = saved.anonymous_aggregate_scope_file
	p.sql_query_data_aliases = saved.sql_query_data_aliases
	p.export_records = saved.export_records
	p.accepted_line_directives = saved.accepted_line_directives
}

// emit_typed_template_file adds one typed template function to the internal synthetic
// module. The synthetic file marker is placed beside the template on disk so the driver's
// normal import resolver anchors the template's `@import`s to the template directory.
fn (mut p Parser) emit_typed_template_file(req TemplateRequest, registered RegisteredTemplateSource, source string, source_lines []TemplateSourceLine, header TemplateHeader, helper string, private_html_alias string, signature TemplateSignature) {
	root_path := os.real_path(req.path)
	synthetic_name := '${root_path}${flat.internal_template_file_marker}${req.fn_name}'
	marker_id := p.a.add_node(flat.internal_template_file_node(synthetic_name))
	module_id := p.add_node(flat.Node{
		kind:  .module_decl
		value: internal_template_module_name
		pos:   token.new_pos(registered.id, 0)
	})
	mut import_ids := []flat.NodeId{}
	for imp in header.imports {
		import_ids << p.add_typed_template_import_node(imp.module_path, imp.alias,
			imp.selective_spans, registered, imp)
	}
	// Compiler-generated code always uses a private alias, independent of the template's
	// own imports. Template body code gets the implicit `html` alias unless the template
	// declared another module under that name.
	import_ids << p.add_typed_template_import_node('x.templating.html', private_html_alias,
		[]TemplateImportSpan{}, registered, none)
	if !header.imports.any(it.alias == 'html') {
		import_ids << p.add_typed_template_import_node('x.templating.html', 'html',
			[]TemplateImportSpan{}, registered, none)
	}
	call_pos := token.new_pos(registered.id, 0)
	saved_context := p.enter_typed_template_parser_context(synthetic_name, header,
		private_html_alias)
	fn_ids := p.parse_top_level_from_source(source, req.path, call_pos, source_lines,
		req.mode, helper, signature, true)
	p.leave_typed_template_parser_context(saved_context)
	mut child_ids := []flat.NodeId{}
	child_ids << module_id
	child_ids << import_ids
	child_ids << fn_ids
	children_start := p.add_children(child_ids)
	trailing_id := p.add_node(flat.Node{
		kind:           .file
		value:          synthetic_name
		typ:            flat.source_type_id(flat.internal_template_file_type)
		children_start: children_start
		children_count: flat.child_count(child_ids.len)
		pos:            token.new_span(registered.id, 0, 0)
	})
	p.a.file_node_ids << int(marker_id)
	p.a.file_node_ids << int(trailing_id)
}

// add_hidden_template_module_import adds the caller file's hidden import of the internal
// typed template module. Its position is intentionally invalid: it is compiler wiring, not
// user source, so unused-import and duplicate-import diagnostics ignore it.
fn (mut p Parser) add_hidden_template_module_import() flat.NodeId {
	alias := p.template_call_alias()
	return p.a.add_node(flat.Node{
		kind:    .import_decl
		value:   internal_template_module_name
		typ:     flat.source_type_id(alias)
		payload: flat.node_payload([internal_template_module_name])
	})
}
