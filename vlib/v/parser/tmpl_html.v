// This file holds the `$html`-specific parts of the template compiler: the directives
// `$html` accepts, the diagnostics it reports for veb spellings, typed `@params`/`@html`
// templates, and the path resolver shared by `$html` and `@html`. `$tmpl`/`$veb.html` keep
// their own behavior in tmpl.v.
module parser

import os
import strings
import v.flat
import v.token
import v.util

// resolve_html_template_path_in resolves the path written in a `$html('...')` call or an
// `@html(...)` directive to an existing template file. The path names the file exactly:
// nothing is appended, so the extension is required. `base_dir` is the calling source
// file's directory for `$html` and the including template's directory for `@html`.
// Returns none when no candidate exists.
fn resolve_html_template_path_in(base_dir string, path string) ?string {
	for candidate in html_template_path_candidates(base_dir, path) {
		if os.is_file(candidate) {
			return candidate
		}
	}
	return none
}

// html_template_path_candidates lists, in order, the places a `$html`/`@html` path may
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

// html_template_missing_extension reports whether `path` only failed to resolve because it
// omits the extension, i.e. `${path}.html` does exist next to it. Used to turn a plain
// "not found" into an actionable hint.
fn html_template_missing_extension(base_dir string, path string) bool {
	if os.file_ext(path).len > 0 {
		return false
	}
	return resolve_html_template_path_in(base_dir, path + '.html') != none
}

// next_html_template_call skips escaped sigils and V expressions in template text.
fn next_html_template_call(line string, start int) ?int {
	mut i := start
	for i + 1 < line.len {
		if line[i] in [`@`, `$`] && line[i + 1] == line[i] {
			i += 2
			continue
		}
		if line[i] == `$` && line[i + 1] == `{` {
			end := find_tmpl_balanced_end(line, i + 1, `{`, `}`)
			if end > i {
				i = end
				continue
			}
		}
		if line[i] == `@` && line[i..].starts_with('@html(') {
			return i
		}
		i++
	}
	return none
}

// expand_html_template_calls replaces `@html('path', args)` with an interpolation of the
// generated typed-template function. The partial must declare `@params`; untyped partials
// keep using `@include`, which pastes the parent's scope.
// `report` selects the two consumers: compiling a template reports each rejected call and
// emits the partial's function, while remapping a generated line only needs the same text
// and must stay silent (a second report would duplicate every diagnostic, and a second
// emission would duplicate the function).
fn (mut p Parser) expand_html_template_calls(line string, source_file string, line_no int, helper string, report bool) string {
	if !line.contains('@html(') {
		return line
	}
	root := os.real_path(source_file)
	base_dir := os.dir(root)
	mut out := strings.new_builder(line.len + 32)
	mut i := 0
	for {
		pos := next_html_template_call(line, i) or {
			out.write_string(line[i..])
			break
		}
		out.write_string(line[i..pos])
		open := pos + '@html'.len
		close := find_tmpl_balanced_end(line, open, `(`, `)`)
		if close < 0 {
			if report {
				p.pending_template_diagnostics << TemplateDiagnostic{
					path:    source_file
					line:    line_no
					start:   pos
					end:     line.len
					message: "`@html` requires a call, e.g. `@html('path', args)`"
				}
			}
			out.write_string(line[pos..])
			break
		}
		call_args := line[open + 1..close - 1]
		parts := split_template_params(call_args)
		if parts.len == 0 {
			if report {
				p.pending_template_diagnostics << TemplateDiagnostic{
					path:    source_file
					line:    line_no
					start:   pos
					end:     close
					message: "`@html` requires a template path, e.g. `@html('path', args)`"
				}
			}
			out.write_string(line[pos..close])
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
					start:   pos
					end:     close
					message: "`@html` template path must be a string literal, e.g. `@html('path', args)`"
				}
			}
			out.write_string(line[pos..close])
			i = close
			continue
		}
		path := path_part[1..path_part.len - 1]
		args := if parts.len > 1 { parts[1..].join(', ') } else { '' }
		resolved := resolve_html_template_path_in(base_dir, path) or { '' }
		if resolved.len == 0 {
			if report {
				mut message := '`@html` template "${path}" not found'
				if html_template_missing_extension(base_dir, path) {
					message += '; the path must include the file extension, did you mean "${path}.html"?'
				}
				p.pending_template_diagnostics << TemplateDiagnostic{
					path:    source_file
					line:    line_no
					start:   pos
					end:     close
					message: message
				}
			}
			i = close
			continue
		}
		params := template_params(resolved)
		if params.text.len == 0 {
			if report {
				p.pending_template_diagnostics << TemplateDiagnostic{
					path:    source_file
					line:    line_no
					start:   pos
					end:     close
					message: '`@html` template "${path}" must declare @params; untyped partials are not supported in `$html`'
				}
			}
			i = close
			continue
		}
		if resolved in p.html_template_stack {
			if report {
				p.pending_template_diagnostics << TemplateDiagnostic{
					path:    source_file
					line:    line_no
					start:   pos
					end:     close
					message: 'A recursive @html call is being made on template "${path}"'
				}
			}
			i = close
			continue
		}
		alias := helper.all_before_last('.')
		fn_name := if report {
			p.ensure_typed_template(alias, resolved, params, p.span_to(p.tok_pos))
		} else {
			// Compiling the template already emitted the function; look the name up so a
			// remap reproduces the same text without emitting it again.
			p.typed_template_names['${resolved}\n${params.text}'] or { '' }
		}
		if fn_name.len == 0 {
			out.write_string(line[pos..close])
			i = close
			continue
		}
		out.write_string('\${${fn_name}(${args})}')
		i = close
	}
	return out.str()
}

// html_template_directives are the `@name` spellings that are directives in `$html`.
// Any other bare `@name` is veb interpolation shorthand, which `$html` rejects.
const html_template_directives = ['if', 'else', 'for', 'end', 'endif', 'endfor', 'include', 'html',
	'import', 'params']

// HtmlTextSegment is a slice of a template line that is rendered as text, not V code.
struct HtmlTextSegment {
	text   string
	offset int
}

// HtmlInterpolationIssue is one veb-only interpolation spelling (`@{...}`, `@(...)`, bare
// `@name`) found in `$html` template text, with the span to report.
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

// html_interpolation_issues finds `@{...}`, `@(...)` and bare `@name` interpolations in
// the template text of a line. `$html` has one value syntax (`${...}`), so the veb
// spellings are reported instead of being silently rendered. `${...}` bodies are skipped:
// a `@` inside a V expression is not template syntax.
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
		if (ch == `$` || ch == `@`) && i + 1 < text.len && text[i + 1] == `{` {
			end := find_tmpl_balanced_end(text, i + 1, `{`, `}`)
			if end != -1 {
				if ch == `@` {
					issues << HtmlInterpolationIssue{
						start:   offset + i
						end:     offset + end
						message: '`@{...}` is not supported in `$html`; use `\${...}`'
					}
				}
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
					message: '`@(...)` is not supported in `$html`; use `\${...}`'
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
			if ident == 'html' && end < text.len && text[end].is_space() {
				mut j := end
				for j < text.len && text[j].is_space() {
					j++
				}
				if j < text.len && text[j] in [`'`, `"`, `(`] {
					issues << HtmlInterpolationIssue{
						start:   offset + i
						end:     offset + j + 1
						message: "`@html` must be called as `@html('path', args)`"
					}
					i = end
					continue
				}
			}
			if ident in ['include', 'html', 'import', 'params'] {
				i = skip_template_directive(text, end, ident)
				continue
			}
			if ident !in html_template_directives {
				// Only a `@` at a word boundary is interpolation syntax; this keeps
				// `user@example.com` and other in-word `@` literal.
				at_boundary := i == 0 || (!is_tmpl_ident_part(text[i - 1])
					&& text[i - 1] !in [`.`, `-`])
				if at_boundary {
					message := if ident in ['js', 'css'] {
						'`@${ident}` is not supported in `$html`; write the HTML tag explicitly'
					} else {
						'`@${ident}` is not supported in `$html`; use `\${${ident}}` (or `@@${ident}` for a literal `@`)'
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

// nested_template_call_issues finds `$html(...)`, `$tmpl(...)` and `$veb.html(...)` inside
// an interpolation body. V does not parse a `$` intrinsic inside `${...}` string
// interpolation, so the generated code would call `html(...)`/`tmpl(...)` and fail
// (with a confusing message and expensive error recovery). `@html` is the supported
// way to nest a typed partial.
fn nested_template_call_issues(line string) []HtmlInterpolationIssue {
	mut issues := []HtmlInterpolationIssue{}
	mut i := 0
	for i < line.len {
		if (line[i] == `$` || line[i] == `@`) && i + 1 < line.len && line[i + 1] == `{` {
			end := find_tmpl_balanced_end(line, i + 1, `{`, `}`)
			if end != -1 {
				body := line[i + 2..end - 1]
				for call in ['$html(', '$tmpl(', '$veb.html('] {
					if body.contains(call) {
						issues << HtmlInterpolationIssue{
							start:   i
							end:     end
							message: '`${call.trim_right('(')}` inside an interpolation is not supported; use `@html` for typed partials'
						}
						break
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

// skip_template_directive returns the offset after a directive whose payload is a path
// or a call (`@include 'x'`, `@html('x', args)`, `@import 'x'`, `@params ...`). The rest
// of the line is still template text and is scanned normally.
fn skip_template_directive(text string, after_ident int, ident string) int {
	if ident in ['include', 'import', 'params'] {
		return text.len
	}
	mut i := after_ident
	for i < text.len && text[i].is_space() {
		i++
	}
	if i < text.len && text[i] in [`'`, `"`] {
		quote := text[i]
		i++
		for i < text.len && text[i] != quote {
			i++
		}
		if i < text.len {
			i++
		}
	}
	if ident == 'html' {
		// `@html('path', args)`: skip the whole call.
		if after_ident < text.len && text[after_ident] == `(` {
			end := find_tmpl_balanced_end(text, after_ident, `(`, `)`)
			if end != -1 {
				return end
			}
		}
		return after_ident
	}
	return i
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

// template_params returns the `@params` declaration of a template, or an empty one when it
// has none. It must be the first non-empty, non-comment line; a leading HTML comment may
// span several lines, and any whitespace (including a tab) may follow `@params`.
fn template_params(path string) TemplateParams {
	lines := os.read_lines(path) or { return TemplateParams{} }
	mut in_comment := false
	for line_index, line in lines {
		trimmed := line.trim_space()
		if in_comment {
			if trimmed.contains('-->') {
				in_comment = false
			}
			continue
		}
		if trimmed.starts_with('<!--') {
			if !trimmed.contains('-->') {
				in_comment = true
			}
			continue
		}
		if trimmed.len == 0 || trimmed.starts_with('//') {
			continue
		}
		if is_template_params_line(trimmed) {
			text := strip_template_line_comment(trimmed['@params'.len..].trim_space())
			mut column := 1
			if text.len > 0 {
				if at := line.index(text) {
					column = at + 1
				}
			}
			return TemplateParams{
				text:   text
				path:   path
				line:   line_index + 1
				column: column
			}
		}
		break
	}
	return TemplateParams{}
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
fn template_param_names(params string) []string {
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
	return names
}

// typed_template_fn_name returns the private function name of a typed template. A counter
// keeps the names collision-free (a truncated hash could silently alias two templates), and
// the key (template path plus its `@params` text) makes repeated calls in one file reuse the
// function already emitted for that file.
fn (mut p Parser) typed_template_fn_name(path string, params string) string {
	key := '${path}\n${params}'
	if name := p.typed_template_names[key] {
		return name
	}
	name := '__v3_html_${p.typed_template_counter}'
	p.typed_template_counter++
	p.typed_template_names[key] = name
	return name
}

// ensure_typed_template emits the template's function once per file and returns its name.
// `alias` is the in-file alias of x.templating.html, used for the escape helper and the
// returned `Html` type.
fn (mut p Parser) ensure_typed_template(alias string, path string, params TemplateParams, call_pos token.Pos) string {
	fn_name := p.typed_template_fn_name(path, params.text)
	if fn_name in p.emitted_typed_templates {
		return fn_name
	}
	p.emitted_typed_templates[fn_name] = true
	bname := 'v3tmpl_${p.veb_tmpl_counter}'
	p.veb_tmpl_counter++
	escape_helper := '${alias}.filter'
	p.html_template_stack << path
	defer {
		p.html_template_stack.pop()
	}
	body, source_lines := p.compile_template_file(path, bname, .html, escape_helper)
	signature_prefix := 'fn ${fn_name}('
	mut src := strings.new_builder(body.len + 128)
	src.writeln('${signature_prefix}${params.text}) ${alias}.Html {')
	for name in template_param_names(params.text) {
		src.writeln('\t_ = ${name}')
	}
	src.write_string(body)
	src.writeln('return ${alias}.Html(${bname})')
	src.writeln('}')
	p.generated_template_sources << GeneratedTemplateSource{
		source:        src.str()
		template_path: path
		call_pos:      call_pos
		source_lines:  source_lines
		mode:          .html
		helper:        escape_helper
		signature:     TemplateSignature{
			path:             params.path
			line:             params.line
			generated_column: signature_prefix.len + 1
			template_column:  params.column
			action:           p.template_action_name()
		}
	}
	return fn_name
}

fn (mut p Parser) parse_typed_template_call(helper string, path string, params TemplateParams, args_src string, args_start int, call_start int) flat.NodeId {
	call_pos := p.span_to(call_start)
	fn_name := p.ensure_typed_template(helper, path, params, call_pos)
	saved := p.save_template_parser_state()
	_, _, first_node, first_diagnostic := p.begin_generated_source('${fn_name}(${args_src})',
		'<veb-template>', call_pos)
	id := p.expr(.lowest)
	p.restore_template_parser_state(saved)
	// The checker reads a struct literal's type from its source span. Translate the
	// verbatim argument offsets back to V source, keeping call diagnostics on $html.
	delta := args_start - fn_name.len - 1
	for i in first_node .. p.a.nodes.len {
		node := p.a.nodes[i]
		pos := if node.kind == .struct_init && node.pos.offset > fn_name.len {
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
// source file. A nested `@html` records its call site against the parent template's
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
// underlines the `$html`/`@html` call it came from.
fn template_call_span(call_pos token.Pos, span_len int) token.Pos {
	mut end := call_pos.offset + int_max(1, span_len)
	if call_pos.end > end {
		end = call_pos.end
	}
	return token.new_span(call_pos.id, call_pos.offset, end)
}

// template_call_site_diagnostic moves a diagnostic that has no template line to the
// `$html`/`@html` call that produced the generated code, keeping its message and details.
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
