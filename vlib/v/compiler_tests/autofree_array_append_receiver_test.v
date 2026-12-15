// vtest ownership
import os
import v.cmdexec

const autofree_array_append_receiver_source = 'struct AppendLabel {
	name string
}

struct AppendEnvelope {
	label AppendLabel
}

struct OptionalAppendNames {
mut:
	names ?[]string
}

fn (label AppendLabel) append_from_value_receiver() []string {
	mut names := []string{}
	names << label.name
	return names
}

fn append_from_value_parameter(label AppendLabel) []string {
	mut names := []string{}
	names << label.name
	return names
}

fn append_from_nested_parameter(envelope AppendEnvelope) []string {
	mut names := []string{}
	names << envelope.label.name
	return names
}

fn append_from_parenthesized_parameter(label AppendLabel) []string {
	mut names := []string{}
	names << (label).name
	return names
}

fn append_from_indexed_parameter(labels []AppendLabel) []string {
	mut names := []string{}
	names << labels[0].name
	return names
}

fn (label &AppendLabel) append_from_pointer_receiver() []string {
	mut names := []string{}
	names << label.name
	return names
}

fn append_from_optional_array(label AppendLabel) ![]string {
	mut holder := OptionalAppendNames{
		names: []string{}
	}
	holder.names or { return error("missing array") } << label.name
	return holder.names or { return error("missing array") }
}

fn append_after_sibling_shadow(label AppendLabel, n int) []string {
	// V rejects shadowing, so the same-named local lives in a function literal scope.
	shadow_len := fn (n int) int {
		label := AppendLabel{
			name: "shadow".repeat(n)
		}
		return label.name.len
	}(n)
	assert shadow_len > 0
	mut names := []string{}
	names << label.name
	return names
}

fn append_from_owned_local(n int) []string {
	label := AppendLabel{
		name: "local".repeat(n)
	}
	mut names := []string{}
	names << label.name
	return names
}

fn append_from_shadowed_parameter(label AppendLabel, n int) []string {
	// V rejects shadowing, so the local named like the parameter lives in a function literal.
	append_local := fn (n int) []string {
		mut names := []string{}
		if n > 0 {
			label := AppendLabel{
				name: "local".repeat(n)
			}
			names << label.name
		}
		return names
	}
	assert label.name.len >= 0
	return append_local(n)
}

fn append_from_fresh_call(n int) []string {
	mut names := []string{}
	names << "fresh".repeat(n)
	return names
}

fn main() {}
'

fn autofree_array_append_receiver_body(code string, name string) string {
	mut active := false
	mut lines := []string{}
	for line in code.split_into_lines() {
		if !active {
			if line.starts_with(' ') || line.starts_with('\t')
				|| !line.contains('${name}(') || !line.ends_with('{') {
				continue
			}
			active = true
		}
		lines << line
		if line == '}' {
			return lines.join('\n')
		}
	}
	panic('missing generated function definition: ${name}')
}

// autofree_array_append_receiver_literal_body returns the generated body of the first
// function literal that the function `name` references.
fn autofree_array_append_receiver_literal_body(code string, name string) string {
	body := autofree_array_append_receiver_body(code, name)
	marker := '__anon_fn_'
	start := body.index(marker) or { panic('missing function literal in ${name}: ${body}') }
	mut begin := start
	for begin > 0 && (body[begin - 1].is_alnum() || body[begin - 1] == `_`) {
		begin--
	}
	mut end := start + marker.len
	for end < body.len && body[end].is_digit() {
		end++
	}
	return autofree_array_append_receiver_body(code, body[begin..end])
}

fn test_autofree_array_append_copies_borrowed_receiver_fields() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_append_receiver_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	c_path := os.join_path(root, 'main.c')
	os.write_file(source, autofree_array_append_receiver_source)!
	for autofree in [false, true] {
		for mode in [['-no-parallel'], []string{}] {
			mut args := ['-nocache', '-no-skip-unused', '-gc', 'none', ...mode]
			if autofree {
				args << '-autofree'
			}
			args << ['-o', c_path, source]
			compiled := cmdexec.run_in_merged_with_env(@VEXE, args, '', {
				'VFLAGS':               ''
				'VTOOLS_CACHE_VERBOSE': ''
			})
			context := 'autofree=${autofree}, mode=${mode}'
			assert compiled.exit_code == 0, '${context}: ${compiled.output}'
			code := os.read_file(c_path)!
			expected_clones := if autofree { 1 } else { 0 }
			for name in ['append_from_value_receiver', 'append_from_value_parameter',
				'append_from_nested_parameter', 'append_from_parenthesized_parameter',
				'append_from_indexed_parameter', 'append_from_pointer_receiver',
				'append_from_optional_array', 'append_after_sibling_shadow'] {
				body := autofree_array_append_receiver_body(code, name)
				assert body.contains('array_push('), '${context} ${name}: ${body}'
				assert body.count('string__clone(') == expected_clones, '${context} ${name}: ${body}'
			}
			// Fresh local fields and call results retain their storage-transfer behavior.
			for name in ['append_from_owned_local', 'append_from_shadowed_parameter',
				'append_from_fresh_call'] {
				body := if name == 'append_from_shadowed_parameter' {
					autofree_array_append_receiver_literal_body(code, name)
				} else {
					autofree_array_append_receiver_body(code, name)
				}
				assert body.contains('array_push('), '${context} ${name}: ${body}'
				assert !body.contains('string__clone('), '${context} ${name}: ${body}'
			}
		}
	}
}
