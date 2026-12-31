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

@[markused]
fn (label AppendLabel) append_from_value_receiver() []string {
	mut names := []string{}
	names << label.name
	return names
}

@[markused]
fn append_from_value_parameter(label AppendLabel) []string {
	mut names := []string{}
	names << label.name
	return names
}

@[markused]
fn append_from_nested_parameter(envelope AppendEnvelope) []string {
	mut names := []string{}
	names << envelope.label.name
	return names
}

@[markused]
fn append_from_parenthesized_parameter(label AppendLabel) []string {
	mut names := []string{}
	names << (label).name
	return names
}

@[markused]
fn append_from_indexed_parameter(labels []AppendLabel) []string {
	mut names := []string{}
	names << labels[0].name
	return names
}

@[markused]
fn (label &AppendLabel) append_from_pointer_receiver() []string {
	mut names := []string{}
	names << label.name
	return names
}

@[markused]
fn append_from_optional_array(label AppendLabel) ![]string {
	mut holder := OptionalAppendNames{
		names: []string{}
	}
	holder.names or { return error("missing array") } << label.name
	return holder.names or { return error("missing array") }
}

@[markused]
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

@[markused]
fn append_from_owned_local(n int) []string {
	label := AppendLabel{
		name: "local".repeat(n)
	}
	mut names := []string{}
	names << label.name
	return names
}

@[markused]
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

@[markused]
fn append_from_fresh_call(n int) []string {
	mut names := []string{}
	names << "fresh".repeat(n)
	return names
}

fn main() {}
'

fn autofree_array_append_receiver_body(code []string, name string) string {
	marker := '${name}('
	mut start := -1
	for i, line in code {
		if start < 0 {
			if line.starts_with(' ') || line.starts_with('\t')
				|| !line.contains(marker) || !line.ends_with('{') {
				continue
			}
			start = i
		}
		if line == '}' {
			return code[start..i + 1].join('\n')
		}
	}
	panic('missing generated function definition: ${name}')
}

// autofree_array_append_receiver_literal_body returns the generated body of the first
// function literal that the function `name` references.
fn autofree_array_append_receiver_literal_body(code []string, name string) string {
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

struct AppendReceiverCase {
	autofree bool
	mode     []string
	c_path   string
}

fn test_autofree_array_append_copies_borrowed_receiver_fields() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_append_receiver_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_array_append_receiver_source)!
	mut cases := []AppendReceiverCase{}
	for autofree in [false, true] {
		for mode in [['-no-parallel'], []string{}] {
			cases << AppendReceiverCase{
				autofree: autofree
				mode:     mode
				c_path:   os.join_path(root, 'case_${cases.len}.c')
			}
		}
	}
	mut jobs := []thread os.Result{cap: cases.len}
	for fixture in cases {
		mut args := ['-nocache', '-gc', 'none', ...fixture.mode]
		if fixture.autofree {
			args << '-autofree'
		}
		args << ['-o', fixture.c_path, source]
		jobs << spawn cmdexec.run_in_merged_with_env(@VEXE, args, '', {
			'VFLAGS':               ''
			'VTOOLS_CACHE_VERBOSE': ''
		})
	}
	results := jobs.wait()
	for i, fixture in cases {
		compiled := results[i]
		context := 'autofree=${fixture.autofree}, mode=${fixture.mode}'
		assert compiled.exit_code == 0, '${context}: ${compiled.output}'
		code := os.read_file(fixture.c_path)!.split_into_lines()
		expected_clones := if fixture.autofree { 1 } else { 0 }
		for name in ['append_from_value_receiver', 'append_from_value_parameter',
			'append_from_nested_parameter', 'append_from_parenthesized_parameter',
			'append_from_indexed_parameter', 'append_from_pointer_receiver',
			'append_from_optional_array', 'append_after_sibling_shadow', 'append_from_owned_local'] {
			body := autofree_array_append_receiver_body(code, name)
			assert body.contains('array_push('), '${context} ${name}: ${body}'
			// The function also returns a copy of the array, since it frees `holder`.
			extra_clones := if fixture.autofree && name == 'append_from_optional_array' {
				1
			} else {
				0
			}
			assert body.count('string__clone(') == expected_clones + extra_clones, '${context} ${name}: ${body}'
		}
		// A field of an owned local is copied, also when the local is named like a
		// parameter: the local still frees the field when it goes out of scope.
		literal_body := autofree_array_append_receiver_literal_body(code, 'append_from_shadowed_parameter')
		assert literal_body.contains('array_push('), '${context}: ${literal_body}'
		assert literal_body.count('string__clone(') == expected_clones, '${context}: ${literal_body}'
		// Call results retain their storage-transfer behavior.
		fresh_body := autofree_array_append_receiver_body(code, 'append_from_fresh_call')
		assert fresh_body.contains('array_push('), '${context}: ${fresh_body}'
		assert !fresh_body.contains('string__clone('), '${context}: ${fresh_body}'
	}
}
