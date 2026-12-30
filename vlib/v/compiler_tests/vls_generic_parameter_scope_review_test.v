import os
import v.cmdexec

const scope_review_program = 'module main\n\nstruct T {\n\tvalue int\n}\n\nfn identity[T](x T) T {\n\treturn x\n}\n\n__global number T = T{}\n\nstruct Holder[T] {\n\titem T\n}\n\n__global after_struct T = T{}\n\ntype Values[T] = []T\n\n__global after_alias T = T{}\n\nfn consume(x T) T {\n\treturn x\n}\n\nfn main() {\n\tprintln(number.value)\n}\n'

fn scope_review_output(path string, query string) string {
	result := cmdexec.run(@VEXE, ['-no-memory-limit', '-enable-globals', '-check', '-vls-mode',
		'-line-info', query, path])
	assert result.exit_code == 0, result.output
	return result.output.trim_space()
}

fn scope_review_question(path string, position string, method string) string {
	return '${path}:${position.all_before(':')}:${method}^${position.all_after(':')}'
}

fn scope_review_answers(path string, questions []string) []string {
	lines := scope_review_output(path, questions.join('\t')).split_into_lines()
	assert lines.len == questions.len, lines.str()
	mut answers := []string{cap: lines.len}
	for i, line in lines {
		prefix := '${i}\t'
		assert line.starts_with(prefix), line
		answers << line[prefix.len..]
	}
	return answers
}

fn test_type_parameter_hover_and_definition_stay_in_their_declaration_scope() {
	root := os.join_path(os.vtmp_dir(), 'vls_generic_scope_review_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'scope.v')
	os.write_file(path, scope_review_program)!
	module_t := '3:7'
	declarations := {
		'11:16': module_t
		'17:22': module_t
		'21:21': module_t
		'23:13': module_t
		'7:12':  '7:12'
		'7:17':  '7:12'
		'7:20':  '7:12'
		'13:14': '13:14'
		'14:6':  '13:14'
		'19:19': '19:12'
	}
	positions := declarations.keys()
	mut questions := []string{cap: positions.len * 2}
	for position in positions {
		questions << scope_review_question(path, position, 'hv')
		questions << scope_review_question(path, position, 'gd')
	}
	answers := scope_review_answers(path, questions)
	for i, position in positions {
		declaration := declarations[position]
		hover := answers[2 * i]
		if declaration == module_t {
			assert hover.contains('struct T'), '${position}: ${hover}'
			assert !hover.contains('[T]'), '${position}: ${hover}'
		} else {
			assert hover.contains('[T]'), '${position}: ${hover}'
		}
		assert answers[2 * i + 1] == '${path}:${declaration}', position
	}
}

// receiver_scope_layouts put right before a method of `Box[T]` each kind of
// declaration that the `T` written in its receiver was taken from: its struct,
// another method, and a generic function with and without a `T` of its own.
const receiver_scope_layouts = [
	'',
	'fn (b Box[T]) first() T {\n\treturn b.value\n}\n\n',
	'fn identity[T](x T) T {\n\treturn x\n}\n\n',
	'fn helper[U](u U) U {\n\treturn u\n}\n\n',
]

const receiver_forms_program = 'module main\n\nstruct T {\n\tvalue int\n}\n\nstruct Box[T] {\n\tvalue T\n}\n\nstruct Pair[K, V] {\n\tkey   K\n\tvalue V\n}\n\nfn (p Pair[K, V]) entry() (K, V) {\n\treturn p.key, p.value\n}\n\nfn (mut b Box[T]) set(value T) {\n\tb.value = value\n}\n\nfn (b &Box[T]) peek() T {\n\treturn b.value\n}\n\nfn (b Box[T]) convert[U](f fn (T) U) Box[U] {\n\treturn Box[U]{\n\t\tvalue: f(b.value)\n\t}\n}\n\n__global after_methods T = T{}\n\nfn main() {\n\tprintln(after_methods.value)\n}\n'

// word_position is `line:column` of the `nth` type parameter `name` in the
// first line of `source` that starts with `prefix`.
fn word_position(source string, prefix string, name string, nth int) string {
	mut seen := 0
	for i, line in source.split_into_lines() {
		if !line.starts_with(prefix) {
			continue
		}
		for col, c in line {
			if c == name[0] && (col == 0 || !line[col - 1].is_alnum())
				&& (col + 1 == line.len || !line[col + 1].is_alnum()) {
				if seen == nth {
					return '${i + 1}:${col}'
				}
				seen++
			}
		}
		break
	}
	panic('no `${name}` #${nth} in the line `${prefix}`')
}

fn test_a_type_parameter_in_a_method_receiver_belongs_to_the_method() {
	root := os.join_path(os.vtmp_dir(), 'vls_receiver_scope_review_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	// Keep each Box[T] and its preceding declarations in a separate module
	// so one VLS request can query all four layouts.
	mut imports := []string{}
	mut hovers := []string{}
	mut definitions := []string{}
	mut expected := []string{}
	for i, layout in receiver_scope_layouts {
		mod := 'layout_${i}'
		dir := os.join_path(root, mod)
		os.mkdir_all(dir)!
		imports << 'import ${mod} as _'
		path := os.join_path(dir, '${mod}.v')
		source := 'module ${mod}\n\nstruct Box[T] {\n\tvalue T\n}\n\n${layout}fn (b Box[T]) get() T {\n\t_ := []T{}\n\treturn b.value\n}\n\nfn main() {\n\tprintln(Box[int]{}.get())\n}\n'
		os.write_file(path, source)!
		receiver := word_position(source, 'fn (b Box[T]) get', 'T', 0)
		positions := [receiver, word_position(source, 'fn (b Box[T]) get', 'T', 1),
			word_position(source, '\t_ := []T{}', 'T', 0)]
		for position in positions {
			hovers << scope_review_question(path, position, 'hv')
			definitions << scope_review_question(path, position, 'gd')
			expected << '${path}:${receiver}'
		}
		if layout.starts_with('fn (b Box[T]) first') {
			first := word_position(source, 'fn (b Box[T]) first', 'T', 0)
			definitions << scope_review_question(path, first, 'gd')
			expected << '${path}:${first}'
		}
	}
	entry := os.join_path(root, 'main.v')
	os.write_file(entry, 'module main\n${imports.join('\n')}\nfn main() {}\n')!
	answers := scope_review_answers(entry, [...hovers, ...definitions])
	for i, question in hovers {
		assert answers[i].contains('[T]'), '${question}: ${answers[i]}'
	}
	for i, question in definitions {
		assert answers[hovers.len + i] == expected[i], question
	}
}

struct ReceiverScopeParameter {
	prefix   string
	name     string
	declared string
	used     string
}

fn test_type_parameters_in_receivers_of_every_form_belong_to_their_method() {
	root := os.join_path(os.vtmp_dir(), 'vls_receiver_forms_review_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'forms.v')
	source := receiver_forms_program
	os.write_file(path, source)!
	mut parameters := []ReceiverScopeParameter{}
	mut questions := []string{}
	for prefix, names in {
		'fn (p Pair[K, V]) entry': ['K', 'V']
		'fn (mut b Box[T]) set':   ['T']
		'fn (b &Box[T]) peek':     ['T']
		'fn (b Box[T]) convert':   ['T']
	} {
		for name in names {
			declared := word_position(source, prefix, name, 0)
			// Its next use in the signature leads to the receiver too.
			used := word_position(source, prefix, name, 1)
			parameters << ReceiverScopeParameter{prefix, name, declared, used}
			questions << [
				scope_review_question(path, declared, 'hv'),
				scope_review_question(path, declared, 'gd'),
				scope_review_question(path, used, 'gd'),
			]
		}
	}
	// The own type parameter of the method is declared after its name.
	own := word_position(source, 'fn (b Box[T]) convert', 'U', 0)
	result := word_position(source, 'fn (b Box[T]) convert', 'U', 2)
	// A declaration after the methods still finds the module type `T`.
	after := word_position(source, '__global after_methods', 'T', 0)
	signature_count := questions.len
	questions << [
		scope_review_question(path, result, 'gd'),
		scope_review_question(path, after, 'hv'),
		scope_review_question(path, after, 'gd'),
	]
	answers := scope_review_answers(path, questions)
	for i, parameter in parameters {
		offset := 3 * i
		hover := answers[offset]
		assert hover.contains('[${parameter.name}]'), '${parameter.prefix}: ${hover}'
		assert !hover.contains('struct'), '${parameter.prefix}: ${hover}'
		assert answers[offset + 1] == '${path}:${parameter.declared}', parameter.prefix
		assert answers[offset + 2] == '${path}:${parameter.declared}', '${parameter.prefix} ${parameter.used}'
	}
	other_answers := answers[signature_count..]
	assert other_answers[0] == '${path}:${own}'
	hover := other_answers[1]
	assert hover.contains('struct T') && !hover.contains('[T]'), hover
	assert other_answers[2] == '${path}:3:7'
}
