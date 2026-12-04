// vtest vflags: -w
import os
import json2

// Questions of the mini-VLS protocol about code that is still being written and
// does not parse as it is: `s.` with nothing after the dot, `f(` left open. The
// compiler answers them from the file completed where it is incomplete.
const vexe = @VEXE
const vls_dir = os.join_path(os.real_path(@VMODROOT), 'vlib', 'v', 'tests', 'vls')
const text_file = os.join_path(vls_dir, 'sample_text.vv')
const goto_file = os.join_path(vls_dir, 'goto_def_test_data.vv')
const mod1_file = os.join_path(vls_dir, 'sample_mod1', 'sample.v')

struct Detail {
	kind  int
	label string
}

struct Details {
	details []Detail
}

struct Signature {
	label string
}

struct SignatureHelp {
	signatures []Signature
}

fn ask(file string, questions []string) map[string]string {
	queries := questions.map('${file}:${it}').join('\t')
	result := os.exec([vexe, '-w', '-check', '-nocolor', '-vls-mode', '-line-info', queries, file])
	assert result.exit_code == 0, result.output
	lines := result.output.split_into_lines()
	assert lines.len == questions.len, result.output
	mut answers := map[string]string{}
	for i, question in questions {
		prefix := '${i}\t'
		assert lines[i].starts_with(prefix), result.output
		answers[question] = lines[i][prefix.len..].trim_space()
	}
	return answers
}

fn labels(answer string) []string {
	return (json2.decode[Details](answer) or { panic('${err}: ${answer}') }).details.map(it.label)
}

fn test_answers_in_incomplete_code() ! {
	answers := ask(text_file, ['19:3', '20:13', '26:28', '27:9', '28:9', '22:3', '23:3', '25:fn^26',
		'30:gd^10', '34:gd^13', '31:hv^12'])
	// `s.` and `sample_mod2.`: functions, types and consts, the types that the
	// file names first.
	mod1 := ['public_fn1', 'PublicStruct1', 'PublicAlias1_1', 'PublicAlias1_2', 'PublicEnum1',
		'PublicInterface1', 'public_const1']
	assert labels(answers['19:3']!) == mod1
	assert labels(answers['20:13']!) == ['public_fn2', 'PublicStruct2', 'PublicEnum2',
		'PublicInterface2', 'PublicAlias2', 'public_const2']
	// In the arguments of a call that is left open.
	assert labels(answers['26:28']!) == mod1
	// `strings.` names no module that the file imports.
	assert answers['27:9']! == ''
	assert answers['28:9']! == ''

	// `k.`, whose member the next line names.
	assert labels(answers['22:3']!) == ['a', 'add', 'b']
	// `s.` there is a field of `k`, which has none named `s`.
	assert answers['23:3']! == ''

	answer := answers['25:fn^26']!
	help := json2.decode[SignatureHelp](answer) or { panic('${err}: ${answer}') }
	assert help.signatures.map(it.label) == ['all_before_last(sub string) string']

	// The checker checks no more of `main` after its first error: a call of a
	// module's function has a definition still.
	assert answers['30:gd^10']! == '${mod1_file}:50:7'
	assert answers['34:gd^13']! == '${mod1_file}:19:10'
	assert answers['31:hv^12']! == '{"contents":{"kind":"markdown","value":"```v\\nstruct PublicStruct1\\n```"}}'
}

fn test_a_value_of_an_imported_enum_has_a_definition() ! {
	answers := ask(goto_file, ['129:gd^29', '129:gd^20'])
	// `a` of `s.PublicEnum1.a`, with `s` the alias of the module.
	assert answers['129:gd^29']! == '${mod1_file}:25:1'
	// The enum's own name stands for the enum.
	assert answers['129:gd^20']! == '${mod1_file}:23:9'
}
