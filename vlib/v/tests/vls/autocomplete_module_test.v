// vtest vflags: -w
import os
import json2

const vroot = os.real_path(@VMODROOT)
const text_file = os.join_path(vroot, 'vlib', 'v', 'tests', 'vls', 'sample_text.vv')
const mod1_text_file = os.join_path(vroot, 'vlib', 'v', 'tests', 'vls', 'sample_mod1', 'sample.v')

const autocomplete_info_for_mod_sample_mod1 = '{"details": [
{"kind":3,"label":"public_fn1","detail":"string","declaration":"fn public_fn1(val int) string","documentation":""},
{"kind":22,"label":"PublicStruct1","detail":"","declaration":"","documentation":""},
{"kind":7,"label":"PublicAlias1_1","detail":"","declaration":"","documentation":""},
{"kind":7,"label":"PublicAlias1_2","detail":"","declaration":"","documentation":""},
{"kind":13,"label":"PublicEnum1","detail":"","declaration":"","documentation":""},
{"kind":8,"label":"PublicInterface1","detail":"","declaration":"","documentation":""},
{"kind":21,"label":"public_const1","detail":"","declaration":"","documentation":""}
]}'

const autocomplete_info_for_mod_sample_mod2 = '{"details": [
{"kind":3,"label":"public_fn2","detail":"string","declaration":"fn public_fn2(val int) string","documentation":""},
{"kind":22,"label":"PublicStruct2","detail":"","declaration":"","documentation":""},
{"kind":13,"label":"PublicEnum2","detail":"","declaration":"","documentation":""},
{"kind":8,"label":"PublicInterface2","detail":"","declaration":"","documentation":""},
{"kind":7,"label":"PublicAlias2","detail":"","declaration":"","documentation":""},
{"kind":21,"label":"public_const2","detail":"","declaration":"","documentation":""}
]}'

// The members of a value come by their labels.
const autocomplete_info_for_mod_struct = '{"details": [
{"kind":5,"label":"a","detail":"int","declaration":"","documentation":""},
{"kind":2,"label":"add","detail":"void","declaration":"","documentation":""},
{"kind":5,"label":"b","detail":"string","declaration":"","documentation":""}
]}'

const hover_info_for_public_fn1 = '{"contents":{"kind":"markdown","value":"```v\\nfn public_fn1(val int) string\\n```"}}'

const hover_info_for_public_struct1 = '{"contents":{"kind":"markdown","value":"```v\\nstruct PublicStruct1\\n```"}}'

const fn_signature_info_for_all_before_last = '{
"signatures":[{
	"label":"all_before_last(sub string) string",
	"parameters":[{
		"label":"sub string"
	}]
}],
"activeSignature":0,
"activeParameter":0
}
'

enum Method {
	definition
	completion
	signature_help
	hover
}

struct TestData {
	method   Method
	question string
	output   string
}

// A completion and a signature help are compared as JSON, whatever their layout;
// the other answers as text. A check of the whole file reports its diagnostics
// as JSON, one object per line (see check_incomplete_file_diagnostics).
const test_data = [
	TestData{
		method:   .completion
		question: '19:3'
		output:   autocomplete_info_for_mod_sample_mod1
	},
	TestData{
		method:   .completion
		question: '20:13'
		output:   autocomplete_info_for_mod_sample_mod2
	},
	TestData{
		method:   .completion
		question: '22:3'
		output:   autocomplete_info_for_mod_struct
	},
	TestData{
		method:   .completion
		question: '23:3'
		output:   ''
	},
	// An unfinished call still offers completions and signature help.
	TestData{
		method:   .completion
		question: '26:28'
		output:   autocomplete_info_for_mod_sample_mod1
	},
	TestData{
		method:   .signature_help
		question: '25:fn^26'
		output:   fn_signature_info_for_all_before_last
	},
	TestData{
		method:   .completion
		question: '27:9'
		output:   ''
	},
	TestData{
		method:   .completion
		question: '28:9'
		output:   ''
	},
	// Module declarations remain available beyond the incomplete calls.
	TestData{
		method:   .hover
		question: '30:hv^10'
		output:   hover_info_for_public_fn1
	},
	TestData{
		method:   .hover
		question: '31:hv^12'
		output:   hover_info_for_public_struct1
	},
	TestData{
		method:   .definition
		question: '30:gd^10'
		output:   '${mod1_text_file}:50:7'
	},
	TestData{
		method:   .definition
		question: '31:gd^12'
		output:   '${mod1_text_file}:8:11'
	},
	TestData{
		method:   .definition
		question: '32:gd^11'
		output:   '${mod1_text_file}:41:9'
	},
	TestData{
		method:   .definition
		question: '33:gd^15'
		output:   '${mod1_text_file}:44:9'
	},
	TestData{
		method:   .definition
		question: '34:gd^13'
		output:   '${mod1_text_file}:19:10'
	},
	TestData{
		method:   .definition
		question: '39:gd^13'
		output:   '${mod1_text_file}:50:7'
	},
]

// JsonDiagnostic is a diagnostic as `-json-errors` prints it.
struct JsonDiagnostic {
	file     string
	line     int
	col      int
	end_line int
	end_col  int
	severity string
	message  string
}

// copy from `vls`
struct Detail {
	kind               int    // The type of item (e.g., Method, Function, Field)
	label              string // The name of the completion item
	detail             string // Additional info like the function signature or return type
	declaration        string // The full declaration of a function
	documentation      string // The documentation for the item
	insert_text        ?string @[json: 'insertText']
	insert_text_format ?int    @[json: 'insertTextFormat'] // 1 for PlainText, 2 for Snippet
}

struct JsonVarAC {
	details []Detail
}

struct SignatureHelp {
	signatures       []SignatureInformation
	active_signature int @[json: 'activeSignature']
	active_parameter int @[json: 'activeParameter']
}

struct SignatureInformation {
	label      string
	parameters []ParameterInformation
}

struct ParameterInformation {
	label string
}

fn check_vls_fixture(args []string) os.Result {
	mut command := [@VEXE]
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job == 'sanitize-memory-clang' || asan_glibc {
			command << '-glibc'
		}
	}
	command << args
	return os.exec(command)
}

fn test_main() ! {
	queries := test_data.map('${text_file}:${it.question}').join('\t')
	result := check_vls_fixture(['-w', '-check', '-json-errors', '-nocolor', '-vls-mode', '-line-info',
		queries, text_file])
	assert result.exit_code == 0, result.output
	answers := result.output.split_into_lines()
	assert answers.len == test_data.len, result.output
	for i, t in test_data {
		prefix := '${i}\t'
		assert answers[i].starts_with(prefix), result.output
		answer := answers[i][prefix.len..]
		assert same_answer(t, answer), '${t.method} at ${t.question}\nExpected: ${t.output}\nReceived: ${answer}'
		if t.output == '' {
			continue
		}
		match t.method {
			.definition { check_valid_goto_definition(answer)! }
			.completion { check_valid_auto_completion(answer)! }
			.signature_help { check_valid_fn_signature(answer)! }
			.hover { check_valid_hover(answer)! }
		}
	}
}

fn test_incomplete_file_diagnostics() ! {
	result := check_vls_fixture(['-w', '-vls-mode', '-check', '-json-errors', text_file])
	assert result.exit_code > 0, result.output
	check_incomplete_file_diagnostics(result.output)!
}

fn check_valid_goto_definition(message string) ! {
	// `/home/path/aaa.v:19:10`
	fields := message.split(':')
	if fields.len >= 3 {
		path := fields[..fields.len - 2].join(':')
		line_nr := fields[fields.len - 2].int()
		col := fields[fields.len - 1].int()
		if line_nr <= 0 {
			return error('goto_definition: line_nr should > 0: ${line_nr}')
		}
		if col <= 0 {
			return error('goto_definition: col should > 0: ${col}')
		}
		if path.len == 0 {
			return error('goto_definition: file.len should > 0: ${path}')
		}
	} else {
		return error('goto_definition: goto_definition format error')
	}
}

fn check_valid_auto_completion(message string) ! {
	// {"kind":5,"label":"a","detail":"int","documentation":""},
	result := json2.decode[JsonVarAC](message) or { return error('completion: fail to json decode') }
	for detail in result.details {
		if detail.kind <= 0 || detail.kind > 25 {
			return error('completion: kind should in 1-25 : ${detail.kind}')
		}
	}
}

// same_answer reports whether `found` is the answer that `t` expects: the same
// JSON for a completion and a signature help, else the same text.
fn same_answer(t TestData, found string) bool {
	expected := t.output.trim_space()
	got := found.trim_space()
	if expected == '' || t.method !in [.completion, .signature_help] {
		return expected == got
	}
	if t.method == .completion {
		want := json2.decode[JsonVarAC](expected) or { return false }
		have := json2.decode[JsonVarAC](got) or { return false }
		return want.details.map(detail_text(it)) == have.details.map(detail_text(it))
	}
	want := json2.decode[SignatureHelp](expected) or { return false }
	have := json2.decode[SignatureHelp](got) or { return false }
	return signature_help_text(want) == signature_help_text(have)
}

fn detail_text(d Detail) string {
	return '${d.kind} ${d.label} `${d.detail}` `${d.declaration}` `${d.documentation}`'
}

fn signature_help_text(h SignatureHelp) string {
	mut parts := ['${h.active_signature} ${h.active_parameter}']
	for signature in h.signatures {
		mut params := []string{}
		for param in signature.parameters {
			params << param.label
		}
		parts << '${signature.label}: ${params.join(', ')}'
	}
	return parts.join('; ')
}

// check_incomplete_file_diagnostics checks what `-json-errors` reports for
// `sample_text.vv`, whose code is being written: a JSON object for each
// diagnostic of the file, on a line of its own, the first of them the parse
// error at the `}` that ends `main`, before which the calls of lines 25 and 26
// are not closed.
fn check_incomplete_file_diagnostics(output string) ! {
	mut diagnostics := []JsonDiagnostic{}
	for line in output.split_into_lines() {
		if line.trim_space() == '' {
			continue
		}
		diagnostics << json2.decode[JsonDiagnostic](line) or {
			return error('json_errors: not a JSON diagnostic: ${line}')
		}
	}
	if diagnostics.len == 0 {
		return error('json_errors: no diagnostic')
	}
	for d in diagnostics {
		if !os.to_slash(d.file).ends_with('vlib/v/tests/vls/sample_text.vv') {
			return error('json_errors: a diagnostic of another file: ${d.file}')
		}
		if d.line <= 0 || d.col <= 0 || d.end_line < d.line {
			return error('json_errors: wrong position ${d.line}:${d.col}-${d.end_line}:${d.end_col}')
		}
		if d.severity !in ['error', 'warning', 'notice'] || d.message.len == 0 {
			return error('json_errors: wrong severity or message: ${d}')
		}
	}
	first := diagnostics[0]
	if first.severity != 'error' || first.line != 35 || first.col != 1
		|| !first.message.contains('unexpected token') {
		return error('json_errors: the first diagnostic is not the parse error at 35:1: ${first}')
	}
}

struct HoverContents {
	kind  string
	value string
}

struct HoverResult {
	contents HoverContents
}

fn check_valid_hover(message string) ! {
	result := json2.decode[HoverResult](message) or {
		return error('hover: fail to json decode: ${err}')
	}
	if result.contents.kind != 'markdown' {
		return error('hover: contents.kind should be "markdown": ${result.contents.kind}')
	}
	if result.contents.value.len == 0 {
		return error('hover: contents.value should not be empty')
	}
}

fn check_valid_fn_signature(message string) ! {
	result := json2.decode[SignatureHelp](message) or {
		return error('fn_signature: fail to json decode')
	}
	if result.signatures.len != 1 {
		return error('fn_signature: signatures.len != 1')
	}
	if result.signatures[0].label.len == 0 {
		return error('fn_signature: label.len == 0')
	}
}
