import os
import time

fn compile_variant_review(input string, binary string, check_only bool) os.Result {
	mut args := [@VEXE]
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job in ['sanitize-memory-clang', 'sanitize-address-clang-without-gc'] && !check_only {
			args << ['-gc', 'none']
		}
		if job == 'sanitize-memory-clang' || asan_glibc {
			// Keep the inferred define order to share the module cache.
			args << '-glibc'
		}
	}
	args << if check_only { ['-no-builtin', '-check', input] } else { ['-o', binary, input] }
	return os.exec(args)
}

fn run_variant_review_case(name string, source string, check_only bool) {
	check_variant_review_case(name, source, check_only, '')
}

fn check_variant_review_case(name string, source string, check_only bool, expected_error string) string {
	root := os.join_path(os.vtmp_dir(), 'variant_review_${name}_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	binary := os.join_path(root, 'main')
	os.write_file(path, source) or { panic(err) }
	compiled := compile_variant_review(path, binary, check_only)
	if expected_error != '' {
		assert compiled.exit_code != 0, compiled.output
		assert compiled.output.contains(expected_error), compiled.output
		return compiled.output
	}
	assert compiled.exit_code == 0, compiled.output
	if check_only {
		return compiled.output
	}
	result := os.exec([binary])
	assert result.exit_code == 0, result.output
	return result.output
}

struct VariantReviewCase {
	name       string
	source     string
	check_only bool
}

// run_variant_review_cases builds the cases as modules of one program: one build runs every
// case that runs, and one `-check` covers the check-only cases.
fn run_variant_review_cases(name string, cases []VariantReviewCase) {
	for check_only in [false, true] {
		selected := cases.filter(it.check_only == check_only)
		if selected.len == 0 {
			continue
		}
		root := os.join_path(os.vtmp_dir(), 'variant_review_${name}_${check_only}_${os.getpid()}_${time.now().unix_nano()}')
		os.mkdir_all(root) or { panic(err) }
		defer { os.rmdir_all(root) or {} }
		mut imports := []string{cap: selected.len}
		mut calls := []string{cap: selected.len}
		for case in selected {
			module_name := 'case_${case.name}'
			assert case.source.contains('fn main() {'), case.name
			os.mkdir_all(os.join_path(root, module_name)) or { panic(err) }
			os.write_file(os.join_path(root, module_name, '${module_name}.v'), 'module ${module_name}\n' +
				case.source.replace_once('fn main() {', 'pub fn exercise() {')) or { panic(err) }
			imports << 'import ${module_name}'
			calls << '\t${module_name}.exercise()'
		}
		os.write_file(os.join_path(root, 'main.v'), '${imports.join('\n')}\n\nfn main() {\n${calls.join('\n')}\n}\n') or {
			panic(err)
		}
		binary := os.join_path(root, 'main')
		compiled := compile_variant_review(root, binary, check_only)
		assert compiled.exit_code == 0, compiled.output
		if !check_only {
			result := os.exec([binary])
			assert result.exit_code == 0, result.output
		}
	}
}

const rejected_return_marker = '/* rejected return */'

struct VariantReturnRejection {
	source  string
	message string
}

fn check_variant_return_rejections(name string, rejections []VariantReturnRejection) {
	// Keep the rejected returns in the main module, each with its own source line.
	// Both sets of option cases use the same sum type.
	mut lines := ['type Choice = ?int | string']
	mut calls := []string{}
	mut expected := map[int]string{}
	for i, rejection in rejections {
		entry := 'check_return_${i}'
		snippet := rejection.source.trim_space().replace_each([
			'type Choice = ?int | string\n',
			'',
			'extract(',
			'extract_${i}(',
			'fn main()',
			'fn ${entry}()',
		])
		assert snippet.contains(rejected_return_marker), snippet
		snippet_lines := snippet.split_into_lines()
		for j, line in snippet_lines {
			if line.contains(rejected_return_marker) {
				expected[lines.len + j + 1] = rejection.message
			}
		}
		lines << snippet_lines
		calls << '\t${entry}()'
	}
	lines << 'fn main() {'
	lines << calls
	lines << '}'
	output := check_variant_review_case(name, lines.join('\n') + '\n', true, rejections[0].message)
	diagnostics := output.split_into_lines().filter(it.contains('error: '))
	for line, message in expected {
		assert diagnostics.any(it.contains('main.v:${line}:') && it.contains(message)), output
	}
}

fn test_variant_preflight_guards_and_payloads() {
	// Outside `main`, `value is variant` names the module's spelling of the loop variable.
	mut cases := [
		VariantReviewCase{'module_guard', r'
type Choice = int | string
fn extract(value Choice) int {
	$for variant in Choice.variants {
		if value is variant {
			$if variant.typ is int {
				return value
			} $else {
				return value.len
			}
		}
	}
	return -1
}
fn main() {
	assert extract(Choice(42)) == 42
	assert extract(Choice("text")) == 4
}', false},
	]
	mut rejections := []VariantReturnRejection{}
	add_variant_option_guard_fallthrough_cases(mut cases, mut rejections)
	add_variant_reflected_fallthrough_cases(mut cases, mut rejections)
	add_variant_option_layer_cases(mut cases, mut rejections)
	rejections << [
		VariantReturnRejection{
			source:  interface_refinement_source.replace('Choice', 'InterfaceChoice').replace('return value.x',
				'return value.missing ${rejected_return_marker}')
			message: 'type `Record` has no field named `missing`'
		},
		VariantReturnRejection{
			source:  option_guard_source.replace('println(variant.typ)', '_ = variant.typ').replace('return payload\n', 'return payload.len ${rejected_return_marker}\n')
			message: '`int` has no property `len`'
		},
	]
	check_variant_return_rejections('variant_return_rejections', rejections)
	cases << [
		VariantReviewCase{'concrete_payloads', concrete_variant_payload_source, false},
		VariantReviewCase{'optional_payloads', optional_variant_payload_source, false},
		VariantReviewCase{'option_guard', option_guard_source, false},
		VariantReviewCase{'metadata_assignment_after_none_guard', metadata_assignment_after_none_guard_source, false},
		VariantReviewCase{'threads', threads_variant_source, false},
	]
	run_variant_review_cases('variant_guards_and_payloads', cases)
}

const concrete_variant_payload_source = r'
type Choice = int | string

type Alias = Choice
fn payload_name[T](_ T) string { return typeof(T).name }
fn names[T](a T, b T, enabled bool) string {
	$for variant in T.variants {
		if a is variant {
			if b is variant && enabled {
				return payload_name(a) + ":" + payload_name(b)
			}
		}
	}
	return "disabled"
}
fn check_nested_guards() {
	assert names(Alias(42), Alias(1), true) == "int:int"
	assert names(Alias("a"), Alias("b"), true) == "string:string"
	assert names(Alias(42), Alias("b"), true) == "disabled"
	assert names(Alias(42), Alias(1), false) == "disabled"
}

fn replace(mut value Choice) {
	$for variant in Choice.variants {
		if mut value is variant {
			value = Choice("next")
			return
		}
	}
}
fn check_mutable_storage() {
	mut value := Choice(42)
	replace(mut value)
	assert value == Choice("next")
	replace(mut value)
	assert value == Choice("next")
}

fn describe(value Choice) string {
	$for variant in Choice.variants {
		if value is variant {
			items := [value]
			snapshot := items.clone()
			assert snapshot.len == 1
			assert snapshot[0] == value
			return typeof(snapshot).name
		}
	}
	return "missing"
}
fn check_array_types() {
	assert describe(Choice(42)) == "[]int"
	assert describe(Choice("hello")) == "[]string"
}

fn extract_by_numeric_id(value Choice) int {
	$for variant in Choice.variants {
		if value is variant {
			$if variant.typ == 8 && 8 == variant.typ && variant.typ <= 8 {
				return value
			} $else {
				return value.len
			}
		}
	}
	return -1
}
fn check_numeric_type_ids() {
	assert extract_by_numeric_id(Choice(42)) == 42
	assert extract_by_numeric_id(Choice("hello")) == 5
}

struct Record { marker int }
fn extract_by_field_metadata(value Choice) int {
	$for field in Record.fields {
		$for variant in Choice.variants {
			if value is variant {
				$if variant.typ is int && field.name == "marker" {
					return value
				} $else {
					return value.len
				}
			}
		}
	}
	return -1
}
fn check_outer_field_metadata() {
	assert extract_by_field_metadata(Choice(42)) == 42
	assert extract_by_field_metadata(Choice("hello")) == 5
}

fn extract_by_local_metadata(value Choice) int {
	$for variant in Choice.variants {
		type_id := variant.typ
		if value is variant {
			$if variant.typ is int && type_id == 8 {
				return value
			} $else {
				return value.len
			}
		}
	}
	return -1
}
fn check_local_metadata() {
	assert extract_by_local_metadata(Choice(42)) == 42
	assert extract_by_local_metadata(Choice("hello")) == 5
}

fn main() {
	check_nested_guards()
	check_mutable_storage()
	check_array_types()
	check_numeric_type_ids()
	check_outer_field_metadata()
	check_local_metadata()
}'

const threads_variant_source = r'
type Choice = int | string
fn worker() {}
fn extract(value Choice) int {
	$for variant in Choice.variants {
		if value is variant {
			$if variant.typ is int && threads {
				return value
			} $else {
				return value.len
			}
		}
	}
	return -1
}
fn main() {
	job := spawn worker()
	job.wait()
	assert extract(Choice(42)) == 42
	assert extract(Choice("hello")) == 5
}'

fn test_variant_preflight_without_threads() {
	// The absence of threads is a property of the entire program.
	source := threads_variant_source.replace('&& threads', '&& !threads').replace('job := spawn worker()\n\tjob.wait()', 'worker()')
	run_variant_review_case('no_threads', source, false)
}

const optional_variant_payload_source = r'
type Choice = ?string | int
fn text(value Choice) string {
	$for variant in Choice.variants {
		if value is variant {
			$if variant.typ is ?string {
				if value != none { return value }
				return "none"
			}
		}
	}
	return "other"
}
fn booleans(first ?bool, second ?bool) bool {
	if first != none {
		local := first
		if second != none { return local && !second }
		return local
	}
	return false
}
fn extract(value Choice) int {
	$for variant in Choice.variants {
		if value is variant {
			$if variant.typ == 21 {
				if value != none { return value.len }
				return 0
			} $else {
				return value
			}
		}
	}
	return -1
}
fn main() {
	assert text(Choice(?string("payload"))) == "payload"
	assert text(Choice(?string(none))) == "none"
	assert text(Choice(42)) == "other"
	assert booleans(true, false)
	assert !booleans(false, true)
	assert booleans(true, none)
	assert extract(Choice(?string("hello"))) == 5
	assert extract(Choice(?string(none))) == 0
	assert extract(Choice(42)) == 42
}'

const interface_refinement_source = r'
interface Named { name string }
struct Record {
	name string
	x int
}
type Choice = Named | int
fn extract(value Choice) int {
	$for variant in Choice.variants {
		if value is variant {
			$if variant.typ is Named {
				match value {
					Record {
						_ = variant.typ
						return value.x
					}
					else {}
				}
			}
		}
	}
	return -1
}
fn main() {
	_ = extract(Choice(Named(Record{"record", 42})))
}'

fn interface_and_local_refinement_source() string {
	guard := r'
fn extract_guard(value Choice) int {
	$for variant in Choice.variants {
		if value is variant {
			$if variant.typ is Named {
				if value is Record { return value.x }
			}
		}
	}
	return -1
}
'
	local_return := r'
fn visit_after_return(value LocalChoice) {
	$for variant in LocalChoice.variants {
		_ = variant.typ
		if value !is int { return }
		mut local := value
		local = LocalChoice("text")
		assert local is string
	}
}
'
	local_assert := local_return.replace_once('fn visit_after_return(', 'fn visit_after_assert(').replace_once('if value !is int { return }',
		'assert value is int')
	controls := guard + 'type LocalChoice = int | string\n' + local_return + local_assert + r'
fn main() {
	assert extract_guard(Choice(Named(Record{"record", 42}))) == 42
	assert extract_guard(Choice(1)) == -1
	visit_after_return(LocalChoice(42))
	visit_after_assert(LocalChoice(42))'
	return interface_refinement_source.replace_once('fn main() {', controls)
}

const option_guard_source = r'
type Choice = ?int | string
fn extract(value Choice) int {
	$for variant in Choice.variants {
		if value is variant {
			$if variant.typ is ?int {
				if payload := value {
					return payload
				} else {
					return 0
				}
			} $else {
				return value.len
			}
		}
	}
	return -1
}
fn bump(value Choice) int {
	$for variant in Choice.variants {
		if value is variant {
			$if variant.typ is ?int {
				if mut payload := value {
					payload += 1
					println(variant.typ)
					return payload
				} else {
					println(variant.typ)
					return 0
				}
			}
		}
	}
	return -1
}
fn scoped(value Choice) int {
	$for variant in Choice.variants {
		if value is variant {
			$if variant.typ is ?int {
				if payload := value {
					assert payload == 42
					println(variant.typ)
				}
				payload := "after"
				return payload.len
			}
		}
	}
	return -1
}
fn main() {
	assert extract(Choice(?int(42))) == 42
	assert extract(Choice(?int(none))) == 0
	assert extract(Choice("hello")) == 5
	assert bump(Choice(?int(42))) == 43
	assert bump(Choice(?int(none))) == 0
	assert scoped(Choice(?int(42))) == 5
	assert scoped(Choice(?int(none))) == 5
}'

fn add_variant_option_guard_fallthrough_cases(mut cases []VariantReviewCase, mut rejections []VariantReturnRejection) {
	source := r'
type Choice = ?int | string
fn extract(value Choice) int {
	$for variant in Choice.variants {
		if value is variant {
			$if variant.typ is ?int {
				if value == none { return 0 }
				return value
			} $else {
				return value.len
			}
		}
	}
	return -1
}
fn main() {
	assert extract(Choice(?int(42))) == 42
	assert extract(Choice(?int(none))) == 0
	assert extract(Choice("text")) == 4
}'
	cases << VariantReviewCase{'none_guard_fallthrough', source, false}
	enclosed := source.replace('fn extract', 'fn enabled() bool { return true }\nfn extract').replace('return value\n', 'if enabled() { return value }; return 0\n')
	cases << VariantReviewCase{'none_guard_unrelated_if', enclosed, false}
	cases << VariantReviewCase{'none_guard_unrelated_assert', enclosed.replace('if enabled() { return value }', 'assert enabled(); return value'), false}
	cases << VariantReviewCase{'none_guard_unrelated_loop', enclosed.replace('if enabled() { return value }', 'for enabled() { return value }'), false}
	scalar_match := source.replace('return value\n', 'match value { 42 { return value } else { return value } }\n')
	cases << VariantReviewCase{'none_guard_scalar_match', scalar_match, false}
	with_other := source.replace('type Choice = ?int | string', 'type Choice = ?int | string\ntype Other = int | string')
	restored_loop := with_other.replace('return value\n', 'other_value := Other("done")\nfor other_value is int { assert value is ?int; break }\nreturn value\n')
	cases << VariantReviewCase{'none_guard_loop_restores_refinements', restored_loop, true}
	aliased_loop := restored_loop.replace('for other_value is int {', 'for narrow := other_value is int; narrow; narrow = false {')
	cases << VariantReviewCase{'none_guard_aliased_loop_restores_refinements', aliased_loop, true}
	restored_if := with_other.replace('return value\n', 'other_value := Other("done")\nif other_value is int { assert value is ?int }\nreturn value\n')
	cases << VariantReviewCase{'none_guard_if_restores_refinements', restored_if, true}
	rejections << VariantReturnRejection{
		source:  source.replace_once('return value\n', 'return value.len ${rejected_return_marker}\n')
		message: '`int` has no property `len`'
	}
	scoped := source.all_before('fn main()').replace('fn extract(value Choice) int', 'fn extract(value Choice, enabled bool) int').replace('if value == none { return 0 }', 'if enabled {\n\t\t\t\t\tif value == none { return 0 }\n\t\t\t\t\t_ = variant.typ\n\t\t\t\t}') + 'fn main() { _ = extract(Choice(?int(none)), false) }'
	rejections << VariantReturnRejection{
		source:  scoped.replace_once('return value\n',
			'return value ${rejected_return_marker}\n')
		message: '`?int` as type `int`'
	}
}

fn add_variant_reflected_fallthrough_cases(mut cases []VariantReviewCase, mut rejections []VariantReturnRejection) {
	deferred := r'
type Choice = int | string
fn consume(value Choice) { assert value is int || value is string }
fn visit(value Choice) {
	$for variant in Choice.variants {
		if value !is variant { return }
		_ = variant.typ
		consume(value)
	}
}
fn main() {
	visit(Choice(42))
	visit(Choice("text"))
}'
	cases << VariantReviewCase{'deferred_reflected_fallthrough', deferred, false}
	cases << VariantReviewCase{'deferred_reflected_assert', deferred.replace('consume(value)\n', 'assert value is variant\n\t\tconsume(value)\n'), false}
	cases << VariantReviewCase{'outer_reflected_fallthrough', r'
type Choice = int | string
type Other = bool | int
fn consume(value Choice) { assert value is int || value is string }
fn visit(value Choice) {
	$for outer in Choice.variants {
		$for inner in Other.variants {
			if value !is outer { return }
			_ = outer.typ
			_ = inner.typ
			consume(value)
		}
	}
}
fn main() {
	visit(Choice(42))
	visit(Choice("text"))
}', false}
	source := r'
type Choice = int | string
fn extract(value Choice) int {
	$for variant in Choice.variants {
		if value is variant {
			if value !is variant { return 0 }
			$if variant.typ is int { return value } $else { return value.len }
		}
	}
	return -1
}
fn main() {
	assert extract(Choice(42)) == 42
	assert extract(Choice("text")) == 4
}'
	cases << VariantReviewCase{'concrete_reflected_fallthrough', source, false}
	cases << VariantReviewCase{'concrete_reflected_assert', source.replace('if value !is variant { return 0 }', 'assert value is variant'), false}
	rejections << VariantReturnRejection{
		source:  source.replace('Choice', 'ReflectedChoice').replace_once('return value }',
			'return value.len ${rejected_return_marker} }')
		message: '`int` has no property `len`'
	}
}

const metadata_assignment_after_none_guard_source = r'
type Choice = int | string
fn extract() int {
	mut x := ?int(42)
	$for variant in Choice.variants {
		if x == none { return 0 }
		x = ?int(variant.typ)
		if payload := x { return payload }
	}
	return -1
}
fn main() { assert extract() == 8 }'

fn add_variant_guard_option_cases(mut cases []VariantReviewCase) string {
	source := r'
type Choice = ?int | string
fn extract(value ?Choice) int {
	if value == none { return 0 }
	$for variant in Choice.variants {
		if value is variant {
			$if variant.typ is ?int { return value or { 0 } } $else { return value.len }
		}
	}
	return -1
}
fn main() {
	assert extract(?Choice(none)) == 0
	assert extract(?Choice(Choice(?int(none)))) == 0
	assert extract(?Choice(Choice(?int(42)))) == 42
	assert extract(?Choice(Choice("text"))) == 4
}'
	// The base compiler also has native codegen failures for this nested option shape.
	compound := source.replace('fn extract', 'fn enabled() bool { return true }\nfn extract').replace('if value is variant {', 'if value is variant && enabled() {')
	matched := source.replace('if value is variant {\n\t\t\t$if variant.typ is ?int { return value or { 0 } } $else { return value.len }\n\t\t}', '_ = variant.typ\n\t\tmatch value {\n\t\t\t?int { return value or { 0 } }\n\t\t\tstring { return value.len }\n\t\t}')
	cases << [
		VariantReviewCase{'outer_option_layer', source, true},
		VariantReviewCase{'outer_option_compound_layer', compound, true},
		VariantReviewCase{'outer_option_match_layer', matched, true},
	]
	for name, guarded in {
		'if':    source
		'match': matched
	} {
		inner := guarded.replace('return value or { 0 }', 'if value == none { return 0 }; return value')
		cases << VariantReviewCase{'inner_option_guard_${name}', inner, true}
	}
	return source
}

fn add_variant_loop_option_cases(mut cases []VariantReviewCase) string {
	source := r'
type Choice = ?int | string
fn extract(value ?Choice) int {
	if value == none { return 0 }
	$for variant in Choice.variants {
		_ = variant.typ
		for value is ?int {
			return value or { 0 }
		}
	}
	return -1
}
fn main() {
	assert extract(?Choice(none)) == 0
	assert extract(?Choice(Choice(?int(none)))) == 0
	assert extract(?Choice(Choice(?int(42)))) == 42
}'
	// The nested option shape has the same baseline native codegen limitation as above.
	compound := source.replace('fn extract', 'fn enabled() bool { return true }\nfn extract').replace('for value is ?int {', 'for (value is ?int) && enabled() {')
	alias := source.replace('for value is ?int {', 'only_int := value is ?int\n\t\tfor only_int {')
	header := source.replace('fn extract', 'fn consume_outer(value Choice) int { _ = value; return 1 }\nfn extract').replace('for value is ?int {', 'for i := consume_outer(value); value is ?int && i < 2; i += consume_outer(value) {')
	inner := source.replace('return value or { 0 }', 'if value == none { return 0 }; return value')
	cases << [
		VariantReviewCase{'outer_option_loop_layer', source, true},
		VariantReviewCase{'outer_option_compound_loop_layer', compound, true},
		VariantReviewCase{'outer_option_alias_loop_layer', alias, true},
		VariantReviewCase{'outer_option_loop_header_scope', header, true},
		VariantReviewCase{'inner_option_loop_guard', inner, true},
	]
	return source
}

fn add_variant_post_refinement_option_cases(mut cases []VariantReviewCase) string {
	source := r'
type Choice = ?int | string
fn extract(value ?Choice) int {
	if value == none { return 0 }
	$for variant in Choice.variants {
		_ = variant.typ
		for _ in 0 .. 1 {
			assert value is ?int
			return value or { 0 }
		}
	}
	return -1
}
fn main() {
	assert extract(?Choice(Choice(?int(none)))) == 0
	assert extract(?Choice(Choice(?int(42)))) == 42
}'
	// Check these nested options without relying on their baseline native lowering.
	cases << VariantReviewCase{'outer_option_assert_layer', source, true}
	cases << VariantReviewCase{'outer_option_for_assert_layer', source.replace('for _ in 0 .. 1 {', 'for true {'), true}
	cases << VariantReviewCase{'outer_option_preceding_loop_assert_layer', source.replace('assert value is ?int', 'for _ in 0 .. 1 { assert value is ?int }'), true}
	cases << VariantReviewCase{'outer_option_preceding_for_assert_layer', source.replace('assert value is ?int', 'for true { assert value is ?int; break }'), true}
	cases << VariantReviewCase{'outer_option_parenthesized_assert_layer', source.replace('assert value is ?int', 'assert (value is ?int)'), true}
	compound := source.replace('fn extract', 'fn enabled() bool { return true }\nfn extract').replace('assert value is ?int', 'assert enabled() && value is ?int')
	cases << VariantReviewCase{'outer_option_compound_assert_layer', compound, true}
	alias := source.replace('assert value is ?int', 'only_int := value is ?int\n\t\t\tassert only_int')
	cases << VariantReviewCase{'outer_option_alias_assert_layer', alias, true}
	cases << VariantReviewCase{'outer_option_exit_if_layer', source.replace('assert value is ?int', 'if value !is ?int { return -1 }'), true}
	cases << VariantReviewCase{'outer_option_exit_else_layer', source.replace('assert value is ?int', 'if value is ?int {} else { return -1 }'), true}
	cases << VariantReviewCase{'inner_option_post_assert_guard', source.replace('return value or { 0 }', 'if value == none { return 0 }; return value'), true}
	return source
}

fn add_variant_option_layer_cases(mut cases []VariantReviewCase, mut rejections []VariantReturnRejection) {
	sources := [
		add_variant_guard_option_cases(mut cases),
		add_variant_loop_option_cases(mut cases),
		add_variant_post_refinement_option_cases(mut cases),
	]
	// Exercise checker preflight independently of native interface-in-sum lowering.
	cases << VariantReviewCase{'interface_and_local_refinements', interface_and_local_refinement_source(), true}

	valid_return := 'return value or { 0 }'
	for source in sources {
		rejections << VariantReturnRejection{
			source:  source.replace_once(valid_return, 'return value ${rejected_return_marker}')
			message: '`?int` as type `int`'
		}
	}
}
