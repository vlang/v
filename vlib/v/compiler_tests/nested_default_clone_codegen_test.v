// vtest ownership
import os
import v.cmdexec
import v.tempname

const clone_root = os.join_path(os.vtmp_dir(), 'v_nested_default_clone_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(clone_root) or {}
}

// Compile on first use so either test can run alone. Run each case in a fresh process.
fn clone_binary() !string {
	output := os.join_path(clone_root, 'clone_cases') + $if windows { '.exe' } $else { '' }
	if os.is_file(output) {
		return output
	}
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	env := {
		'VFLAGS':               ''
		'VTOOLS_CACHE_VERBOSE': ''
	}
	os.mkdir_all(clone_root)!
	source := os.join_path(clone_root, 'main.v')
	os.write_file(source, clone_source)!
	compile := cmdexec.run_in_merged_with_env(compiler, ['-ownership', '-d', 'ownership', '-nocache',
		'-no-parallel', '-o', output, source], '', env)
	assert compile.exit_code == 0, compile.output
	return output
}

fn test_nested_marker_only_iclone_uses_structural_clone() {
	output := clone_binary()!
	out := os.exec([output, 'nested'])
	assert out.exit_code == 0, out.output
	assert out.output.trim_space() == 'nested ok', out.output
	// `DropClone.drop()` frees its text and then assigns it; that assignment must not free it again.
	assert !out.output.contains('double string.free() detected'), out.output

	explicit_free := os.exec([output, 'explicit_free'])
	assert explicit_free.exit_code == 0, explicit_free.output
	assert explicit_free.output.split_into_lines() == ['|replaced|released|deferreddeferred'], explicit_free.output
}

fn test_compiler_default_clone_rebuilds_sum_payload() {
	output := clone_binary()!
	run := os.exec([output, 'sum'])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'sum ok', run.output
}

const clone_source = r"interface Drop {
mut:
	drop()
}

struct Inner implements IClone {
	text string
}

struct Outer implements IClone {
	inner Inner
}

struct DropClone implements IClone, Drop {
mut:
	text string
}

struct Token implements IClone {
mut:
	patterns []Tokens
}

struct Tokens implements IClone {
mut:
	tokens []Token
}

fn (mut value DropClone) drop() {
	unsafe { value.text.free() }
	value.text = ''
}

fn (value &DropClone) clone() DropClone {
	return DropClone{
		text: value.text.clone()
	}
}

fn (mut tokens Tokens) push(token Token) {
	tokens.tokens << token
}

fn clone_in_specialization[T](_ T, original Outer) Outer {
	return original.clone()
}

fn check_nested_clone() {
	original := Outer{
		inner: Inner{
			text: 'kept'
		}
	}
	cloned := clone_in_specialization(1, original)
	assert cloned.inner.text == 'kept'
	owned := DropClone{
		text: 'dropped safely'
	}
	owned_clone := owned.clone()
	assert owned_clone.text == 'dropped safely'
	mut recursive := Tokens{
		tokens: [Token{
			patterns: [Tokens{
				tokens: [Token{}]
			}]
		}]
	}
	recursive_clone := recursive.clone()
	recursive.tokens[0].patterns[0].push(Token{})
	assert recursive.tokens[0].patterns[0].tokens.len == 2
	assert recursive_clone.tokens[0].patterns[0].tokens.len == 1
	mut appended := Tokens{}
	appended.push(recursive.tokens[0].clone())
	recursive.tokens[0].patterns[0].push(Token{})
	assert recursive.tokens[0].patterns[0].tokens.len == 3
	assert appended.tokens[0].patterns[0].tokens.len == 2
	println('nested ok')
}

// After an explicit `free()`, reassigning a string or leaving its scope must not free it again.
struct Holder {
mut:
	text string
}

fn release(mut holder Holder) {
	unsafe { holder.text.free() }
	holder.text = 'released'
}

fn check_explicit_free() {
	mut local := 'local'.repeat(2)
	unsafe { local.free() }
	local = ''
	mut holder := Holder{
		text: 'field'.repeat(2)
	}
	unsafe { holder.text.free() }
	holder.text = 'replaced'
	mut param := Holder{
		text: 'param'.repeat(2)
	}
	release(mut param)
	mut deferred := 'deferred'.repeat(2)
	defer {
		unsafe { deferred.free() }
	}
	println('${local}|${holder.text}|${param.text}|${deferred}')
}

struct Payload implements IClone {
mut:
	values []string
}

struct Empty implements IClone {}

type Choice = Empty | Payload

struct Owner implements IClone {
mut:
	choice Choice
}

struct OptionalOwner implements IClone {
mut:
	payload ?Payload
}

struct Recursive implements IClone {
mut:
	children     []Recursive
	alternatives [][]Recursive
}

fn count_last_alternative(node Recursive) int {
	mut count := 0
	for child in node.alternatives.last() {
		count += 1 + count_last_alternative(child)
	}
	return count
}

fn check_sum_clone() {
	mut original := Owner{
		choice: Payload{
			values: ['first']
		}
	}
	cloned := original.clone()
	if mut original.choice is Payload {
		original.choice.values << 'second'
	}
	if cloned.choice is Payload {
		assert cloned.choice.values == ['first']
	} else {
		assert false
	}
	mut optional_original := OptionalOwner{
		payload: Payload{
			values: ['optional']
		}
	}
	optional_cloned := optional_original.clone()
	if mut payload := optional_original.payload {
		payload.values << 'changed'
	}
	if payload := optional_cloned.payload {
		assert payload.values == ['optional']
	} else {
		assert false
	}
	mut payloads := [Payload{
		values: ['only']
	}]
	payloads.last().values << 'next'
	assert payloads[0].values == ['only', 'next']
	nested := [[Payload{
		values: ['nested']
	}]]
	tail := nested.last()
	assert tail[0].values == ['nested']
	mut seen := 0
	for payload in nested.last() {
		assert payload.values == ['nested']
		seen++
	}
	assert seen == 1
	leaf := Recursive{
		alternatives: [[]]
	}
	root := Recursive{
		alternatives: [[leaf]]
	}
	assert count_last_alternative(root) == 1
	println('sum ok')
}

fn main() {
	match arguments()[1] {
		'nested' { check_nested_clone() }
		'explicit_free' { check_explicit_free() }
		'sum' { check_sum_clone() }
		else { panic('unknown clone fixture') }
	}
}
"
