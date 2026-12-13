import os
import json2

const mut_receiver_escape_args = [@VEXE, '-nocache', '-ownership', '-d', 'ownership']
const mut_receiver_escape_error = 'cannot return a reference to local storage'
const mut_receiver_shadow_error = 'redefinition of `builder`'
const mut_receiver_escape_declarations = 'struct Builder implements Drop {
mut:
	value int
	drops &int
}

fn (mut builder Builder) set(value int) &Builder {
	builder.value = value
	return builder
}

fn (mut builder Builder) drop() {
	unsafe { *builder.drops += 1 }
}

'

fn mut_receiver_escape_function(name string, expression string) string {
	binding := if expression == 'reference' { '\treference := builder.set(42)\n' } else { '' }
	return 'fn ${name}(drops &int) &Builder {
	mut builder := Builder{drops: drops}
${binding}\treturn ${expression}
}
'
}

fn test_ownership_mut_receiver_returns_keep_local_storage_checks() {
	root := os.join_path(os.vtmp_dir(), 'ownership_mut_receiver_escape_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	expressions := ['builder.set(42)', 'builder.set(41).set(42)', 'reference',
		'if *drops == 0 { builder.set(42) } else { builder.set(41) }',
		'match *drops { 0 { builder.set(42) } else { builder.set(41) } }', 'unsafe { builder.set(42) }',
		'unsafe { { mut scoped := Builder{drops: drops}; scoped.set(42) } }',
		'unsafe { if *drops == 0 { builder.set(42) } else { builder.set(41) } }',
		'if *drops == 0 { mut scoped := Builder{drops: drops}; scoped.set(42) } else { builder.set(41) }']
	// Custom flags can limit diagnostics or change their format.
	batched := os.getenv('VFLAGS').trim_space() in ['', '-gc none']
	if batched {
		check_mut_receiver_escape_batch(root, expressions)!
	} else {
		source := os.join_path(root, 'main.v')
		for expression in expressions {
			os.write_file(source, mut_receiver_escape_declarations +
				mut_receiver_escape_function('escaped', expression) +
				'\nfn main() { mut drops := 0; _ = escaped(&drops) }\n')!
			result := os.exec([...mut_receiver_escape_args, '-check', source])
			assert result.exit_code != 0, '${expression}: ${result.output}'
			assert result.output.contains(mut_receiver_escape_error), '${expression}: ${result.output}'
		}
		os.write_file(source, mut_receiver_shadow_declarations('Builder') +
			'fn main() { mut builder := Builder{}; _ = builder.reference() }\n')!
		shadow := os.exec([...mut_receiver_escape_args, '-check', source])
		assert shadow.exit_code != 0, shadow.output
		assert shadow.output.contains(mut_receiver_shadow_error), shadow.output
	}
	check_mut_receiver_deep_local_return(os.join_path(root, 'deep'), batched)!
}

fn check_mut_receiver_escape_batch(root string, expressions []string) ! {
	mut calls := []string{cap: expressions.len + 2}
	for i, expression in expressions {
		name := 'escape_case_${i}'
		os.write_file(os.join_path(root, '${name}.v'), 'module main\n\n' +
			mut_receiver_escape_function(name, expression))!
		calls << '\t{\n\t\tmut drops := 0\n\t\t_ = ${name}(&drops)\n\t}'
	}
	os.write_file(os.join_path(root, 'deep_case.v'), 'module main\n\n' +
		mut_receiver_deep_local_alias_declarations('DeepBuilder', 'deep_reference'))!
	calls << '\tassert deep_reference().value == 42'
	os.write_file(os.join_path(root, 'shadow_case.v'), 'module main\n\n' +
		mut_receiver_shadow_declarations('ShadowBuilder'))!
	calls << '\t{ mut builder := ShadowBuilder{}; _ = builder.reference() }'
	os.write_file(os.join_path(root, 'main.v'), 'module main\n\n' +
		mut_receiver_escape_declarations + 'fn main() {\n${calls.join('\n')}\n}\n')!
	result := os.exec([...mut_receiver_escape_args, '-check', root])
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines()
	for i, expression in expressions {
		assert diagnostics.any(it.contains('escape_case_${i}.v:')
			&& it.contains('error: ${mut_receiver_escape_error}')), '${expression}: ${result.output}'
	}
	assert diagnostics.any(it.contains('deep_case.v:')
		&& it.contains('error: ${mut_receiver_escape_error} `builder`')), result.output
	assert diagnostics.any(it.contains('shadow_case.v:')
		&& it.contains('error: ${mut_receiver_shadow_error}')), result.output
}

fn mut_receiver_shadow_declarations(typ string) string {
	return 'struct ${typ} { mut: value int }
fn (mut builder ${typ}) reference() &${typ} {
	if true { mut builder := ${typ}{value: 42}; return builder }
	return builder
}
'
}

fn test_ownership_mut_receiver_reference_can_return_caller_or_heap_storage() {
	root := os.join_path(os.vtmp_dir(), 'ownership_mut_receiver_safe_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'struct Builder {
mut:
	value int
}

fn (mut builder Builder) set(value int) &Builder {
	builder.value = value
	return builder
}

fn caller_reference(mut builder Builder) &Builder {
	return builder.set(42)
}

fn heap_reference() &Builder {
	mut builder := &Builder{}
	return builder.set(41).set(42)
}

fn caller_branch_reference(mut builder Builder, choose bool) &Builder {
	return if choose {
		builder = Builder{}
		builder.set(42)
	} else {
		builder.set(41)
	}
}

fn heap_branch_reference(choose bool) &Builder {
	mut first := &Builder{}
	mut second := &Builder{}
	return match choose {
		true { first.set(42) }
		false { unsafe { second.set(41) } }
	}
}

fn main() {
	mut builder := Builder{}
	reference := caller_reference(mut builder)
	assert voidptr(reference) == voidptr(&builder)
	assert builder.value == 42
	assert heap_reference().value == 42
	assert voidptr(caller_branch_reference(mut builder, true)) == voidptr(&builder)
	assert builder.value == 42
	assert heap_branch_reference(true).value == 42
	assert heap_branch_reference(false).value == 41
	assert deep_heap_reference().value == 42
}
' + mut_receiver_deep_alias_functions('Builder', 'deep_heap_reference', true))!
	for mode in [['-no-parallel'], []string{}] {
		result := os.exec([...mut_receiver_escape_args, '-cc', 'clang', ...mode, 'run', source])
		assert result.exit_code == 0, '${mode}: ${result.output}'
	}
}

fn mut_receiver_deep_local_alias_declarations(typ string, name string) string {
	return 'struct ${typ} { mut: value int }
fn (mut builder ${typ}) set(value int) &${typ} { builder.value = value; return builder }
' + mut_receiver_deep_alias_functions(typ, name, false)
}

fn mut_receiver_deep_alias_functions(typ string, name string, heap bool) string {
	mut expression := 'builder.set(42)'
	for _ in 0 .. 80 {
		expression = 'identity(${expression})'
	}
	pointer := if heap { '&' } else { '' }
	return 'fn identity(builder &${typ}) &${typ} { return builder }
fn ${name}() &${typ} {
	mut builder := ${pointer}${typ}{}
	return ${expression}
}
'
}

fn check_mut_receiver_deep_local_return(root string, batched bool) ! {
	os.mkdir_all(root)!
	source := os.join_path(root, 'main.v')
	os.write_file(source, mut_receiver_deep_local_alias_declarations('Builder', 'reference') +
		'fn main() { assert reference().value == 42 }\n')!
	modes := if batched { [['-no-parallel']] } else { [['-no-parallel'], []string{}] }
	for mode in modes {
		out := os.exec([...mut_receiver_escape_args, ...mode, '-check', source])
		assert out.exit_code != 0, out.output
		assert out.output.contains('${mut_receiver_escape_error} `builder`'), out.output
	}
}

struct WrappedReceiverReturnCase {
	typ        string
	expression string
	binding    string
}

struct WrappedReceiverEscapeDiagnostic {
	file     string
	severity string
	message  string
}

const wrapped_receiver_escape_declarations = 'struct Builder implements Drop {
mut:
	value int
	drops &int
}
struct Holder { target &Builder value int }
struct Outer { holder Holder value int }
fn (mut builder Builder) set(value int) &Builder {
	builder.value = value
	return builder
}
fn (mut builder Builder) drop() { unsafe { *builder.drops += 1 } }
fn make_holder(mut builder Builder) Holder { return Holder{target: builder.set(44)} }
fn make_outer(mut builder Builder) Outer { return Outer{holder: make_holder(mut builder)} }
fn make_heap_holder(mut builder Builder) &Holder { return &Holder{target: builder.set(44)} }
fn identity_holder(holder Holder) Holder { return holder }
fn optional_reference(builder &Builder) ?&Builder { return builder }
fn result_reference(builder &Builder) !&Builder { return builder }
fn retain_references(references &[]&Builder) &[]&Builder { return references }
'

fn wrapped_receiver_escape_fixture(case WrappedReceiverReturnCase, name string) (string, string) {
	source := 'fn ${name}(drops &int) ${case.typ} {
	mut builder := Builder{drops: drops}
	${case.binding}
	return ${case.expression}
}
'
	call := match case.typ {
		'(int, &Builder)' { '_, _ := ${name}(&drops)' }
		'!(int, &Builder)' { '_, _ := ${name}(&drops) or { panic(err) }' }
		else { '_ = ${name}(&drops)' }
	}
	return source, call
}

fn test_ownership_wrapped_receiver_references_cannot_escape_local_storage() {
	root := os.join_path(os.vtmp_dir(), 'ownership_wrapped_receiver_escape_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	cases := [
		WrappedReceiverReturnCase{'?&Builder', 'builder.set(42)', ''},
		WrappedReceiverReturnCase{'!&Builder', 'builder.set(42)', ''},
		WrappedReceiverReturnCase{'(int, &Builder)', '42, builder.set(42)', ''},
		WrappedReceiverReturnCase{'!(int, &Builder)', '42, builder.set(42)', ''},
		WrappedReceiverReturnCase{'Holder', 'Holder{target: builder.set(42)}', ''},
		WrappedReceiverReturnCase{'?Holder', 'Holder{target: builder.set(42)}', ''},
		WrappedReceiverReturnCase{'!Holder', 'Holder{target: builder.set(42)}', ''},
		WrappedReceiverReturnCase{'Outer', 'Outer{holder: Holder{target: builder.set(42)}}', ''},
		WrappedReceiverReturnCase{'[]&Builder', '[builder.set(42)]', ''},
		WrappedReceiverReturnCase{'[1]&Builder', '[builder.set(42)]!', ''},
		WrappedReceiverReturnCase{'map[string]&Builder', "{'local': builder.set(42)}", ''},
		WrappedReceiverReturnCase{'Holder', 'holder', 'holder := Holder{target: builder.set(42)}'},
		WrappedReceiverReturnCase{'Holder', 'Holder{...holder, value: 1}', 'holder := Holder{target: builder.set(42)}'},
		WrappedReceiverReturnCase{'Holder', 'holder', 'mut heap := &Builder{drops: drops}; mut holder := Holder{target: heap.set(0)}; if *drops == 0 { holder = Holder{target: builder.set(42)} }'},
		WrappedReceiverReturnCase{'[]&Builder', 'references', 'references := [builder.set(42)]'},
		WrappedReceiverReturnCase{'Holder', 'make_holder(mut builder)', ''},
		WrappedReceiverReturnCase{'Holder', 'identity_holder(Holder{target: builder.set(42)})', ''},
		WrappedReceiverReturnCase{'Holder', 'identity_holder(holder)', 'holder := Holder{target: builder.set(42)}'},
		WrappedReceiverReturnCase{'?&Builder', 'optional_reference(builder.set(42))', ''},
		WrappedReceiverReturnCase{'!&Builder', 'result_reference(builder.set(42))', ''},
		WrappedReceiverReturnCase{'?&Builder', 'optional', 'optional := optional_reference(builder.set(42))'},
		WrappedReceiverReturnCase{'!&Builder', 'result', 'result := result_reference(builder.set(42))'},
		WrappedReceiverReturnCase{'Holder', 'if true { Holder{target: builder.set(42)} } else { Holder{target: builder.set(41)} }', ''},
		WrappedReceiverReturnCase{'Holder', 'if true { mut scoped := Builder{drops: drops}; Holder{target: scoped.set(42)} } else { Holder{target: builder.set(41)} }', ''},
		WrappedReceiverReturnCase{'Holder', 'unsafe { Holder{target: builder.set(42)} }', ''},
		WrappedReceiverReturnCase{'&Holder', '&Holder{target: builder.set(42)}', ''},
		WrappedReceiverReturnCase{'&Builder', 'identity_holder(Holder{target: builder.set(42)}).target', ''},
		WrappedReceiverReturnCase{'&Builder', 'identity_holder(holder).target', 'holder := Holder{target: builder.set(42)}'},
		WrappedReceiverReturnCase{'Outer', 'Outer{...make_outer(mut builder), value: 1}', ''},
		WrappedReceiverReturnCase{'&Holder', 'make_heap_holder(mut builder)', ''},
		WrappedReceiverReturnCase{'&[]&Builder', 'retain_references([builder.set(42)]!)', ''},
		WrappedReceiverReturnCase{'&[]&Builder', 'retain_references(references)', 'references := [builder.set(42)]!'},
		WrappedReceiverReturnCase{'&[]&Builder', 'retain_references(references["row"])', 'references := {"row": [builder.set(42)]!}'},
	]
	// Custom flags can limit diagnostics or select a different output format.
	if os.getenv('VFLAGS').trim_space() in ['', '-gc none'] {
		check_wrapped_receiver_escape_batch(root, cases)!
		return
	}
	source := os.join_path(root, 'main.v')
	for case in cases {
		fixture, call := wrapped_receiver_escape_fixture(case, 'escaped')
		os.write_file(source, wrapped_receiver_escape_declarations + fixture +
			'fn main() { mut drops := 0; ${call} }\n')!
		for mode in ['-no-parallel', ''] {
			// Rejected fixtures are checked only: their returned pointers would be dangling.
			out := os.execute('${os.quoted_path(@VEXE)} -nocache -ownership -d ownership ${mode} -check ${os.quoted_path(source)}')
			assert out.exit_code != 0, '${case.typ}: ${case.expression}: ${out.output}'
			assert out.output.contains('cannot return a reference to local storage'), '${case.typ}: ${case.expression}: ${out.output}'
		}
	}
}

fn check_wrapped_receiver_escape_batch(root string, cases []WrappedReceiverReturnCase) ! {
	mut calls := []string{cap: cases.len}
	for i, case in cases {
		fixture, call := wrapped_receiver_escape_fixture(case, 'escaped_${i}')
		os.write_file(os.join_path(root, 'escape_case_${i}.v'), 'module main\n\n' + fixture)!
		calls << '\t{\n\t\tmut drops := 0\n\t\t${call}\n\t}'
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main\n\n' +
		wrapped_receiver_escape_declarations + '\nfn main() {\n${calls.join('\n')}\n}\n')!
	for mode in [['-no-parallel'], []string{}] {
		// JSON diagnostics include every error, even above the text diagnostic limit.
		out := os.exec([@VEXE, '-nocache', '-ownership', '-d', 'ownership', ...mode, '-json-errors',
			'-check', root])
		assert out.exit_code != 0, '${mode}: ${out.output}'
		mut rejected := map[string]bool{}
		for line in out.output.split_into_lines() {
			if !line.starts_with('{') {
				continue
			}
			diagnostic := json2.decode[WrappedReceiverEscapeDiagnostic](line)!
			if diagnostic.severity == 'error'
				&& diagnostic.message.contains('cannot return a reference to local storage') {
				rejected[os.file_name(diagnostic.file)] = true
			}
		}
		for i, case in cases {
			assert 'escape_case_${i}.v' in rejected, '${mode}: ${case.typ}: ${case.expression}: ${out.output}'
		}
	}
}

fn test_ownership_wrapped_receiver_references_keep_caller_and_heap_storage() {
	root := os.join_path(os.vtmp_dir(), 'ownership_wrapped_receiver_safe_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'struct Builder { mut: value int }
struct Holder { target &Builder value int }
struct Outer { holder Holder value int }
struct TextHolder { text string }
fn (mut builder Builder) set(value int) &Builder { builder.value = value; return builder }
fn optional_reference(builder &Builder) ?&Builder { return builder }
fn result_reference(builder &Builder) !&Builder { return builder }
fn make_holder(mut builder Builder) Holder { return Holder{target: builder.set(44)} }
fn make_outer(mut builder Builder) Outer { return Outer{holder: make_holder(mut builder)} }
fn make_heap_holder(mut builder Builder) &Holder { return &Holder{target: builder.set(44)} }
fn identity_holder(holder Holder) Holder { return holder }
fn identity_value(builder Builder) Builder { return builder }
fn caller_option(mut builder Builder) ?&Builder { return builder.set(42) }
fn caller_result(mut builder Builder) !&Builder { return builder.set(43) }
fn caller_holder(mut builder Builder) Holder { return make_holder(mut builder) }
fn caller_outer(mut builder Builder) Outer { return Outer{holder: Holder{target: builder.set(45)}} }
fn caller_array(mut builder Builder) []&Builder { return [builder.set(46)] }
fn caller_map(mut builder Builder) map[string]&Builder { return {"caller": builder.set(47)} }
fn caller_pair(mut builder Builder) (int, &Builder) { return 52, builder.set(52) }
fn heap_pair() !(int, &Builder) { mut builder := &Builder{}; return 53, builder.set(53) }
fn heap_option() ?&Builder { mut builder := &Builder{}; return optional_reference(builder.set(48)) }
fn heap_result() !&Builder { mut builder := &Builder{}; return result_reference(builder.set(49)) }
fn heap_holder() Holder {
	mut builder := &Builder{}
	holder := Holder{target: builder.set(50)}
	return identity_holder(holder)
}
fn heap_wrapped_holder() &Holder {
	mut builder := &Builder{}
	return &Holder{target: builder.set(54)}
}
fn heap_projection() &Builder {
	mut builder := &Builder{}
	return identity_holder(Holder{target: builder.set(55)}).target
}
fn replaced_local_reference() Holder {
	mut local := Builder{}
	mut heap := &Builder{}
	holder := Holder{target: local.set(0)}
	return Holder{...holder, target: heap.set(56)}
}
fn rebound_local_reference() Holder {
	mut local := Builder{}
	mut heap := &Builder{}
	mut holder := Holder{target: local.set(0)}
	holder = Holder{target: heap.set(57)}
	return holder
}
fn heap_inherited_projection() Outer {
	mut heap := &Builder{}
	return Outer{...make_outer(mut heap), value: 1}
}
fn heap_forwarded_wrapper() &Holder {
	mut heap := &Builder{}
	return make_heap_holder(mut heap)
}
fn local_value() Builder { builder := Builder{value: 51}; return identity_value(builder) }
fn local_text() TextHolder { text := "keep me".clone(); return TextHolder{text: text} }
fn main() {
	mut builder := Builder{}
	assert voidptr(caller_option(mut builder) or { panic("none") }) == voidptr(&builder)
	assert builder.value == 42
	assert voidptr(caller_result(mut builder) or { panic(err) }) == voidptr(&builder)
	assert builder.value == 43
	assert voidptr(caller_holder(mut builder).target) == voidptr(&builder)
	assert caller_outer(mut builder).holder.target.value == 45
	assert caller_array(mut builder)[0].value == 46
	assert (caller_map(mut builder)["caller"] or { panic("missing") }).value == 47
	assert (heap_option() or { panic("none") }).value == 48
	assert (heap_result() or { panic(err) }).value == 49
	assert heap_holder().target.value == 50
	assert heap_wrapped_holder().target.value == 54
	assert heap_projection().value == 55
	assert replaced_local_reference().target.value == 56
	assert rebound_local_reference().target.value == 57
	assert heap_inherited_projection().holder.target.value == 44
	assert heap_forwarded_wrapper().target.value == 44
	value, reference := caller_pair(mut builder)
	assert value == 52 && reference.value == 52
	heap_value, heap_reference := heap_pair() or { panic(err) }
	assert heap_value == 53 && heap_reference.value == 53
	assert local_value().value == 51
	assert local_text().text == "keep me"
}
')!
	for mode in ['-no-parallel', ''] {
		out := os.execute('${os.quoted_path(@VEXE)} -nocache -ownership -d ownership -cc clang ${mode} run ${os.quoted_path(source)}')
		assert out.exit_code == 0, '${mode}: ${out.output}'
	}
}
