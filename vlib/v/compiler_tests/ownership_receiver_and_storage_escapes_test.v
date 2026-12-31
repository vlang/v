import os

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

// A batch can exceed the default limit of 20 errors.
const receiver_batch_flags = ['-nocolor', '-message-limit', '1000']
const receiver_modes = ['-no-parallel', '']

const receiver_safe_root = os.join_path(os.vtmp_dir(), 'ownership_receiver_safe_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir(receiver_safe_root) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(receiver_safe_root) or {}
}

// Compile once per mode, but run each receiver case in its own process.
fn run_receiver_modes(name string) []os.Result {
	source := os.join_path(receiver_safe_root, 'main.v')
	if !os.is_file(source) {
		os.write_file(source, direct_receiver_fixture +
			mut_receiver_deep_alias_functions('Builder', 'deep_heap_reference', true) +
			wrapped_receiver_fixture) or { panic(err) }
	}
	mut jobs := []thread os.Result{cap: receiver_modes.len}
	for mode in receiver_modes {
		output := os.join_path(receiver_safe_root, 'program${mode}' + $if windows { '.exe' } $else { '' })
		command := if os.is_file(output) {
			[output, name]
		} else {
			[...mut_receiver_escape_args, '-cc', 'clang', ...(os.split_args(mode) or { panic(err) }),
				'-o', output, 'run', source, name]
		}
		jobs << spawn os.exec(command)
	}
	return jobs.wait()
}

fn check_receiver_modes(source string, flags ...string) []os.Result {
	mut jobs := []thread os.Result{cap: receiver_modes.len}
	for mode in receiver_modes {
		jobs << spawn os.exec([...mut_receiver_escape_args, ...(os.split_args(mode) or { panic(err) }),
			...flags, '-check', source])
	}
	return jobs.wait()
}

fn receiver_errors_by_file(output string) map[string]string {
	mut errors := map[string]string{}
	for line in output.split_into_lines() {
		location, message := line.split_once(': error: ') or { continue }
		file := location.all_before_last(':').all_before_last(':')
		errors[os.file_name(file)] += message + '\n'
	}
	return errors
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

const direct_receiver_fixture = 'struct Builder {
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

fn check_direct() {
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
'

fn test_ownership_mut_receiver_reference_can_return_caller_or_heap_storage() {
	for i, result in run_receiver_modes('direct') {
		mode := receiver_modes[i]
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
		// Never run rejected fixtures, since their pointers would dangle.
		for out in check_receiver_modes(source) {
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
	for index, out in check_receiver_modes(root, ...receiver_batch_flags) {
		mode := receiver_modes[index]
		assert out.exit_code != 0, '${mode}: ${out.output}'
		errors := receiver_errors_by_file(out.output)
		for i, case in cases {
			assert errors['escape_case_${i}.v'].contains(mut_receiver_escape_error), '${mode}: ${case.typ}: ${case.expression}: ${out.output}'
		}
	}
}

const wrapped_receiver_fixture = 'struct Holder { target &Builder value int }
struct Outer { holder Holder value int }
struct TextHolder { text string }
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
fn check_wrapped() {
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

fn main() {
	match arguments()[1] {
		"direct" { check_direct() }
		"wrapped" { check_wrapped() }
		else { panic("unknown receiver case") }
	}
}
'

fn test_ownership_wrapped_receiver_references_keep_caller_and_heap_storage() {
	for i, out in run_receiver_modes('wrapped') {
		mode := receiver_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
	}
}

const local_storage_return_error = 'cannot return a reference to local storage `local`'

struct OwnedStorageRejection {
	fixture  string
	expected []string
}

fn owned_storage_compile_check_fixtures() (string, string) {
	chained_receiver := 'fn parse_array_key(key string) (string, int) {
	mut index := -1
	mut k := key
	if k.contains("[") {
		index = k.all_after("[").all_before("]").int()
		if k.starts_with("[") { k = "" } else { k = k.all_before("[") }
	}
	return k, index
}
fn check_chained_receiver() {
	key, index := parse_array_key("entry[0]")
	assert key == "entry" && index == 0
}
'
	mut recursive_setters := '
struct Builder { number int }
struct Holder { mut: target &Builder }
'
	for i in 0 .. 18 {
		next := (i + 1) % 18
		recursive_setters += 'fn store${i}(mut holder Holder, number int) {
	if number > 0 { store${next}(mut holder, number - 1); store${next}(mut holder, number - 1) }
	holder.target = &Builder{number: number}
}
'
	}
	recursive_setters += 'fn escaped() Holder {
	mut holder := Holder{target: &Builder{number: 0}}
	store0(mut holder, 0)
	return holder
}
'
	return chained_receiver, recursive_setters
}

fn test_ownership_storage_preserves_map_returns_overwrites_and_projections() {
	root := os.join_path(os.vtmp_dir(), 'ownership_map_returns_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut stores := 'struct Holder { mut: values map[string]string }\n'
	stores += 'fn store0(mut holder Holder, value string) { holder.values["key"] = value }\n'
	for i in 1 .. 19 {
		stores += 'fn store${i}(mut holder Holder, value string) { store${i - 1}(mut holder, value); store${i - 1}(mut holder, value) }\n'
	}
	local_return := stores + 'fn value(flag bool) string {
	mut holder := Holder{}
	if flag {
		input := "value"
		store18(mut holder, input)
	}
	if text := holder.values["key"] { return text }
	return ""
}
pub fn check() { assert value(true) == "value"; assert value(false) == "" }
'
	mutable_return := stores + 'fn value(mut holder Holder, number int) string {
	store18(mut holder, "\${number}")
	if text := holder.values["key"] { return text }
	return ""
}
pub fn check() {
	mut holder := Holder{}
	assert value(mut holder, 42) == "42"
}
'
	chained_return := 'struct Holder { mut: values map[string]string }
struct Item { text string }
fn make_item(text string) Item { return Item{text: text} }
fn (item Item) view() string { return item.text }
fn no_op(mut holder Holder, text string) { _ = holder; _ = text }
fn value(mut holder Holder) string {
	text := "consumed".to_owned()
	no_op(mut holder, make_item(text.clone()).view())
	holder.values["key"] = "value"
	if result := holder.values["key"] { return result }
	return ""
}
pub fn check() {
	mut holder := Holder{}
	assert value(mut holder) == "value"
}
'
	owned_source := owned_storage_map_source_fixture(false) +
		'pub fn check() { assert escaped().value["key"] == "value" }\n'
	overwritten := owned_storage_overwrite_fixture('Holder{target: local.reference()}',
		'store_number(mut holder, 42)', 'pub fn check()')
	run_owned_storage_checks(root, {
		'map_value_copy':    'struct Item { mut: value int }
pub fn check() {
	mut values := map[string]Item{}
	mut source := Item{value: 2}
	values["key"] = &source
	source.value = 3
	assert values["key"].value == 2
}
'
		'field_projections': owned_storage_field_projections_fixture()
		'local_return':      local_return
		'mutable_return':    mutable_return
		'chained_return':    chained_return
		'owned_source':      owned_source
		'overwritten':       overwritten
	})!
}

fn run_owned_storage_checks(root string, fixtures map[string]string) ! {
	for mode in receiver_modes {
		dir := os.join_path(root, 'fixture${mode}')
		os.mkdir(dir)!
		write_owned_storage_fixture(dir, fixtures, mode == '')!
	}
	mut jobs := []thread os.Result{cap: receiver_modes.len}
	for mode in receiver_modes {
		jobs << spawn os.exec([...mut_receiver_escape_args, '-no-retry-compilation',
			...(os.split_args(mode) or { panic(err) }), 'run', os.join_path(root, 'fixture${mode}')])
	}
	for i, result in jobs.wait() {
		assert result.exit_code == 0, '${receiver_modes[i]}: ${result.output}'
	}
}

fn write_owned_storage_fixture(root string, fixtures map[string]string, recursive bool) ! {
	mut imports := []string{cap: fixtures.len}
	mut calls := []string{cap: fixtures.len}
	for name, fixture in fixtures {
		dir := os.join_path(root, name)
		os.mkdir(dir)!
		os.write_file(os.join_path(dir, '${name}.v'), 'module ${name}\n\n${fixture}')!
		imports << 'import ${name}'
		calls << '\t${name}.check()'
	}
	chained_receiver, recursive_setters := owned_storage_compile_check_fixtures()
	source := 'module main\n\n${imports.join('\n')}\n\nfn main() {\n${calls.join('\n')}\n}\n\n' +
		chained_receiver
	main := os.join_path(root, 'main.v')
	// The recursive setter cycle exercises the default checker.
	os.write_file(main, if recursive { source + recursive_setters } else { source })!
}

fn test_ownership_storage_rejects_escaping_local_references() {
	root := os.join_path(os.vtmp_dir(), 'ownership_storage_rejections_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut cases := []OwnedStorageRejection{}
	for value_type, field in {
		'&Item': ''
		'Item':  'target &int = unsafe { nil } // Only the pointer type matters here.'
		'Entry': 'text string'
	} {
		item_type := value_type.trim_left('&')
		cases << OwnedStorageRejection{'struct ${item_type} {
mut:
	value int
	${field}
}
fn main() {
	mut values := map[string]${value_type}{}
	mut source := ${item_type}{value: 2}
	values["key"] = &source
	source.value = 3
	assert values["key"].value == 2
}
', ['cannot assign to `source.value` because `source` is borrowed by `values[key]`']}
	}
	for borrowed in ['local.reference()', 'ptr'] {
		pointer_type := if borrowed == 'ptr' { '&&Builder' } else { '&Builder' }
		pointer_binding := if borrowed == 'ptr' { 'ptr := &local' } else { '' }
		cases << OwnedStorageRejection{'struct Builder { number int }
fn (mut builder Builder) reference() &Builder { return builder }
struct Holder { mut: target ${pointer_type} = unsafe { nil } }
fn store(mut holder Holder, builder ${pointer_type}) { holder.target = builder }
fn no_op(mut holder Holder, number int) { _ = holder; _ = number }
fn escaped(mut holder Holder) Holder {
	mut local := Builder{number: 42}
	${pointer_binding}
	store(mut holder, ${borrowed})
	no_op(mut holder, 0)
	return holder
}
fn main() {
	mut holder := Holder{}
	_ = escaped(mut holder)
}
', [local_storage_return_error]}
	}

	field_errors := [
		'cannot return a reference to local storage',
		'cannot move `ptr.holder.target` because it borrows',
	]
	for return_type, expression in {
		'Holder':   'ptr.holder'
		'&Builder': 'ptr.holder.target'
	} {
		cases << OwnedStorageRejection{'struct Builder { mut: number int }
fn (mut builder Builder) reference() &Builder { return builder }
struct Holder { target &Builder }
struct Container { holder Holder }
fn escaped() ${return_type} {
	mut local := Builder{}
	container := Container{holder: Holder{target: local.reference()}}
	ptr := &container
	return ${expression}
}
fn main() {}
', field_errors}
	}

	// A Result can hold a borrowed error payload even when its success value is a scalar.
	for return_type in ['!int', '!string', '!'] {
		cases << OwnedStorageRejection{'struct Builder { mut: number int }
fn (mut builder Builder) reference() &Builder { return builder }
struct Fault { target &Builder }
fn (fault Fault) msg() string { return "fault" }
fn (fault Fault) code() int { return fault.target.number }
fn boxed(mut builder Builder) ${return_type} {
	return Fault{target: builder.reference()}
}
fn escaped() ${return_type} {
	mut local := Builder{}
	return boxed(mut local)
}
fn main() {}
', [local_storage_return_error]}
	}

	for binding in [
		'mut holder := Holder{target: &local}',
		'original := Holder{target: local.reference()}; mut holder := original',
		'mut holder := Holder{target: &Builder{}}; holder = Holder{target: local.reference()}',
	] {
		cases << OwnedStorageRejection{'struct Builder { mut: number int }
fn (mut builder Builder) reference() &Builder { return builder }
struct Holder { mut: target &Builder }
fn no_op(mut holder Holder, number int) { _ = holder; _ = number }
fn escaped() Holder {
	mut local := Builder{}
	${binding}
	no_op(mut holder, 0)
	return holder
}
fn main() { _ = escaped() }
', [local_storage_return_error]}
	}

	cases << OwnedStorageRejection{'struct Builder { number int }
struct Holder { mut: target &&Builder = unsafe { nil } }
fn store_borrowed(mut holder Holder, builder &&Builder) { holder.target = builder }
fn escaped() Holder {
	local := Builder{}
	ptr := &local
	mut holder := Holder{}
	store_borrowed(mut holder, ptr)
	return holder
}
fn main() {}
', [local_storage_return_error]}
	// Only a `voidptr` or a function field that holds no loan can be copied through a local reference.
	for copy in [
		['&Res', '&s', 'out.dst = x.dst'],
		['voidptr', '&s', 'out.dst = x.dst'],
		['voidptr', '&s', 'y := x; out.dst = y.dst'],
	] {
		cases << OwnedStorageRejection{owned_storage_reference_copy_fixture(copy[0], copy[1], copy[2]), [
			'because it borrows',
		]}
	}
	// The target type does not matter: `drop()` frees the pointee of the source.
	for target_type, source in {
		'&u8':     'x.p'
		'voidptr': 'x.p'
		'Handle':  'voidptr(x.p)'
	} {
		cases << OwnedStorageRejection{'struct Buf implements Drop { mut: p &u8 }
fn (mut b Buf) drop() { unsafe { free(b.p) } }
type Handle = voidptr
struct Keep { mut: p ${target_type} = unsafe { nil } }
fn escaped(mut keep Keep) {
	b := Buf{p: unsafe { malloc(8) }}
	x := &b
	keep.p = ${source}
}
fn main() { mut keep := Keep{}; escaped(mut keep) }
', ['cannot move `x.p` because it borrows `b.p`; attempted move to `keep.p`']}
	}
	cases << OwnedStorageRejection{owned_storage_map_source_fixture(true) + 'fn main() { _ = escaped() }\n', [
		'cannot return a reference to local storage `source`',
	]}
	cases << OwnedStorageRejection{owned_storage_overwrite_fixture('Holder{target: local.reference()}',
		'no_op(mut holder, 42)', 'fn main()'), [local_storage_return_error]}
	cases << OwnedStorageRejection{owned_storage_overwrite_fixture('Holder{target: &Builder{number: 0}}',
		'store_borrowed(mut holder, local.reference())', 'fn main()'), [local_storage_return_error]}
	check_owned_storage_rejections(root, cases)!
}

fn owned_storage_reference_copy_fixture(typ string, value string, copy string) string {
	return 'struct Res implements Drop { mut: id int }
fn (mut r Res) drop() { r.id = 0 }
struct Inner { mut: dst ${typ} = unsafe { nil } }
struct Outer { inner Inner }
fn escaped(mut out Inner) {
	s := Res{id: 1}
	o := Outer{inner: Inner{dst: ${value}}}
	x := &o.inner
	${copy}
}
fn main() { mut out := Inner{}; escaped(mut out) }
'
}

fn owned_storage_map_source_fixture(borrowed_header bool) string {
	field_type := if borrowed_header {
		'&map[string]string = unsafe { nil }'
	} else {
		'map[string]string'
	}
	params := if borrowed_header { 'number int' } else { 'mut source map[string]string' }
	store_body := if borrowed_header { '_ = holder; _ = number' } else { 'holder.value = source' }
	initial := if borrowed_header { 'Holder{value: &source}' } else { 'Holder{}' }
	argument := if borrowed_header { '0' } else { 'mut source' }
	return 'struct Holder { mut: value ${field_type} }
fn store(mut holder Holder, ${params}) { ${store_body} }
fn escaped() Holder {
	mut source := {"key": "value"}
	mut holder := ${initial}
	store(mut holder, ${argument})
	return holder
}
'
}

fn owned_storage_field_projections_fixture() string {
	return 'struct Value {
	number int
	text string
	values [2]int
}
struct Container {
	number int
	text string
	value Value
	values [2]int
}
fn number() int {
	local := Container{number: 42}
	ptr := &local
	return ptr.number
}
fn text() string {
	local := Container{text: "copied".to_owned()}
	return local.text
}
fn value() Value {
	local := Container{value: Value{number: 43, text: "nested".to_owned(), values: [4, 5]!}}
	return local.value
}
fn fixed() [2]int {
	local := Container{values: [6, 7]!}
	return local.values
}
fn optional() ?int {
	local := Container{number: 44}
	ptr := &local
	return ptr.number
}
fn result() !int {
	local := Container{number: 45}
	ptr := &local
	return ptr.number
}
pub fn check() {
	assert number() == 42
	assert text() == "copied"
	returned := value()
	assert returned.number == 43
	assert returned.text == "nested"
	assert returned.values == [4, 5]!
	assert fixed() == [6, 7]!
	assert optional() or { panic("none") } == 44
	assert result() or { panic(err) } == 45
	check_scalar_projections()
}

type Number = int
enum State { ready }
struct Scalars {
	flag bool
	fraction f64
	letter rune
	signed int
	unsigned uint
	number Number
	state State
	values [2]int
}
fn flag() bool {
	local := Scalars{flag: true}
	ptr := &local
	return ptr.flag
}
fn fraction() f64 {
	local := Scalars{fraction: 1.5}
	ptr := &local
	return ptr.fraction
}
fn letter() rune {
	local := Scalars{letter: rune(65)}
	ptr := &local
	return ptr.letter
}
fn signed() int {
	local := Scalars{signed: -2}
	ptr := &local
	return ptr.signed
}
fn unsigned() uint {
	local := Scalars{unsigned: 3}
	ptr := &local
	return ptr.unsigned
}
fn aliased_number() Number {
	local := Scalars{number: Number(4)}
	ptr := &local
	return ptr.number
}
fn state() State {
	local := Scalars{state: .ready}
	ptr := &local
	return ptr.state
}
fn indexed() int {
	local := Scalars{values: [5, 6]!}
	ptr := &local
	return ptr.values[1]
}
fn check_scalar_projections() {
	assert flag()
	assert fraction() == 1.5
	assert letter() == rune(65)
	assert signed() == -2
	assert unsigned() == 3
	assert aliased_number() == Number(4)
	assert state() == .ready
	assert indexed() == 6
}
'
}

fn owned_storage_overwrite_fixture(initial string, setter string, entry_point string) string {
	return 'struct Builder { mut: number int }
fn (mut builder Builder) reference() &Builder { return builder }
struct Holder { mut: target &Builder }
fn store_number(mut holder Holder, number int) { holder.target = &Builder{number: number} }
fn no_op(mut holder Holder, number int) { _ = holder; _ = number }
fn store_borrowed(mut holder Holder, builder &Builder) { holder.target = builder }
fn escaped() Holder {
	mut local := Builder{}
	mut holder := ${initial}
	${setter}
	return holder
}
${entry_point} { assert escaped().target.number == 42 }
'
}

fn check_owned_storage_rejections(root string, cases []OwnedStorageRejection) ! {
	// Custom flags can change import resolution or limit diagnostics.
	if os.getenv('VFLAGS').trim_space() !in ['', '-gc none'] {
		source := os.join_path(root, 'main.v')
		for case in cases {
			os.write_file(source, case.fixture)!
			for index, result in check_receiver_modes(source, '-no-retry-compilation') {
				mode := receiver_modes[index]
				assert result.exit_code != 0, '${mode}: ${case.fixture}\n${result.output}'
				assert case.expected.any(result.output.contains(it)), '${mode}: ${case.fixture}\n${result.output}'
			}
		}
		return
	}
	batch := os.join_path(root, 'rejections')
	os.mkdir(batch)!
	mut imports := []string{cap: cases.len}
	for i, case in cases {
		name := 'storage_case_${i}'
		dir := os.join_path(batch, name)
		os.mkdir(dir)!
		os.write_file(os.join_path(dir, '${name}.v'), 'module ${name}\n\n' + case.fixture)!
		imports << 'import ${name} as _'
	}
	os.write_file(os.join_path(batch, 'main.v'), 'module main\n\n${imports.join('\n')}\n\nfn main() {}\n')!
	for index, result in check_receiver_modes(batch, ...['-no-retry-compilation',
		...receiver_batch_flags]) {
		mode := receiver_modes[index]
		assert result.exit_code != 0, '${mode}: ${result.output}'
		errors := receiver_errors_by_file(result.output)
		// Report every accepted case, not only the first one.
		mut accepted := []string{}
		for i, case in cases {
			messages := errors['storage_case_${i}.v']
			if !case.expected.any(messages.contains(it)) {
				accepted << 'case ${i}, expected one of ${case.expected}:\n${case.fixture}'
			}
		}
		assert accepted.len == 0, '${mode}: ${accepted.join('\n')}\n${result.output}'
	}
}
