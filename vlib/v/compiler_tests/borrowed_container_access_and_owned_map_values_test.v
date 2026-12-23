// vtest ownership
import arrays.parallel
import json2
import os
import v.cmdexec
import v.tempname

const addressed_range_compiler_args = [@VEXE, '-no-memory-limit', '-nocache', '-cc', 'clang', '-gc',
	'none']

struct AddressedRangeBuild {
	args      []string
	output    string
	ownership bool
}

fn test_addressed_string_ranges_keep_headers_and_retained_sources() {
	root := os.join_path(os.vtmp_dir(), 'addressed_string_range_header_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	headers := '@[has_globals]
module main

__global source_calls = 0
__global start_calls = 0
__global end_calls = 0

fn tail(text &string) &string {
 return &(*text)[1..]
}

fn gated_tail(text &string) &string {
 return &(*text)#[1..]
}

fn range(text &string, start int, end int) &string {
 return &((*text)[start..end])
}

fn gated_range(text &string, start int, end int) &string {
 return &((*text)#[start..end])
}

fn counted_source(text &string) &string {
 source_calls++
 return text
}

fn counted_start() int {
 start_calls++
 return 1
}

fn counted_end() int {
 end_calls++
 return 4
}

fn disturb_stack(seed int) int {
 values := [seed, seed + 1, seed + 2, seed + 3]!
 return values[0] + values[3]
}

fn main() {
 text := $if ownership ? { "abcdef".to_owned() } $else { "abcdef".clone() }
 first := tail(text)
 second := tail(text)
 gated := gated_tail(text)
 bounded := range(text, 2, 5)
 gated_bounded := gated_range(text, -4, -1)
 empty := range(text, 2, 2)
 assert disturb_stack(8) == 19
 assert *first == "bcdef"
 assert *second == "bcdef"
 assert voidptr(first) != voidptr(second)
 assert *gated == "bcdef"
 assert *bounded == "cde"
 assert *gated_bounded == "cde"
 assert empty.len == 0
 $if ownership ? {
  assert unsafe { first.str == text.str + 1 }
  assert unsafe { bounded.str == text.str + 2 }
 }
 ordered := &(*counted_source(text))[counted_start()..counted_end()]
 assert *ordered == "bcd"
 assert source_calls == 1
 assert start_calls == 1
 assert end_calls == 1
 ordered_gated := &(*counted_source(text))#[counted_start()..counted_end()]
 assert *ordered_gated == "bcd"
 assert source_calls == 2
 assert start_calls == 2
 assert end_calls == 2
 counted_tail := &(*counted_source(text))[counted_start()..]
 assert *counted_tail == "bcdef"
 assert source_calls == 3
 assert start_calls == 3
 assert end_calls == 2
 counted_gated_tail := &(*counted_source(text))#[counted_start()..]
 assert *counted_gated_tail == "bcdef"
 assert source_calls == 4
 assert start_calls == 4
 assert end_calls == 2
 assert text == "abcdef"
}
'
	retained := 'type Text = string
struct Holder { text string }
fn reference(text &string) &string { return text }
fn caller(text &string) &string { return &(*reference(text))[1..] }
fn literal() &string { return &"abcdef"[1..] }
fn check_retained_sources() {
	copied := "abc".repeat(3)[1..]
	assert copied == "bcabcabc"
	owner := "abcdef".to_owned()
	view := &owner[1..]
	assert *view == "bcdef"
	assert unsafe { view.str == owner.str + 1 }
	assert *caller(&owner) == "bcdef"
	assert *literal() == "bcdef"
	borrowed := &owner.substr_unsafe(0, 4)[1..]
	assert *borrowed == "bcd"
	assert unsafe { borrowed.str == owner.str + 1 }
	aliased := Text("abcdef".to_owned())
	assert *(&aliased[1..]) == "bcdef"
	holder := Holder{text: "abcdef".to_owned()}
	assert *(&holder.text[1..]) == "bcdef"
	texts := ["abcdef".to_owned()]
	assert *(&texts[0][1..]) == "bcdef"
	assert *(&(Text("abcdef"))[1..]) == "bcdef"
	assert owner == "abcdef"
}
'
	mut builds := []AddressedRangeBuild{}
	for ownership in [false, true] {
		code := if ownership {
			headers.replace_once('fn main() {\n', 'fn check_headers() {\n') + '\n' + retained + '
fn main() {
	check_headers()
	println("headers")
	check_retained_sources()
	println("retained sources")
}
'
		} else {
			headers
		}
		kind := if ownership { 'ownership' } else { 'regular' }
		dir := os.join_path(root, kind)
		os.mkdir(dir)!
		source := os.join_path(dir, 'main.v')
		os.write_file(source, code)!
		flags := if ownership { ['-ownership'] } else { []string{} }
		for mode in [['-no-parallel'], []string{}] {
			mode_name := if mode.len > 0 { 'serial' } else { 'parallel' }
			name := 'program_${kind}_${mode_name}'
			output := os.join_path(root, name + $if windows { '.exe' } $else { '' })
			builds << AddressedRangeBuild{
				args:      [...addressed_range_compiler_args, ...flags, ...mode, '-o', output,
					source]
				output:    output
				ownership: ownership
			}
		}
	}
	results := parallel.amap(builds, fn (build AddressedRangeBuild) os.Result {
		return os.exec(build.args)
	}, workers: 4)
	for i, compile in results {
		build := builds[i]
		assert compile.exit_code == 0, '${build.args}: ${compile.output}'
		run := os.exec([build.output])
		assert run.exit_code == 0, '${build.output}: ${run.output}'
		if build.ownership {
			assert run.output.trim_space().split_into_lines() == ['headers', 'retained sources'], '${build.output}: ${run.output}'
		}
	}
}

const addressed_range_rejection_error = 'cannot take an addressed string range from a temporary value'

struct AddressedRangeRejectionDiagnostic {
	file     string
	severity string
	message  string
}

fn addressed_range_rejection_fixture(expression string) string {
	return 'type Text = string
struct Holder { text string }
fn make_text() string { return "abcabcabc".to_owned() }
fn maybe_text() ?string { return make_text() }
fn make_holder() Holder { return Holder{text: make_text()} }
fn make_array() []string { return [make_text()] }
fn escaped() &string {
	return ${expression}
}
fn main() {
	for _ in 0 .. 3 {
		view := ${expression}
		println(*view)
	}
}
'
}

const addressed_range_modes = [['-no-parallel'], []string{}]

fn check_addressed_range_modes(input string, flags []string) []os.Result {
	return parallel.amap(addressed_range_modes, fn [input, flags] (mode []string) os.Result {
		return os.exec([...addressed_range_compiler_args, '-ownership', ...mode, ...flags, '-check',
			input])
	}, workers: 2)
}

fn test_ownership_addressed_string_ranges_reject_temporary_sources() {
	root := os.join_path(os.vtmp_dir(), 'addressed_string_range_temporary_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	expressions := [
		'&"abc".repeat(3)[1..]',
		'&("abc".repeat(3)[1..])',
		'&("abc".to_owned())[1..]',
		'&("abc".clone())[1..]',
		'&make_text()[1..]',
		'&("prefix" + make_text())[1..]',
		'&"text: \${make_text()}"[1..]',
		'&"abc".repeat(3).substr_unsafe(0, 6)[1..]',
		'&(if true { make_text() } else { "literal" })[1..]',
		'&(Text(make_text()))[1..]',
		'&(maybe_text() or { "literal" })[1..]',
		'&make_holder().text[1..]',
		'&make_array()[0][1..]',
		'&([make_text()])[0][1..]',
		'&([make_text()]!)[0][1..]',
		'&(Holder{text: make_text()}).text[1..]',
		'&"abc".repeat(3)[1..][1..]',
	]
	// Custom flags can change import resolution or limit diagnostics.
	if os.getenv('VFLAGS').trim_space() in ['', '-gc none'] {
		check_addressed_range_rejections_batched(root, expressions)!
		return
	}
	source := os.join_path(root, 'main.v')
	for expression in expressions {
		os.write_file(source, addressed_range_rejection_fixture(expression))!
		for out in check_addressed_range_modes(source, []string{}) {
			assert out.exit_code != 0, '${expression}: ${out.output}'
			assert out.output.contains(addressed_range_rejection_error), '${expression}: ${out.output}'
		}
	}
}

fn check_addressed_range_rejections_batched(root string, expressions []string) ! {
	mut imports := []string{cap: expressions.len}
	for i, expression in expressions {
		name := 'range_case_${i}'
		dir := os.join_path(root, name)
		os.mkdir(dir)!
		os.write_file(os.join_path(dir, '${name}.v'), 'module ${name}\n\n' +
			addressed_range_rejection_fixture(expression))!
		imports << 'import ${name} as _'
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main\n\n${imports.join('\n')}\n\nfn main() {}\n')!
	// Each fixture can report two errors, so use JSON to avoid the text diagnostic limit.
	for mode_index, out in check_addressed_range_modes(root, ['-json-errors']) {
		mode := addressed_range_modes[mode_index]
		assert out.exit_code != 0, '${mode}: ${out.output}'
		mut rejected := map[string]bool{}
		for line in out.output.split_into_lines() {
			if !line.starts_with('{') {
				continue
			}
			diagnostic := json2.decode[AddressedRangeRejectionDiagnostic](line)!
			if diagnostic.severity == 'error' && diagnostic.message.contains(addressed_range_rejection_error) {
				rejected[os.file_name(diagnostic.file)] = true
			}
		}
		for i, expression in expressions {
			assert 'range_case_${i}.v' in rejected, '${mode}: ${expression}: ${out.output}'
		}
	}
}

fn run_indexing_modes(root string, target ...string) ([][]string, []os.Result) {
	mut commands := [][]string{}
	for ownership in [[]string{}, ['-ownership', '-d', 'ownership']] {
		for mode in [[]string{}, ['-no-parallel']] {
			binary := os.join_path(root, 'case_${commands.len}')
			commands << [@VEXE, '-no-memory-limit', '-nocache', ...ownership, ...mode, '-o', binary,
				...target]
		}
	}
	return commands, parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 4)
}

fn test_borrowed_array_indexing_and_match_postfixes() {
	root := os.join_path(os.vtmp_dir(), 'borrowed_container_annotation_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn identity[T](value T) T { return value }
fn skip_table(literal &[]u8) []uint {
	m := uint(literal.len)
	mut skip := []uint{len: 256, init: m}
	for i := 0; i + 1 < literal.len; i++ {
		skip[int(literal[i])] = m - 1 - uint(i)
	}
	return skip
}
fn main() {
	check_match_postfixes()
	assert identity[int](7) == 7
	literal := "abc".bytes()
	skip := skip_table(&literal)
	assert skip[int(`a`)] == 2
	assert skip[int(`b`)] == 1
	assert skip[int(`c`)] == 3
	assert literal.bytestr() == "abc"
}
')!
	os.write_file(os.join_path(root, 'match_postfixes.v'), 'struct Holder { value u8 }
fn (holder &Holder) byte() u8 { return holder.value }
fn index() int { return 1 }
fn match() !string { return "abc" }
fn check_match_postfixes() {
	text := "abc"
	pointer := &text
	mut hits := 0
	match (*pointer)[0] { `a` { hits++ } else { assert false } }
	result := match (((*pointer)))[index()] { `b` { 42 } else { 0 } }
	assert result == 42
	match (*pointer)[0..2][1] { `b` { hits++ } else { assert false } }
	holder := Holder{value: `a`}
	holder_pointer := &holder
	match (*holder_pointer).value { `a` { hits++ } else { assert false } }
	match (*holder_pointer).byte() { `a` { hits++ } else { assert false } }
	assert hits == 4
	called := match() or { panic(err) }
	assert called[0] == `a`
	assert (match() or { panic(err) }).bytes()[1] == `b`
}
')!
	commands, results := run_indexing_modes(root, 'run', root)
	for i, result in results {
		assert result.exit_code == 0, '${commands[i]}: ${result.output}'
	}
}

fn test_raw_pointer_indexing_still_requires_unsafe() {
	root := os.join_path(os.vtmp_dir(), 'borrowed_container_annotation_raw_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn identity[T](value T) T { return value }
fn value(pointer &u8) u8 {
	return pointer[0]
}
fn main() {
	assert identity[int](7) == 7
	byte := u8(1)
	assert value(&byte) == 1
}
')!
	commands, results := run_indexing_modes(root, source)
	for i, result in results {
		assert result.exit_code != 0, '${commands[i]}: ${result.output}'
		assert result.output.contains('pointer indexing is only allowed in `unsafe` blocks'), '${commands[i]}: ${result.output}'
	}
}

fn test_owned_map_delete_snapshots_and_drops_the_stored_value() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v_owned_map_delete_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'v_owned_map_delete_input.v')
	os.write_file(source,
		"fn main() {\n\tmut values := map[string][]string{}\n\tvalues['letters'] = ['a', 'b']\n\tvalues.delete('letters')\n\tassert values.len == 0\n\tprintln('ok')\n}\n")!
	out := cmdexec.run_in_merged_with_env(compiler, ['-ownership', '-d', 'ownership', '-no-parallel',
		'run', source], '', {
		'VFLAGS':               ''
		'VTOOLS_CACHE_VERBOSE': ''
	})
	assert out.exit_code == 0, out.output
	assert out.output.split_into_lines().contains('ok'), out.output
}

fn test_owned_map_or_values_acquire_independent_storage() {
	root := os.join_path(os.vtmp_dir(), 'owned_map_or_value_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, '@[has_globals]
module main

__global next_id = 0
__global clones = 0
__global drops = map[int]bool{}
__global keys = 0
__global fallbacks = 0

struct Entry implements IClone, Drop {
 id int
mut:
 text string
}

fn fresh(text string) Entry {
 next_id++
 return Entry{id: next_id, text: text}
}

fn (entry &Entry) clone() Entry {
 clones++
 return fresh(entry.text.clone())
}

fn (mut entry Entry) drop() {
 assert !drops[entry.id], "entry dropped twice"
 drops[entry.id] = true
 entry.text = ""
}

fn key() string {
 keys++
 return "found".repeat(1)
}

fn fallback() []Entry {
 fallbacks++
 return []Entry{}
}

struct Builder {
mut:
 entries map[string][]Entry
}

fn (mut builder Builder) add(text string) {
 name := key()
 mut items := builder.entries[name] or { fallback() }
 items << fresh(text)
 builder.entries[name] = items
}

fn retained(entries &map[string][]Entry) []Entry {
 return entries[key()] or { fallback() }
}

fn byte_copy(entries &map[string][]u8) []u8 {
 return entries["found"] or { []u8{} }
}

fn move_indexed() string {
 mut entries := {"found": "moved".to_owned()}
 address := unsafe { uint(entries["found"].str) }
 item := entries["found"] or { "fallback".to_owned() }
 assert unsafe { uint(item.str) } == address
 return item
}

fn optional_copy(entries &map[string]?[]u8, name string) []u8 {
 return entries[name] or { byte_fallback() }
}

fn optional_first(entries &map[string]?[]u8) u8 {
 value := entries["found"] or { panic("expected original") }
 return value[0]
}

fn byte_fallback() []u8 {
 fallbacks++
 return [u8(9)]
}

struct Bytes {
mut:
 value []u8
}

type TextKey = string
type FixedTextKey = [1]TextKey
type NestedTextKey = [1]FixedTextKey

fn verify_runtime_key_cleanup() {
 before := drops.len
 {
  mut values := map[[1]string]Entry{}
  values[["fixed".to_owned()]!] = fresh("fixed owner".repeat(1))
  assert values[["fixed"]!].text == "fixed owner"
 }
 assert drops.len == before + 1
 {
  mut values := map[NestedTextKey]Entry{}
  nested_key := NestedTextKey([[TextKey("nested".to_owned())]!]!)
  values[nested_key] = fresh("nested owner".repeat(1))
  assert values[NestedTextKey([[TextKey("nested")]!]!)].text == "nested owner"
 }
 assert drops.len == before + 2
 {
  mut values := map[TextKey]Entry{}
  values[TextKey("alias".to_owned())] = fresh("alias owner".repeat(1))
  assert values[TextKey("alias")].text == "alias owner"
 }
 assert drops.len == before + 3
 assert drops.len == next_id
}

fn verify_cleanup_scopes() {
 before := drops.len
 {
  mut values := {"found": [u8(1)]}
  values["found"] = [u8(2)]
  assert values["found"][0] == 2
 }
 {
  entry := fresh("after value replacement".repeat(1))
  assert entry.text == "after value replacement"
 }
 assert drops.len == before + 1
 {
  mut values := map[[1]string][]u8{}
  name := ["found".to_owned()]!
  values[name] = [u8(1)]
  values[["found".to_owned()]!] = [u8(2)]
  assert values[["found"]!][0] == 2
 }
 {
  entry := fresh("after key cleanup".repeat(1))
  assert entry.text == "after key cleanup"
 }
 assert drops.len == before + 2
 {
  mut values := map[[1]string]Bytes{}
  values[["found".to_owned()]!].value = [u8(1)]
  values[["found".to_owned()]!].value = [u8(2)]
  assert values[["found"]!].value[0] == 2
 }
 {
  entry := fresh("after field cleanup".repeat(1))
  assert entry.text == "after field cleanup"
 }
 assert drops.len == before + 3
 assert drops.len == next_id
}

fn main() {
 {
  mut builder := Builder{entries: map[string][]Entry{}}
  builder.add("first".repeat(1))
  assert clones == 0
  assert drops.len == 0
  builder.add("second".repeat(1))
  assert clones == 1
  assert drops.len == 1
  builder.add("third".repeat(1))
  assert clones == 3
  assert drops.len == 3
  assert keys == 3
  assert fallbacks == 1
  mut copied := retained(&builder.entries)
  assert keys == 4
  assert fallbacks == 1
  assert clones == 6
  assert copied.len == 3
  assert copied[0].text == "first"
  assert copied[1].text == "second"
  assert copied[2].text == "third"
  assert unsafe { uint(copied.data) != uint(builder.entries["found"].data) }
  copied[0].text = "changed".repeat(1)
  assert builder.entries["found"][0].text == "first"
  drop_owned(copied)
  assert drops.len == 6
 }
 assert drops.len == 9
 assert drops.len == next_id
 {
  bytes := {"found": [u8(1), 2, 3]}
  mut copied := byte_copy(&bytes)
  assert unsafe { uint(copied.data) != uint(bytes["found"].data) }
  copied[0] = 4
  assert bytes["found"] == [u8(1), 2, 3]
 }
 {
  before := clones
  moved := move_indexed()
  assert moved == "moved"
  assert clones == before
 }
 assert drops.len == next_id
 assert fallbacks == 1
 {
  mut entries := map[string]?[]u8{}
  entries["found"] = [u8(1), 2, 3]
  entries["none"] = none
  mut found := optional_copy(&entries, "found")
  found[0] = 8
  assert optional_first(&entries) == 1
  assert fallbacks == 1
  missing := optional_copy(&entries, "missing")
  assert missing == [u8(9)]
  assert fallbacks == 2
  absent := optional_copy(&entries, "none")
  assert absent == [u8(9)]
  assert fallbacks == 3
 }
 verify_cleanup_scopes()
 verify_runtime_key_cleanup()
 println("ok")
}
')!
	mut commands := [][]string{}
	mut outputs := []string{}
	for mode in [['-no-parallel'], []string{}] {
		for gc_mode in ['vgc', 'none'] {
			output := os.join_path(root, 'program_${if mode.len > 0 { 'serial' } else { 'parallel' }}_${gc_mode}')
			outputs << output
			commands << [@VEXE, '-no-memory-limit', '-nocache', '-ownership', '-cc', 'clang', ...mode,
				'-gc', gc_mode, '-no-prealloc', '-o', output, source]
		}
	}
	results := parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 4)
	for i, compile in results {
		assert compile.exit_code == 0, '${commands[i]}: ${compile.output}'
		run := os.exec([outputs[i]])
		assert run.exit_code == 0, '${outputs[i]}: ${run.output}'
		assert run.output.trim_space() == 'ok', run.output
	}
}
