module verify

import os

// Private integer fields that no write of their module can make negative.

fn private_config() ?SolverConfig {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		return none
	}
	return SolverConfig{ kind: kind, executable: solver, timeout_ms: 20000 }
}

const position_claim = 'assertion: assert s.pos >= 0'

fn store_file(body string) SourceFile {
	return SourceFile{
		file:        'store/store.v'
		module_name: 'store'
		source:      'module store\n' + body
	}
}

// is_never_negative reports whether `s.pos >= 0` is proved for an unknown `s`.
fn is_never_negative(sources []SourceFile, config SolverConfig, selection Selection) !bool {
	mut results := []bool{}
	for bits in [32, 64] {
		program := generate_selected(sources, bits, selection)!
		goals := program.obligations.filter(it.description == position_claim)
		assert goals.len == 1, program.skipped.str()
		results << check(goals[0], config)!.status == .proved
	}
	assert results[0] == results[1]
	return results[0]
}

const reader_source = 'struct Reader {
	text string
mut:
	pos int
}
fn claims(s Reader) { assert s.pos >= 0 }
'

fn test_a_position_that_only_grows_is_never_negative() {
	config := private_config() or { return }
	for body in [
		'',
		'fn (mut s Reader) next() { s.pos++ }',
		'fn (mut s Reader) skip() { s.pos += 2; s.pos += s.text.len }',
		'fn (mut s Reader) reset() { s.pos = 0; s.pos = 3 * (1 + 2) }',
		'fn make(text string) Reader { return Reader{ text: text, pos: 0 } }',
		'fn make(text string) &Reader { return &Reader{ text: text, pos: text.len } }',
		'struct Other { mut: at int }; fn (mut o Other) back() { o.at-- }',
		'fn read(s Reader) int { before := s.pos - 1; return before }',
		'union Bits { mut: a f64 b [2]u32 }',
		'fn address(s &Reader) u64 { return u64(voidptr(s)) }',
		'fn decode(text string) int { return text.len }; fn run() int { return decode("a") }',
		'fn none() &Reader { return &Reader(unsafe { nil }) }',
	] {
		assert is_never_negative([store_file(reader_source + body)], config)!, body
	}
}

fn test_writes_that_can_make_a_field_negative() {
	config := private_config() or { return }
	for body in [
		'fn (mut s Reader) back() { s.pos-- }',
		'fn (mut s Reader) back() { s.pos -= 1 }',
		'fn (mut s Reader) back() { s.pos += -1 }',
		'fn (mut s Reader) set(n int) { s.pos = n }',
		'fn (mut s Reader) set(n int) { if n > 3 { for { s.pos = n - 1 } } }',
		'fn (mut s Reader) add(n int) { s.pos += n }',
		'fn (mut s Reader) set(n int) { mut a := 0; a, s.pos = 1, n; println(a) }',
		'fn two() (int, int) { return 1, -1 }; fn (mut s Reader) set() { _, s.pos = two() }',
		'fn make(n int) Reader { return Reader{ pos: n } }',
		'fn make(s Reader) Reader { return Reader{ ...s, pos: -1 } }',
		'fn make(n int) Reader { return Reader{"", n} }',
		'type Same = Reader; fn make(n int) Same { return Same{"", n} }',
		'fn (mut s Reader) leak() { mut p := &s.pos; unsafe { *p = -1 } }',
		'fn (mut s Reader) leak() { mut p := &int(voidptr(s)); unsafe { *p = -1 } }',
		'fn take(p voidptr) &Reader { return unsafe { &Reader(p) } }',
		'fn C.fill(voidptr); fn (mut s Reader) fill() { C.fill(s) }',
		'fn (mut s Reader) fill() { unsafe { vmemset(s, 255, 4) } }',
		'fn set[T](mut x T, n int) { x.pos = n }',
		r'fn clear[T](mut x T) { $for f in T.fields { $if f.typ is int { x.$(f.name) = -1 } } }',
		'union Both { mut: a i64 b Reader }',
		'import json; fn load(text string) !Reader { return json.decode(Reader, text) }',
		'import json { decode }; fn load(text string) !Reader { return decode(Reader, text) }',
		'struct Other { mut: pos int }; fn (mut o Other) back() { o.pos-- }',
	] {
		assert !is_never_negative([store_file(reader_source + body)], config)!, body
	}
}

fn test_declarations_that_allow_other_writes() {
	config := private_config() or { return }
	for declaration in [
		'pub struct Reader { mut: pos int }',
		'struct Reader { pub mut: pos int }',
		'struct Reader { pub: pos int }',
		'struct Reader { mut: pos int = -1 }',
		'struct Reader { __global: pos int }',
	] {
		assert !is_never_negative([
			store_file(declaration + ' fn claims(s Reader) { assert s.pos >= 0 }'),
		], config)!, declaration
	}
}

// V accepts literals that are too large for these types, and they wrap around.
fn test_narrow_fields_can_wrap_around() {
	config := private_config() or { return }
	for field in ['i8', 'i16'] {
		narrow := reader_source.replace('pos int', 'pos ' + field)
		for body in ['', 'fn (mut s Reader) set() { s.pos = 65535 }'] {
			assert !is_never_negative([store_file(narrow + body)], config)!, field + body
		}
	}
	for field in ['i32', 'i64', 'isize'] {
		wide := reader_source.replace('pos int', 'pos ' + field)
		assert is_never_negative([store_file(wide + 'fn (mut s Reader) next() { s.pos++ }')], config)!, field
	}
}

fn test_other_modules_and_missing_files() {
	config := private_config() or { return }
	store := store_file(reader_source)
	// Another module has its own fields of that name, but a generic function or an
	// interface there can get a `Reader`.
	for source, expected in {
		'struct Own { mut: pos int }; fn (mut o Own) back() { o.pos-- }': true
		'pub fn back[T](mut x T) { x.pos = -1 }':                         false
		'pub fn back[T](mut x T) { x.pos-- }':                            false
		'pub interface Moving { mut: pos int }':                          false
	} {
		other := SourceFile{
			file:        'other/other.v'
			module_name: 'other'
			source:      'module other\n' + source
		}
		assert is_never_negative([store, other], config)! == expected, source
	}
	// A second file of the module, with and without its source.
	second := SourceFile{
		file:        'store/back.v'
		module_name: 'store'
		source:      'module store\nfn (mut s Reader) back() { s.pos-- }'
	}
	assert !is_never_negative([store, second], config)!
	assert !is_never_negative([SourceFile{ ...store, is_partial: true }], config)!
	// The goals of other functions, such as the overflow of `s.pos++`, are not checked here.
	assert !is_never_negative([store], config, only: 'store.claims')!
}

// An addition that wraps around is still a goal that fails.
fn test_an_overflow_of_the_field_is_reported() {
	config := private_config() or { return }
	program := generate_sources([
		store_file(reader_source + 'fn (mut s Reader) next() { s.pos++ }'),
	], 64)!
	overflow := program.obligations.filter(it.description.contains('overflow'))
	assert overflow.len == 1
	assert check(overflow[0], config)!.status == .disproved
}
