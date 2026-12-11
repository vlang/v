module main

import os

fn c_char_pointer_check(name string, files map[string]string) os.Result {
	root := os.join_path(os.vtmp_dir(), 'c_char_pointer_${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	for file, source in files {
		os.write_file(os.join_path(root, file), source) or { panic(err) }
	}
	return os.exec([@VEXE, '-nocolor', '-check', root])
}

@[unsafe]
fn test_c_calls_accept_character_pointers_of_the_same_depth() {
	result := c_char_pointer_check('args', {
		'main.v': 'module main
fn C.strtol(s &char, endptr &&char, base i32) i64
fn main() {
	mut buf := [8]i8{}
	signed := unsafe { &buf[0] }
	unsigned := &u8(signed)
	mut end := &i8(unsafe { nil })
	_ = C.strlen(signed)
	_ = C.strlen(unsigned)
	_ = C.strtol(signed, &end, 10)
}
'
	})
	assert result.exit_code == 0, result.output
}

const c_char_pointer_store_source = "struct Holder {
mut:
	data &i8 = unsafe { nil }
}
fn store(mut holder Holder, text &i8) {
	holder.data = C.strdup(text)
}
fn check_store() {
	mut holder := Holder{}
	store(mut holder, &i8(c'x'))
}
"

@[unsafe]
fn test_translated_code_stores_character_pointer_results() {
	translated := c_char_pointer_check('translated', {
		'main.v': '@[translated]\nmodule main\n' + c_char_pointer_store_source +
			'\nfn main() { check_store() }\n'
	})
	assert translated.exit_code == 0, translated.output
}

const c_char_pointer_typed_source = "type SignedChars = &i8
struct TypedHolder { data SignedChars }
fn duplicate(text &i8) &i8 { return C.strdup(text) }
fn accept(text &i8) { _ = text }
fn accept_pointer_slot(slot &&i8) { _ = slot }
fn check_typed_values() {
	text := C.strdup(c'x')
	holder := TypedHolder{data: text}
	accept(text)
	accept_pointer_slot(&text)
	values := [&i8(c'x'), text]
	mut appended := []&i8{}
	appended << text
	mapping := {'x': &i8(c'x'), 'y': text}
	_ = duplicate(&i8(c'x'))
	_ = holder
	_ = values
	_ = mapping
}
"

fn test_translated_character_pointers_in_typed_value_contexts() {
	translated := c_char_pointer_check('translated_values', {
		'main.c.v': '@[translated]\nmodule main\n' + c_char_pointer_typed_source +
			'\nfn main() { check_typed_values() }\n'
	})
	assert translated.exit_code == 0, translated.output
}

fn test_c_character_pointer_conversions_reject_incompatible_types() {
	result := c_char_pointer_check('invalid', {
		'main.v':             'fn main() {
	check_other_pointers()
	check_store()
	check_typed_values()
}
'
		'other_pointers.v':   'module main
fn check_other_pointers() {
	mut words := [4]i16{}
	mut buf := [8]i8{}
	signed := unsafe { &buf[0] }
	_ = C.strlen(unsafe { &words[0] })
	_ = C.strlen(&signed)
}
'
		'plain_store.v':      'module main\n' + c_char_pointer_store_source
		'plain_values.c.v':   'module main\n' + c_char_pointer_typed_source
		'translated_other.v': '@[translated]
module main
fn different_depth(text &char) &&i8 { return text }
fn different_base(text &char) &i16 { return text }
fn different_wrapper(text ?&char) ?&i8 { return text }
'
	})
	assert result.exit_code != 0, result.output
	errors := result.output.split_into_lines().filter(it.contains(': error: '))
	for file, messages in {
		'other_pointers.v':   [
			'cannot use `&i16` as `&char` in argument 1 to `C.strlen`',
			'cannot use `&&i8` as `&char` in argument 1 to `C.strlen`',
		]
		'plain_store.v':      ['cannot assign to `holder.data`: expected `&i8`, not `&char`']
		'plain_values.c.v':   ['cannot use `&char` as type `&i8` in return argument',
			'field `data`: expected `SignedChars`, not `&char`',
			'cannot use `&char` as `&i8` in argument 1 to `accept`']
		'translated_other.v': ['cannot use `&char` as type `&&i8` in return argument',
			'cannot use `&char` as type `&i16` in return argument',
			'cannot use `?&char` as type `?&i8` in return argument']
	} {
		for message in messages {
			assert errors.any(it.contains('${file}:') && it.contains(message)), '${message}\n${result.output}'
		}
	}
}
