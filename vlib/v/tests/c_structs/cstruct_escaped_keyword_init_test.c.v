#include "@VEXEROOT/vlib/v/tests/testdata/c_escaped_fields.h"

import os

@[typedef]
struct C.EscapedFieldRecord {
pub mut:
	type u32
}

type KeywordRecord = C.EscapedFieldRecord

struct EmbeddedKeywordRecord {
	C.EscapedFieldRecord
}

struct VEscapedKeywordPart {
mut:
	@type int
}

struct MixedEscapedKeywordRecord {
	VEscapedKeywordPart
	C.EscapedFieldRecord
}

struct PlainKeywordPart {
	type string
}

struct MixedKeywordRecord {
	PlainKeywordPart
	C.EscapedFieldRecord
}

fn test_escaped_keyword_matches_a_native_field_declared_without_escape() {
	mut value := C.EscapedFieldRecord{ @type: 42 }
	assert value.@type == 42
	value.@type = 7
	assert value.@type == 7
	alias := KeywordRecord{ @type: 9 }
	assert alias.@type == 9
}

fn test_escaped_keyword_initializes_promoted_native_field() {
	value := EmbeddedKeywordRecord{ @type: 42 }
	assert value.EscapedFieldRecord.@type == 42
}

fn test_exact_promoted_v_field_precedes_plain_c_keyword_field() {
	value := MixedEscapedKeywordRecord{ @type: 59 }
	assert value.VEscapedKeywordPart.@type == 59
	assert value.EscapedFieldRecord.@type == 0
}

fn test_exact_promoted_escaped_v_field_precedes_c_fallback() {
	mut value := MixedEscapedKeywordRecord{ @type: 59 }
	assert value.@type == 59
	assert value.VEscapedKeywordPart.@type == 59
	assert value.EscapedFieldRecord.@type == 0
	value.@type = 61
	assert value.VEscapedKeywordPart.@type == 61
	assert value.EscapedFieldRecord.@type == 0
}

fn test_escaped_c_fallback_uses_the_c_owner_with_a_plain_v_sibling() {
	mut value := MixedKeywordRecord{ @type: u32(67) }
	assert value.EscapedFieldRecord.@type == 67
	assert value.@type == 67
	assert value.PlainKeywordPart.type == ''
	value.@type = 71
	assert value.EscapedFieldRecord.@type == 71
	assert value.PlainKeywordPart.type == ''
}

fn test_escaped_keyword_field_diagnostics() {
	dir := os.join_path(os.vtmp_dir(), 'v3_escaped_keyword_fields_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'native_init.c.v'), '#include "@VEXEROOT/vlib/v/tests/testdata/c_escaped_fields.h"
@[typedef]
struct C.EscapedFieldRecord {
pub mut:
	type u32
}
struct VPart {
mut:
	type string
}
struct NativeWrapper {
	VPart
	C.EscapedFieldRecord
}
fn invalid_native_init() { _ := NativeWrapper{ @type: "text" } }
')!
	os.write_file(os.join_path(dir, 'plain_access.v'), 'struct S { type int }
fn invalid_plain_access() { s := S{type: 1}; _ := s.@type }
')!
	os.write_file(os.join_path(dir, 'promoted_init.v'), 'struct C.Record { type u32 }
struct PlainPart { type string }
struct PromotedWrapper {
	PlainPart
	C.Record
}
fn invalid_promoted_init() { _ := PromotedWrapper{ @type: "text" } }
')!
	os.write_file(os.join_path(dir, 'main.v'),
		'fn main() { invalid_native_init(); invalid_plain_access(); invalid_promoted_init() }\n')!
	result := os.exec([@VEXE, '-check', dir])
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines().filter(it.contains(': error: '))
	assert diagnostics.any(it.contains('native_init.c.v:')
		&& it.contains('expected `u32`, not `string`')), result.output
	assert diagnostics.any(it.contains('plain_access.v:')
		&& it.contains('no field named `@type`')), result.output
	assert diagnostics.any(it.contains('promoted_init.v:')
		&& it.contains('expected `u32`, not `string`')), result.output
}
