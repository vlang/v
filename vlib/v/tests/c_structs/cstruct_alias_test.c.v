#include "@VMODROOT/cstruct.h"
#include "@VEXEROOT/vlib/v/tests/testdata/c_escaped_fields.h"

struct C.TestAlias {
}

type Foo = C.TestAlias

fn call() ?Foo {
	return Foo{}
}

fn test_main() {
	a := call()
	assert a?.str() == 'Foo(C.TestAlias{})'
}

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
