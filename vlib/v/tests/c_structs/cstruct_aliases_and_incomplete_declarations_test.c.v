#include "@VMODROOT/cstruct.h"
#include "@VEXEROOT/vlib/v/tests/testdata/c_escaped_fields.h"
#include "@VMODROOT/opaque_handle.h"
#include "@VMODROOT/opaque_pgconn.h"
#include "@VMODROOT/partial.h"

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

@[typedef]
pub struct C.OpaqueHandle {}

fn C.opaque_handle_get() &C.OpaqueHandle
fn C.opaque_handle_value(h &C.OpaqueHandle) int

pub type OpaqueHandle = C.OpaqueHandle

const opaque_handle = C.opaque_handle_get()
const opaque_alias_handle = unsafe { &OpaqueHandle(C.opaque_handle_get()) }

struct OpaqueUser[T] {
mut:
	value T
	seen  voidptr
}

fn (mut u OpaqueUser[T]) set_handle(h &OpaqueHandle) int {
	u.seen = voidptr(h)
	return C.opaque_handle_value(h)
}

struct OpaqueRawUser {}

fn (u OpaqueRawUser) handle_ptr(h &C.OpaqueHandle) voidptr {
	return voidptr(h)
}

// A pointer const must be passed as the pointer itself, not as the address of
// a copy of its target, which is an incomplete C type here (issue #28949).
fn test_pointer_const_of_incomplete_c_typedef_passed_to_method_param() {
	mut u := OpaqueUser[int]{}
	assert u.set_handle(opaque_handle) == 42
	assert u.seen == voidptr(opaque_handle)
	assert u.set_handle(opaque_alias_handle) == 42
	assert u.seen == voidptr(opaque_alias_handle)
	assert OpaqueRawUser{}.handle_ptr(opaque_handle) == voidptr(opaque_handle)
}

@[typedef]
struct C.PGconn {}

struct DB {
	conn &C.PGconn = unsafe { nil }
}

struct OptionalDB {
	conn ?&C.PGconn
}

fn test_auto_str_for_opaque_c_typedef_ptr_field() {
	db := DB{
		conn: unsafe { &C.PGconn(malloc(1)) }
	}
	assert dump('${db}') == 'DB{
    conn: &C.PGconn{}
}'
}

fn test_auto_str_for_optional_opaque_c_typedef_ptr_field() {
	db := OptionalDB{
		conn: unsafe { &C.PGconn(malloc(1)) }
	}
	assert dump('${db}') == 'OptionalDB{
    conn: &Option(C.PGconn{})
}'
}

// The V-side declaration of a C struct is descriptive and may be partial or
// inexact: `bogus` does not exist in the real C struct. Init literals must not
// emit initializers for fields the user did not set (issue #27793).
struct C.PartialDecl {
	x     int
	y     i64
	bogus int
}

fn test_c_struct_init_literal_ignores_unset_fields() {
	a := C.PartialDecl{
		x: 42
	}
	b := C.PartialDecl{}
	assert a.x == 42
	assert a.y == 0
	assert b.x == 0
	assert b.y == 0
}
