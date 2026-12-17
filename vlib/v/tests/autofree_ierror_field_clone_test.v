// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree -gc none
// An error type without a clone() method is copied field by field, so an IError can be
// copied out of a struct field or an array, and the copy owns its own storage.
import io

struct Detail {
	hint string
	tags []string
}

struct ParseError {
	Error
	line   int
	text   string
	near   ?string
	detail Detail
	codes  [2]string
}

fn describe(err IError) string {
	if err is ParseError {
		near := err.near or { '' }
		codes := err.codes[0] + err.codes[1]
		return '${err.line}: ${err.text} ${near} ${err.detail.hint} ${err.detail.tags} ${codes}'
	}
	return err.msg()
}

struct Conn {
mut:
	last_err IError = none
	warnings []IError
}

fn (mut c Conn) run() ! {
	if c.last_err !is none {
		return c.last_err
	}
}

fn parse_error(n int) IError {
	return ParseError{
		line:   n
		text:   't'.repeat(n)
		near:   'n'.repeat(n)
		detail: Detail{
			hint: 'h'.repeat(n)
			tags: ['a'.repeat(n), 'b'.repeat(n)]
		}
		codes:  ['c'.repeat(n), 'd'.repeat(n)]!
	}
}

fn copies(n int) ([]IError, string) {
	mut c := Conn{}
	c.warnings << error('careful'.repeat(n))
	c.warnings << parse_error(n)
	saved := c.warnings.clone()
	c.last_err = parse_error(n + 1)
	mut msg := ''
	c.run() or { msg = describe(err) }
	return saved, msg
}

fn test_an_error_without_clone_is_copied_field_by_field() {
	for _ in 0 .. 3 {
		saved, msg := copies(2)
		assert saved.len == 2
		assert describe(saved[0]) == 'carefulcareful'
		assert describe(saved[1]) == "2: tt nn hh ['aa', 'bb'] ccdd"
		assert msg == "3: ttt nnn hhh ['aaa', 'bbb'] cccddd"
	}
}

fn test_a_vlib_error_without_clone_can_be_kept() {
	mut c := Conn{}
	c.last_err = io.NotExpected{}
	mut kept := false
	c.run() or { kept = err is io.NotExpected }
	assert kept
}

// Two fields of the same struct type are both checked, rather than the second being taken
// for a struct that contains itself.
struct Name {
	schema string
	table  string
}

struct ConstraintError {
	Error
	constraint Name
	table      Name
}

fn names(err IError) string {
	if err is ConstraintError {
		return '${err.constraint.schema}.${err.constraint.table} on ${err.table.schema}.${err.table.table}'
	}
	return ''
}

fn constraint_error(n int) IError {
	return ConstraintError{
		constraint: Name{'s'.repeat(n), 'c'.repeat(n)}
		table:      Name{'s'.repeat(n), 't'.repeat(n)}
	}
}

fn test_an_error_with_two_fields_of_the_same_struct_is_copied() {
	mut c := Conn{}
	c.warnings << constraint_error(2)
	saved := c.warnings.clone()
	c.warnings = []IError{}
	assert names(saved[0]) == 'ss.cc on ss.tt'
}

// A shared field is a handle, so the copy shares it with the original.
struct SharedError {
	Error
	name  string
	items shared []string
}

fn shared_items(err IError) string {
	if err is SharedError {
		items := rlock err.items {
			err.items.join(',')
		}
		return '${err.name}: ${items}'
	}
	return ''
}

fn shared_error(n int) IError {
	return SharedError{
		name:  'n'.repeat(n)
		items: ['a'.repeat(n)]
	}
}

fn add_shared_item(err IError, item string) {
	if err is SharedError {
		lock err.items {
			err.items << item
		}
	}
}

fn test_an_error_with_a_shared_field_keeps_the_handle() {
	mut c := Conn{}
	c.warnings << shared_error(2)
	saved := c.warnings.clone()
	add_shared_item(c.warnings[0], 'b'.repeat(2))
	c.warnings = []IError{}
	assert shared_items(saved[0]) == 'nn: aa,bb'
}

// Fields whose names are C keywords are cloned through their C names.
struct KeywordInner {
	long  string
	short []string
}

struct KeywordError {
	Error
	auto   string
	signed KeywordInner
}

fn (e KeywordError) msg() string {
	return '${e.auto} ${e.signed.long} ${e.signed.short}'
}

fn keyword_error(n int) IError {
	return KeywordError{
		auto:   'a'.repeat(n)
		signed: KeywordInner{
			long:  'l'.repeat(n)
			short: ['s'.repeat(n)]
		}
	}
}

fn test_an_error_with_c_keyword_fields_is_copied() {
	mut c := Conn{}
	c.warnings << keyword_error(2)
	saved := c.warnings.clone()
	c.warnings = []IError{}
	assert saved[0].msg() == "aa ll ['ss']"
	c.last_err = keyword_error(3)
	mut msg := ''
	c.run() or { msg = err.msg() }
	assert msg == "aaa lll ['sss']"
}
