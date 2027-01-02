module types

import v.parser
import v.pref

fn array_init_errors(source string) []TypeError {
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_text('array_init.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	return tc.errors
}

fn test_array_initializer_rejects_negative_const_len_and_cap() {
	for field, expected in {
		'len: size':          'array len can not be negative'
		'cap: size':          'array cap can not be negative'
		'len: diff':          'array len can not be negative'
		'cap: diff':          'array cap can not be negative'
		'len: -pos':          'array len can not be negative'
		'cap: -pos':          'array cap can not be negative'
		'len: size * 2':      'array len can not be negative'
		'cap: (-4) / 2':      'array cap can not be negative'
		'len: i16(-1)':       'array len can not be negative'
		'cap: int(i16(-1))':  'array cap can not be negative'
		'len: 1 - 2':         'array len can not be negative'
		'cap: -1':            'array cap can not be negative'
		'len: neg_i8':        'array len can not be negative'
	} {
		errors := array_init_errors('module main
const size = -2
const diff = 1 - 5
const pos = 2
const neg_i8 = i8(-1)
fn main() {
	_ = []int{${field}}
}
')
		assert errors.len == 1, '${field}: ${errors.str()}'
		assert errors[0].msg.contains(expected), '${field}: ${errors.str()}'
	}
}

fn test_aliased_array_initializer_rejects_negative_const_len_and_cap() {
	for field, expected in {
		'len: -2':       'array len can not be negative'
		'cap: -2':       'array cap can not be negative'
		'len: size':     'array len can not be negative'
		'cap: size * 2': 'array cap can not be negative'
	} {
		errors := array_init_errors('module main
type Ints = []int
const size = -2
fn main() {
	_ = Ints{${field}}
}
')
		assert errors.len == 1, '${field}: ${errors.str()}'
		assert errors[0].msg.contains(expected), '${field}: ${errors.str()}'
	}
}

fn test_array_initializer_accepts_non_negative_and_runtime_len_and_cap() {
	errors := array_init_errors('module main
type Ints = []int
type Capacity = int
const zero = 0
const pos = 4
const size = -10
const u = u32(5)
const slots = int(~u32(0xfffffffe))
fn make_arrays(size int, runtime_len int) {
	_ = []int{}
	_ = []int{len: 0}
	_ = []int{cap: 0}
	_ = []int{len: zero, cap: pos}
	_ = []int{len: -size}
	_ = []int{len: size}
	_ = []int{cap: size + 1}
	_ = []int{len: runtime_len, cap: runtime_len}
	_ = []int{len: Capacity(2), cap: u}
	_ = []int{len: slots}
	_ = []int{cap: int(~u32(0xfffffffe))}
	_ = []int{len: 2, init: -1}
	_ = Ints{len: pos, cap: pos}
	_ = Ints{len: size}
}
fn main() {
	n := -1
	if n > 0 {
		_ = []int{len: n}
		_ = []int{cap: n}
		_ = Ints{len: n}
	}
	_ = []int{len: -size}
	_ = []int{len: 2, init: size}
	make_arrays(3, n)
}
')
	assert errors.len == 0, errors.str()
}
