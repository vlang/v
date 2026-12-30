module types

import v.parser
import v.pref

fn channel_init_errors(source string) []TypeError {
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_text('channel_init.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	return tc.errors
}

fn test_channel_initializer_checks_fields_and_capacity() {
	for field, expected in {
		'len: 3':            'wrong field `len`, expecting `cap`'
		'cap: (-4) / 2':     'channel cap can not be negative'
		'cap: int(i16(-1))': 'channel cap can not be negative'
		'cap: i16(-1)':      'channel cap can not be negative'
		'cap: -1':           'channel cap can not be negative'
		'cap: 1-2':          'channel cap can not be negative'
		'cap: true':         'channel cap must be an integer'
		'cap: 1.5':          'channel cap must be an integer'
	} {
		errors := channel_init_errors('module main
fn main() {
 _ = chan int{${field}}
}
')
		assert errors.len == 1, errors.str()
		assert errors[0].msg.contains(expected), errors.str()
	}
}

fn test_channel_initializer_accepts_integer_capacities() {
	errors := channel_init_errors('module main
type Capacity = int
const n = -10
const slots = int(~u32(0xfffffffe))
fn make_channels(n int) {
 _ = chan int{}
 _ = chan string{cap: 0}
 _ = chan int{cap: n + 1}
 _ = chan int{cap: n}
 _ = chan int{cap: Capacity(2)}
 _ = chan int{cap: slots}
 _ = chan int{cap: int(~u32(0xfffffffe))}
}
fn main() {
 make_channels(3)
}
')
	assert errors.len == 0, errors.str()
}
