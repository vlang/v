module types

import v.parser
import v.pref

fn channel_receive_default_errors(source string) []TypeError {
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_text('channel_receive_default.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	return tc.errors
}

fn test_channel_receive_defaults_must_match_the_element_type() {
	errors := channel_receive_default_errors("module main
fn main() {
 strings := chan string{cap: 1}
 _ = <-strings or { 0 }
 numbers := chan int{cap: 1}
 _ = <-numbers or { 'wrong' }
}
")
	assert errors.len == 2, errors.str()
	assert errors[0].msg.contains('`int literal`') && errors[0].msg.contains('`string`'), errors.str()
	assert errors[1].msg.contains('`string`') && errors[1].msg.contains('`int`'), errors.str()
}

fn test_channel_receive_default_accepts_values_and_exiting_branches() {
	errors := channel_receive_default_errors("module main
fn receive(ch chan string) string {
 return <-ch or { 'closed' }
}
fn main() {
 strings := chan string{cap: 1}
 _ = <-strings or { 'closed' }
 _ = <-strings or { return }
}
")
	assert errors.len == 0, errors.str()
}
