// vtest vflags: -ownership -gc none
// A string without an owner, such as an interpolation or a literal, stays usable after a closure
// captured it, other closures can capture it too, and a closure can give it away. So neither a
// closure nor a later assignment may free it (#38930).

type Text = string

struct Item {
	name string
	tags []string
}

struct Holder {
mut:
	name string
}

fn check_loop(round int) {
	text := 'r${round}'
	for k in 0 .. 5 {
		cb := fn [text, k] () int {
			return text.len + k
		}
		assert cb() == 2 + k
	}
	assert text == 'r${round}'
}

fn test_capture_in_a_loop() {
	for round in 0 .. 9 {
		check_loop(round)
	}
}

fn test_closures_share_the_string() {
	n := 7
	text := 'r${n}'
	first := fn [text] () voidptr {
		return voidptr(text.str)
	}
	second := fn [text] () voidptr {
		return voidptr(text.str)
	}
	assert first() == voidptr(text.str)
	assert second() == voidptr(text.str)
	assert text == 'r7'
}

fn test_conditional_and_uncalled_closures() {
	n := 1
	text := 'r${n}'
	for k in 0 .. 6 {
		if k % 2 == 0 {
			continue
		}
		cb := fn [text] () int {
			return text.len
		}
		if k == 3 {
			assert cb() == 2
		}
	}
	assert text == 'r1'
}

fn param_lengths(text string) int {
	mut n := 0
	for _ in 0 .. 3 {
		cb := fn [text] () int {
			return text.len
		}
		n += cb()
	}
	return n
}

fn test_captured_parameter_stays_with_the_caller() {
	n := 2
	text := 'r${n}'
	assert param_lengths(text) == 6
	assert param_lengths(text) == 6
	assert text == 'r2'
}

fn make_getter(n int) fn () string {
	text := 'r${n}'
	return fn [text] () string {
		return 'got ${text}'
	}
}

fn call(f fn () int) int {
	return f()
}

fn test_closures_that_leave_the_loop() {
	n := 3
	text := 'r${n}'
	mut stored := []fn () int{}
	mut threads := []thread int{}
	for _ in 0 .. 3 {
		stored << fn [text] () int {
			return text.len
		}
		threads << spawn fn [text] () int {
			return text.len
		}()
		assert call(fn [text] () int {
			return text.len
		}) == 2
		assert call(|| text.len) == 2
	}
	mut total := 0
	for f in stored {
		total += f()
	}
	for t in threads {
		total += t.wait()
	}
	assert total == 12
	assert text == 'r3'
	getter := make_getter(n)
	assert getter() == 'got r3'
	assert getter() == 'got r3'
}

fn test_nested_closures() {
	n := 4
	text := 'r${n}'
	for _ in 0 .. 2 {
		outer := fn [text] () int {
			inner := fn [text] () int {
				return text.len
			}
			return inner() + inner()
		}
		assert outer() == 4
		assert outer() == 4
	}
	assert text == 'r4'
}

fn test_reassigned_after_the_capture() {
	n := 5
	mut text := 'r${n}'
	cb := fn [text] () string {
		return 'kept ${text}'
	}
	text = 'other${n}'
	assert cb() == 'kept r5'
	assert text == 'other5'
	for k in 0 .. 3 {
		in_loop := fn [text] () int {
			return text.len
		}
		text = 'q${k}'
		assert in_loop() == if k == 0 { 6 } else { 2 }
	}
	assert text == 'q2'
}

fn test_mut_capture_changes_only_its_copy() {
	n := 6
	mut text := 'r${n}'
	for _ in 0 .. 2 {
		cb := fn [mut text] () int {
			text += 'x'
			return text.len
		}
		assert cb() == 3
		assert cb() == 4
	}
	assert text == 'r6'
}

fn test_option_and_alias_of_a_string() {
	n := 8
	maybe := ?string('r${n}')
	text := Text('t${n}')
	for _ in 0 .. 3 {
		cb := fn [maybe, text] () int {
			value := maybe or { return -1 }
			return value.len + text.len
		}
		assert cb() == 4
	}
	assert maybe or { '' } == 'r8'
	assert text == 't8'
}

// New strings take the storage of a string that was freed too early.
fn take_freed_storage() {
	for i in 0 .. 20 {
		other := 'o${i}'
		assert other.len > 1
	}
}

fn returned_literal() string {
	text := 'abc'
	cb := fn [text] () string {
		return text
	}
	return cb()
}

fn returned_string(n int) string {
	text := 'r${n}'
	cb := fn [text] () string {
		return if text.len > 1 { text } else { 'none' }
	}
	return cb()
}

fn returned_param(text string) string {
	return fn [text] () string {
		return text
	}()
}

fn returned_slice(n int) string {
	text := 'r${n}bc'
	cb := fn [text] () string {
		return text[1..]
	}
	return cb()
}

fn returned_item(n int) Item {
	text := 'r${n}'
	cb := fn [text] () Item {
		return Item{
			name: text
			tags: [text, 'b']
		}
	}
	first := cb()
	assert first.name == 'r${n}'
	return cb()
}

fn returned_nested(n int) string {
	text := 'r${n}'
	cb := fn [text] () string {
		inner := fn [text] () string {
			return text
		}
		return inner()
	}
	return cb()
}

fn returned_map_results(n int) []string {
	text := 'r${n}'
	return [1, 2].map(fn [text] (x int) string {
		return text
	})
}

fn test_captured_string_is_returned() {
	for n in 1 .. 4 {
		literal := returned_literal()
		text := returned_string(n)
		param := returned_param('p${n}')
		literal_param := returned_param('lit')
		slice := returned_slice(n)
		item := returned_item(n)
		nested := returned_nested(n)
		results := returned_map_results(n)
		take_freed_storage()
		assert literal == 'abc'
		assert text == 'r${n}'
		assert param == 'p${n}'
		assert literal_param == 'lit'
		assert slice == '${n}bc'
		assert item.name == 'r${n}'
		assert item.tags == ['r${n}', 'b']
		assert nested == 'r${n}'
		assert results == ['r${n}', 'r${n}']
	}
}

fn nested_getter(text string) fn () fn () string {
	return fn [text] () fn () string {
		return fn [text] () string {
			return text
		}
	}
}

fn nested_option_getter(text ?string) fn () fn () string {
	return fn [text] () fn () string {
		return fn [text] () string {
			value := text or { return 'none' }
			return '<${value}>'
		}
	}
}

fn nested_alias_getter(text Text) fn () fn () string {
	return fn [text] () fn () string {
		return fn [text] () string {
			return '<${text}>'
		}
	}
}

fn deep_getter(text string) fn () fn () fn () string {
	return fn [text] () fn () fn () string {
		return fn [text] () fn () string {
			return fn [text] () string {
				return text
			}
		}
	}
}

fn nested_mut_getter(param string) fn () fn () string {
	mut text := param
	return fn [mut text] () fn () string {
		text += '+'
		return fn [mut text] () string {
			text += '-'
			return '<${text}>'
		}
	}
}

// The caller frees its string when it assigns a new one, so a nested closure, which can be used
// after that, needs a copy of the string.
fn test_nested_closure_outlives_the_string_of_a_parameter() {
	for n in 0 .. 3 {
		mut text := 'r${n}'
		get := nested_getter(text)()
		text = 'other${n}'
		take_freed_storage()
		mut result := get()
		assert result == 'r${n}'
		// The result does not take the string away from the closure.
		result = 'new${n}'
		take_freed_storage()
		assert get() == 'r${n}'
		assert text == 'other${n}'
	}
}

fn test_nested_closure_outlives_the_string_of_a_local_alias() {
	for n in 0 .. 3 {
		mut text := 'r${n}'
		same := text
		outer := fn [same] () fn () string {
			return fn [same] () string {
				return '<${same}>'
			}
		}
		get := outer()
		text = 'other${n}'
		take_freed_storage()
		assert get() == '<r${n}>'
		assert text == 'other${n}'
	}
}

fn test_nested_closure_outlives_an_option_string() {
	for n in 0 .. 3 {
		mut text := ?string('r${n}')
		get := nested_option_getter(text)()
		get_none := nested_option_getter(?string(none))()
		text = 'other${n}'
		take_freed_storage()
		assert get() == '<r${n}>'
		assert get() == '<r${n}>'
		assert get_none() == 'none'
	}
}

fn test_nested_closure_outlives_a_string_of_an_alias_type() {
	for n in 0 .. 3 {
		mut text := Text('r${n}')
		get := nested_alias_getter(text)()
		text = Text('other${n}')
		take_freed_storage()
		assert get() == '<r${n}>'
	}
}

fn test_deeper_and_mut_nested_closures_outlive_the_string() {
	for n in 0 .. 3 {
		mut text := 'r${n}'
		get := deep_getter(text)()()
		get_mut := nested_mut_getter(text)()
		text = 'other${n}'
		take_freed_storage()
		assert get() == 'r${n}'
		assert get_mut() == '<r${n}+->'
		assert get_mut() == '<r${n}+-->'
	}
}

fn store_name(mut holder Holder, n int) {
	text := 'r${n}'
	for _ in 0 .. 2 {
		cb := fn [text, mut holder] () {
			holder.name = text
		}
		cb()
	}
	assert text == 'r${n}'
}

fn test_captured_string_is_stored() {
	for n in 1 .. 4 {
		mut kept := ''
		mut list := []string{}
		mut names := map[string]string{}
		ch := chan string{cap: 2}
		if n > 0 {
			text := 'r${n}'
			send := fn [text, ch] () {
				ch <- text
			}
			send()
			send()
			read := fn [text] () string {
				return text
			}
			kept = read()
			kept = read()
			list << read()
			list << read()
			names['a'] = read()
			names['b'] = read()
		}
		mut holder := Holder{}
		store_name(mut holder, n)
		take_freed_storage()
		assert kept == 'r${n}'
		assert list == ['r${n}', 'r${n}']
		assert names['a'] == 'r${n}'
		assert names['b'] == 'r${n}'
		first := <-ch
		second := <-ch
		assert first == 'r${n}'
		assert second == 'r${n}'
	}
}

fn test_struct_that_also_holds_the_string_is_freed_first() {
	n := 9
	text := 'r${n}'
	cb := fn [text] () string {
		return text
	}
	if n > 0 {
		item := Item{
			name: text
		}
		assert item.name == 'r9'
	}
	take_freed_storage()
	assert cb() == 'r9'
	assert text == 'r9'
}

@[manualfree]
fn manual_captures(n int) string {
	text := 'r${n}'
	for _ in 0 .. 3 {
		cb := fn [text] () int {
			return text.len
		}
		assert cb() == 2
	}
	first := fn [text] () int {
		return text.len
	}
	second := fn [text] () u8 {
		return text[0]
	}
	assert first() == 2
	assert second() == `r`
	return text
}

fn test_manualfree_function() {
	for n in 1 .. 4 {
		text := manual_captures(n)
		take_freed_storage()
		assert text == 'r${n}'
	}
}
