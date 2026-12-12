module main

import arrays
import v.tests.testdata.generic_call_inputs

enum EventType {
	message
	reaction
	unknown
}

struct ResponseStub {
	etyp EventType
}

type EventInput = int | string

fn count_messages(events []EventInput) !int {
	return if events.len > 0 {
		arrays.fold(events, 0, fn (acc int, a EventInput) int {
			typ := generic_call_inputs.lookup[ResponseStub](a as string, {
				'message':  ResponseStub{.message}
				'reaction': ResponseStub{.reaction}
			}) or { ResponseStub{.unknown} }.etyp
			res := match typ {
				.message { 1 }
				.reaction { 2 }
				else { none }
			}

			if r := res {
				return acc + r
			}
			return acc
		})
	} else {
		error('empty')
	}
}

fn test_fix_issue_26498() {
	events := [
		EventInput('message'),
		EventInput('reaction'),
		EventInput('missing'),
	]
	assert count_messages(events)! == 3
}

struct TestA {
	aa int
}

fn test_anonymous_functions_with_array_literals() {
	func := fn () int {
		arr := []TestA{}
		return arr.len
	}
	assert func() == 0

	func2 := fn () int {
		arr := []TestA{}
		return arr.len
	}
	assert func2() == 0
}
