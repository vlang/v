module main

import conditional_boxes

type ConditionalBox[T] = []T
type ConditionalBoxes[T] = []T

struct Point {
	id int
}

@[manualfree]
fn check_conditional_returns() {
	for first in [true, false] {
		item := Point{ id: 7 }
		box := if first {
			conditional_boxes.make(item)
		} else {
			conditional_boxes.make(Point{ id: 9 })
		}
		assert box.value.id == if first { 7 } else { 9 }
		assert box.marker == 41
		boxes := if first {
			conditional_boxes.many(item)
		} else {
			conditional_boxes.many(Point{ id: 9 })
		}
		defer {
			unsafe { boxes.free() }
		}
		assert boxes[0].value.id == if first { 7 } else { 9 }
		assert boxes[0].marker == 41
		text := if first { conditional_boxes.make('left') } else { conditional_boxes.make('right') }
		assert text.value == if first { 'left' } else { 'right' }
	}
}
