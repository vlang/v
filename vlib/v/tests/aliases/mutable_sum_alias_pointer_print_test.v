import os

type LoopValue = int | i64 | string
type LoopAlias = LoopValue

fn test_mutable_sum_alias_pointer_print() {
	mut capture := os.stdio_capture() or { panic(err) }
	// Take the address of the alias wrapper to exercise pointer elements.
	mut numbers := [unsafe { &LoopAlias(LoopValue(int(5))) }]
	for mut item in numbers {
		if mut item is int {
			println(item)
		}
	}
	mut words := [unsafe { &LoopAlias(LoopValue('five')) }]
	for mut word in words {
		if mut word is string {
			println(word)
		}
	}
	out, err := capture.finish()
	assert err.join('') == ''
	assert out.join('') == "LoopAlias(LoopValue(5))\nLoopAlias(LoopValue('five'))\n"
}
