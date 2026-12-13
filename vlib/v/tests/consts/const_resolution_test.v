import v.tests.testdata.c_interop

const playing = c_interop.Playback.playing

fn test_const_from_imported_enum() {
	state := playing
	assert dump(state.str()) == 'playing'
	assert dump(c_interop.Playback.playing) == c_interop.Playback.playing
	assert c_interop.Playback.playing.str() == 'playing'
	assert int(state) == 2
}

const first_const = 1000
const second_const = 2000

enum Test {
	example = first_const
}

fn test_const_as_enum_value() {
	a := Test.example
	dump(Test.example)
	assert a == unsafe { Test(1000) }
	assert Test.example == unsafe { Test(1000) }
}
