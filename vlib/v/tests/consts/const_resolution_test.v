import v.tests.testdata.c_interop

const playing = c_interop.Playback.playing

fn test_main() {
	state := playing
	assert dump(state.str()) == 'playing'
	assert dump(c_interop.Playback.playing) == c_interop.Playback.playing
	assert c_interop.Playback.playing.str() == 'playing'
	assert int(state) == 2
}
