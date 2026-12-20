## Description

`sokol.audio` binds [sokol_audio](https://github.com/floooh/sokol), a
cross-platform audio playback API. `setup(desc)` starts an audio stream,
`push(frames, num_frames)` feeds it interleaved `f32` samples, and
`shutdown()` stops it. `query()` returns the current `C.saudio_desc`, while
`sample_rate()`, `channels()`, `buffer_frames()`, `expect()`, `is_valid()`,
`suspended()` and `user_data()` expose its state. `FNStreamingCB` and
`FnStreamingCBWithUserData` are callback types for streaming audio.

```v cgen
import sokol.audio

fn main() {
	println('${audio.sample_rate()} Hz, ${audio.channels()} channels')
}
```
