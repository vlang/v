// vtest build: !musl? && !self_ubuntu_musl_ci? // gg needs host X11/GL headers
module gg

import sokol.sapp

fn test_media_keys_reach_gg_from_sokol() {
	keys := [KeyCode.media_play_pause, .media_stop, .media_next, .media_previous, .media_rewind,
		.media_fast_forward]
	native := [sapp.KeyCode.media_play_pause, .media_stop, .media_next, .media_previous, .media_rewind,
		.media_fast_forward]
	codes := [int(C.SAPP_KEYCODE_MEDIA_PLAY_PAUSE), int(C.SAPP_KEYCODE_MEDIA_STOP),
		int(C.SAPP_KEYCODE_MEDIA_NEXT), int(C.SAPP_KEYCODE_MEDIA_PREVIOUS),
		int(C.SAPP_KEYCODE_MEDIA_REWIND), int(C.SAPP_KEYCODE_MEDIA_FAST_FORWARD)]
	mut ctx := Context{}
	for i, key in keys {
		assert int(key) == codes[i]
		assert int(native[i]) == codes[i]
		mut event := sapp.Event{
			type:      .key_down
			key_code:  native[i]
			modifiers: u32(sapp.Modifier.shift)
		}
		gg_event_fn(&event, &ctx)
		assert ctx.is_key_down(key)
		assert ctx.key_modifiers.has(.shift)
		assert !ctx.key_repeat
		event.key_repeat = true
		gg_event_fn(&event, &ctx)
		assert ctx.key_repeat
		event.type = .key_up
		event.key_repeat = false
		gg_event_fn(&event, &ctx)
		assert !ctx.is_key_down(key)
		assert !ctx.key_repeat
	}
}
