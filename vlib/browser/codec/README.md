# browser.codec

WebCodecs helpers.

- `video_codec_string` and `audio_codec_string` map short names to WebCodecs codec strings.
- `video_encoder_supported` and `audio_encoder_supported` return browser promises resolving to
  booleans.
- `codec_then_supported` attaches a boolean callback.

The mapping helpers use V string matching, which the current V3 JavaScript backend cannot lower.
In browser code, pass the WebCodecs codec string directly (for example `"vp8"`).
