module codec

import browser.internal.jsvalue as _

fn install_codec_helpers() {
	JS.eval('globalThis.__vbrowser_codec_video_supported = (codec) => { if (typeof VideoEncoder === "undefined") return Promise.resolve(false); return VideoEncoder.isConfigSupported({ codec: codec, width: 640, height: 480, bitrate: 1000000 }).then((r) => !!r.supported).catch(() => false); };')
	JS.eval('globalThis.__vbrowser_codec_audio_supported = (codec) => { if (typeof AudioEncoder === "undefined") return Promise.resolve(false); return AudioEncoder.isConfigSupported({ codec: codec, sampleRate: 48000, numberOfChannels: 2, bitrate: 128000 }).then((r) => !!r.supported).catch(() => false); };')
	JS.eval('globalThis.__vbrowser_codec_then_supported = (p, cb) => { p.then((v) => cb(!!v)); };')
}

// video_encoder_supported returns a promise resolving to a boolean.
pub fn video_encoder_supported(codec string) JS.Any {
	install_codec_helpers()
	return JS.__vbrowser_codec_video_supported(codec)
}

// audio_encoder_supported returns a promise resolving to a boolean.
pub fn audio_encoder_supported(codec string) JS.Any {
	install_codec_helpers()
	return JS.__vbrowser_codec_audio_supported(codec)
}

// codec_then_supported attaches a boolean callback to a support check.
pub fn codec_then_supported(promise JS.Any, cb fn (bool)) {
	install_codec_helpers()
	JS.__vbrowser_codec_then_supported(promise, cb)
}
