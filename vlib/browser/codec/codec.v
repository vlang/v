module codec

// video_codec_string maps a short codec name to a WebCodecs codec string.
pub fn video_codec_string(name string) string {
	return match name.to_lower() {
		'h264', 'avc' { 'avc1.42001E' }
		'vp8' { 'vp8' }
		'vp9' { 'vp09.00.10.08' }
		'av1' { 'av01.0.04M.08' }
		else { name }
	}
}

// audio_codec_string maps a short codec name to a WebCodecs codec string.
pub fn audio_codec_string(name string) string {
	return match name.to_lower() {
		'opus' { 'opus' }
		'aac' { 'mp4a.40.2' }
		'flac' { 'flac' }
		'mp3' { 'mp3' }
		else { name }
	}
}
