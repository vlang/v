module codec

fn test_video_codec_string() {
	assert video_codec_string('h264') == 'avc1.42001E'
	assert video_codec_string('VP9') == 'vp09.00.10.08'
	assert video_codec_string('custom') == 'custom'
}

fn test_audio_codec_string() {
	assert audio_codec_string('opus') == 'opus'
	assert audio_codec_string('AAC') == 'mp4a.40.2'
	assert audio_codec_string('custom') == 'custom'
}
