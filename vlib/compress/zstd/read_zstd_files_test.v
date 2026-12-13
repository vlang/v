import os
import compress.zstd

const samples_folder = os.join_path(os.dir(@FILE), 'samples')

fn s(fname string) string {
	return os.join_path(samples_folder, fname)
}

fn test_decoding_all_samples_files() {
	known := s('known.zst')
	readme_samples := [
		s('readme_level_1.zst'),
		s('readme_level_5.zst'),
		s('readme_level_9.zst'),
		s('readme_level_19.zst'),
	]!
	files := os.walk_ext(samples_folder, '.zst')
	assert known in files
	mut readme_contents := [4][]u8{}
	for path in files {
		compressed := os.read_bytes(path)!
		defer {
			// Each sample read owns its compressed input buffer.
			unsafe { compressed.free() }
		}
		decoded := zstd.decompress(compressed)!
		assert decoded.len > 0, 'decoded sample is empty: ${path}'
		if path == known {
			content := decoded.bytestr()
			assert compressed#[0..3] == [u8(40), 181, 47]
			assert compressed#[-5..] == [u8(10), 78, 32, 170, 44]
			assert content.contains('## Description')
			assert content.contains('## Examples:')
			assert content.ends_with('```')
		}
		for i, sample in readme_samples {
			if path == sample {
				readme_contents[i] = decoded
				break
			}
		}
	}
	reference := readme_contents[0]
	assert reference.len > 0, readme_samples[0]
	for i in 1 .. readme_samples.len {
		assert readme_contents[i] == reference, readme_samples[i]
	}
}
