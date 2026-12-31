import os

// With -autofree, `BitWriter.output` in compress.deflate returned a slice of its
// buffer and then replaced the buffer, which freed it, so `gzip.compress` returned
// freed memory. `BitWriter.grow` kept a pointer to a local buffer that was freed after
// it was copied to the field. Data that does not compress makes the buffer grow. The
// round trips below then fail.
const autofree_deflate_output_source = "module main

import compress.deflate
import compress.gzip

fn main() {
	for size in [0, 1, 100, 5000, 70000] {
		data := 'hello autofree '.repeat(size / 15 + 1)[..size].bytes()
		for _ in 0 .. 3 {
			z := gzip.compress(data) or { panic(err) }
			back := gzip.decompress(z) or { panic(err) }
			assert back == data
			d := deflate.compress(data) or { panic(err) }
			assert deflate.decompress(d) or { panic(err) } == data
		}
	}
	mut seed := u32(1)
	mut noise := []u8{len: 200000}
	for i in 0 .. noise.len {
		seed = seed * 1664525 + 1013904223
		noise[i] = u8(seed >> 24)
	}
	z := gzip.compress(noise) or { panic(err) }
	assert z.len > noise.len
	back := gzip.decompress(z) or { panic(err) }
	assert back == noise
	println('ok')
}
"

fn test_autofree_deflate_output() {
	root := os.join_path(os.vtmp_dir(), 'autofree_deflate_output_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_deflate_output_source) or { panic(err) }
	// macOS then overwrites freed memory.
	os.setenv('MallocScribble', '1', true)
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.trim_space() == 'ok', '${jobs}: ${out.output}'
	}
}
