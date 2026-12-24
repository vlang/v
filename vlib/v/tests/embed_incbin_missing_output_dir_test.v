import os

fn test_prod_embed_incbin_creates_relative_output_directory() {
	$if linux || macos {
		gcc := os.find_abs_path_of_executable('gcc') or { return }
		root := os.join_path(os.vtmp_dir(), 'embed_incbin_output_${os.getpid()}')
		os.mkdir_all(root)!
		previous := os.getwd()
		os.chdir(root)!
		defer {
			os.chdir(previous) or { panic(err) }
			os.rmdir_all(root) or {}
		}
		// Incompressible data keeps the payload large enough for the incbin path.
		mut state := u32(123456789)
		mut data := []u8{len: 100000}
		for i in 0 .. data.len {
			state ^= state << 13
			state ^= state >> 17
			state ^= state << 5
			data[i] = u8(state)
		}
		os.write_file_array('data.bin', data)!
		os.write_file('main.v', 'const data = $embed_file("data.bin")

fn main() {
	println(data.to_bytes().len)
}
')!
		assert !os.exists('dist')
		out := os.exec([@VEXE, '-prod', '-showcc', '-cc', gcc, '-o', 'dist/app', 'main.v'])
		assert out.exit_code == 0, out.output
		assert out.output.contains('_v_embed_blob_'), out.output
		result := os.exec([os.abs_path('dist/app')])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '100000'
	}
}
