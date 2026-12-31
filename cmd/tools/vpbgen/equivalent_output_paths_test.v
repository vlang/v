module main

import os

const paths_dir = os.join_path(os.vtmp_dir(), 'pbgen_equivalent_output_paths')

fn testsuite_begin() {
	os.rmdir_all(paths_dir) or {}
	os.mkdir_all(os.join_path(paths_dir, 'sub'))!
	os.chdir(paths_dir)!
}

fn testsuite_end() {
	os.chdir(os.vtmp_dir())!
	os.rmdir_all(paths_dir) or {}
}

fn write_kv(codec_out string, grpc_out string) ! {
	file := parse_file(os.join_path(os.dir(@FILE), 'tests', 'kv.proto'))!
	res := resolve_files([file], 'kv')!
	assert res.errors.len == 0
	write_outputs(PbgenOptions{ codec_out: codec_out, grpc_out: grpc_out }, res)!
}

fn test_two_spellings_of_one_path_share_the_file() {
	write_kv('expected.v', 'expected.v')!
	expected := os.read_file('expected.v')!
	assert expected.contains('pub struct GetRequest {')
	assert expected.contains('pub interface KV {')
	absolute := os.join_path(paths_dir, 'absolute.v')
	for i, grpc_out in ['./kv0.v', 'sub/../kv1.v', 'missing/../kv2.v', absolute] {
		codec_out := if grpc_out == absolute { 'absolute.v' } else { 'kv${i}.v' }
		// The second run finds the file of the first one in place.
		for _ in 0 .. 2 {
			write_kv(codec_out, grpc_out)!
			assert os.read_file(codec_out)! == expected, grpc_out
		}
	}
}

fn test_a_linked_directory_shares_the_file() {
	os.symlink('sub', 'link') or {
		eprintln('skipping, no symlinks here: ${err}')
		return
	}
	write_kv('sub/kv.v', 'link/kv.v')!
	write_kv('sub/expected.v', 'sub/expected.v')!
	assert os.read_file('sub/kv.v')! == os.read_file('sub/expected.v')!
}

fn test_files_with_the_same_name_stay_separate() {
	write_kv('codec/kv.v', 'service/kv.v')!
	codec := os.read_file('codec/kv.v')!
	service := os.read_file('service/kv.v')!
	assert codec.contains('pub struct GetRequest {')
	assert !codec.contains('pub interface KV {')
	assert service.contains('pub interface KV {')
	assert !service.contains('pub struct GetRequest {')
}
