module driver

import crypto.sha256
import os
import v.parser
import v.pref

fn test_arm64_live_host_records_parsed_source_when_file_changes_during_build() {
	root := os.join_path(os.vtmp_dir(), 'arm64_live_sources_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	before := 'module main\nfn main() { println("before") }\n'
	os.write_file(path, before)!
	mut p := parser.Parser.new(pref.new_preferences())
	p.keep_source_texts = true
	p.parse_files_with_starts([path])
	p.release_source_storage()
	defer { p.release_source_texts() }
	os.write_file(path, before.replace('before', 'after'))!
	host := arm64_live_host(p.a, '', [path], @VEXE, [], root)
	digest := sha256.sum256(before.bytes()).map(it.str()).join(',')
	assert host.contains('{{' + digest + '}, 1},')
	output := os.join_path(root, 'image')
	arm64_live_verify_sources(p.a, [path], output)
	assert !os.exists(output + '.key')
	os.mkdir(output + '.verify')!
	arm64_live_verify_sources(p.a, [path], output)
	assert os.read_bytes(output + '.key')! == sha256.sum256(sha256.sum256(before.bytes()))
}
