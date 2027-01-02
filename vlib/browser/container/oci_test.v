module container

import os
import time

// oci_digest_of builds a syntactically valid sha256 digest for test fixtures.
fn oci_digest_of(tag string) string {
	return 'sha256:' + tag.repeat(64)
}

fn write_fixture(root string) ! {
	manifest_digest := oci_digest_of('a')
	config_digest := oci_digest_of('b')
	layer_digest := oci_digest_of('c')
	wasm_digest := oci_digest_of('d')
	os.mkdir_all(os.join_path(root, 'blobs', 'sha256'))!
	os.write_file(os.join_path(root, 'oci-layout'), '{"imageLayoutVersion":"1.0.0"}')!
	os.write_file(os.join_path(root, 'index.json'), '{"schemaVersion":2,"manifests":[{"mediaType":"application/vnd.oci.image.manifest.v1+json","digest":"${manifest_digest}","size":1}]}')!
	manifest := '{"schemaVersion":2,"config":{"mediaType":"application/vnd.oci.image.config.v1+json","digest":"${config_digest}","size":1},"layers":[{"mediaType":"application/vnd.oci.image.layer.v1.tar+gzip","digest":"${layer_digest}","size":1},{"mediaType":"application/wasm","digest":"${wasm_digest}","size":1}]}'
	os.write_file(os.join_path(root, 'blobs', 'sha256', manifest_digest.all_after(':')), manifest)!
	os.write_file(os.join_path(root, 'blobs', 'sha256', config_digest.all_after(':')),
		'{"architecture":"wasm32","os":"wasi","config":{"Entrypoint":["/app"],"Cmd":["run"],"Env":["A=B"],"WorkingDir":"/work"}}')!
}

fn test_read_oci_layout() {
	root := os.join_path(os.temp_dir(), 'v_oci_${os.getpid()}_${time.now().unix()}')
	defer {
		os.rmdir_all(root) or {}
	}
	write_fixture(root)!
	layout := read_oci_layout(root)!
	assert layout.config.architecture == 'wasm32'
	assert layout.config.os == 'wasi'
	assert layout.command() == ['/app', 'run']
	assert layout.config.config.working_dir == '/work'
	assert layout.wasm_layers().len == 1
	assert layout.wasm_layers()[0].digest == oci_digest_of('d')
}

fn test_blob_path() {
	digest := oci_digest_of('a')
	assert blob_path('img', digest)! == os.join_path(os.real_path('img'), 'blobs', 'sha256',
		digest.all_after(':'))
	for bad in [
		'',
		'sha256:abc',
		'sha256:../../../../secret',
		'sha256:../escape',
		'sha256:' + 'A'.repeat(64),
		'sha256:' + 'a'.repeat(63),
		'sha256:' + 'a'.repeat(64) + '0',
		'sha384:' + 'a'.repeat(64),
		'sha256:' + 'a'.repeat(63) + '/',
		'sha256:' + 'a'.repeat(63) + '\0',
		'md5:' + 'a'.repeat(32),
		'blob',
		'sha256:a:b',
	] {
		_ := blob_path('img', bad) or {
			continue
		}
		assert false, 'invalid digest accepted: ${bad}'
	}
}

fn test_read_oci_layout_rejects_traversal_digest() {
	root := os.join_path(os.temp_dir(), 'v_oci_traversal_${os.getpid()}_${time.now().unix()}')
	secret := os.join_path(os.temp_dir(), 'v_oci_secret_${os.getpid()}_${time.now().unix()}.json')
	defer {
		os.rmdir_all(root) or {}
		os.rm(secret) or {}
	}
	os.mkdir_all(os.join_path(root, 'blobs', 'sha256'))!
	os.write_file(os.join_path(root, 'oci-layout'), '{"imageLayoutVersion":"1.0.0"}')!
	os.write_file(os.join_path(root, 'blobs', 'sha256', 'config'), '{"architecture":"wasm32","os":"wasi","config":{}}')!
	os.write_file(secret, '{"schemaVersion":2,"config":{"digest":"sha256:config"},"layers":[]}')!
	os.write_file(os.join_path(root, 'index.json'), '{"schemaVersion":2,"manifests":[{"mediaType":"application/vnd.oci.image.manifest.v1+json","digest":"sha256:../../../' + os.file_name(secret) + '","size":1}]}')!

	read_oci_layout(root) or {
		assert err.msg().contains('digest')
		return
	}
	assert false, 'read_oci_layout must reject a digest with parent directory segments'
}
