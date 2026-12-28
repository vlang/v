module container

import os
import time

fn write_fixture(root string) ! {
	os.mkdir_all(os.join_path(root, 'blobs', 'sha256'))!
	os.write_file(os.join_path(root, 'oci-layout'), '{"imageLayoutVersion":"1.0.0"}')!
	os.write_file(os.join_path(root, 'index.json'), '{"schemaVersion":2,"manifests":[{"mediaType":"application/vnd.oci.image.manifest.v1+json","digest":"sha256:manifest","size":1}]}')!
	os.write_file(os.join_path(root, 'blobs', 'sha256', 'manifest'), '{"schemaVersion":2,"config":{"mediaType":"application/vnd.oci.image.config.v1+json","digest":"sha256:config","size":1},"layers":[{"mediaType":"application/vnd.oci.image.layer.v1.tar+gzip","digest":"sha256:layer","size":1},{"mediaType":"application/wasm","digest":"sha256:wasm","size":1}]}')!
	os.write_file(os.join_path(root, 'blobs', 'sha256', 'config'), '{"architecture":"wasm32","os":"wasi","config":{"Entrypoint":["/app"],"Cmd":["run"],"Env":["A=B"],"WorkingDir":"/work"}}')!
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
	assert layout.wasm_layers()[0].digest == 'sha256:wasm'
}

fn test_blob_path() {
	assert blob_path('img', 'sha256:abc') == os.join_path('img', 'blobs', 'sha256', 'abc')
}
