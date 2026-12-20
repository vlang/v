module container

import os
import time

fn write_layer_fixture(root string) ! {
	os.mkdir_all(os.join_path(root, 'blobs', 'sha256'))!
	os.write_file(os.join_path(root, 'oci-layout'), '{"imageLayoutVersion":"1.0.0"}')!
	os.write_file(os.join_path(root, 'index.json'), '{"schemaVersion":2,"manifests":[{"mediaType":"application/vnd.oci.image.manifest.v1+json","digest":"sha256:manifest","size":1}]}')!
	os.write_file(os.join_path(root, 'blobs', 'sha256', 'manifest'), '{"schemaVersion":2,"config":{"mediaType":"application/vnd.oci.image.config.v1+json","digest":"sha256:config","size":1},"layers":[{"mediaType":"application/vnd.oci.image.layer.v1.tar+gzip","digest":"sha256:layer","size":1}]}')!
	os.write_file(os.join_path(root, 'blobs', 'sha256', 'config'), '{"architecture":"wasm32","os":"wasi","config":{}}')!
	source := os.join_path(@DIR, '..', '..', 'archive', 'tar', 'testdata', 'life.tar.gz')
	os.write_file(os.join_path(root, 'blobs', 'sha256', 'layer'), os.read_file(source)!)!
}

fn test_extract_oci_rootfs() {
	root := os.join_path(os.temp_dir(), 'v_oci_layer_${os.getpid()}_${time.now().unix()}')
	defer {
		os.rmdir_all(root) or {}
	}
	write_layer_fixture(root)!
	vfs := extract_oci_layout(root, LayerExtractOptions{})!
	path := 'life/Animalia/Chordata/Mammalia/Carnivora_Feliformia/Felidae_Felinae/Felis/Felis catus.txt'
	assert vfs.exists(path)
	assert vfs.read(path)!.len > 0
}
