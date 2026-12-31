module container

import archive.tar
import bytes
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

fn test_extract_oci_limits_span_layers() ! {
	root := os.join_path(os.temp_dir(), 'v_oci_limits_${os.getpid()}_${time.now().unix()}')
	defer {
		os.rmdir_all(root) or {}
	}
	write_layer_fixture(root)!
	// Each copy of life.tar.gz writes three files totaling 108 bytes.
	layer := OciDescriptor{ digest: 'sha256:layer' }
	layout := OciLayout{
		root:     root
		manifest: OciManifest{ layers: [layer, layer] }
	}
	vfs := extract_oci_rootfs(layout, LayerExtractOptions{ max_entries: 6, max_total_size: 216 })!
	assert vfs.entries().len == 3
	if _ := extract_oci_rootfs(layout, LayerExtractOptions{ max_entries: 5 }) {
		assert false, 'expected the second layer to exceed the entry limit'
	} else {
		assert err.msg().contains('5 entries')
	}
	if _ := extract_oci_rootfs(layout, LayerExtractOptions{ max_total_size: 215 }) {
		assert false, 'expected the second layer to exceed the byte limit'
	} else {
		assert err.msg().contains('215 bytes')
	}
}

fn test_extract_oci_empty_files() ! {
	root := os.join_path(os.temp_dir(), 'v_oci_empty_${os.getpid()}_${time.now().unix()}')
	defer {
		os.rmdir_all(root) or {}
	}
	write_layer_fixture(root)!
	base := OciDescriptor{ digest: 'sha256:layer' }
	mut buf := bytes.new_buffer()
	mut writer := tar.new_writer(&buf, tar.WriterOptions{})
	path := 'life/Animalia/Chordata/Mammalia/Carnivora_Feliformia/Felidae_Felinae/Felis/Felis catus.txt'
	writer.add_file(path, []u8{})!
	writer.add_file('app/__init__.py', []u8{})!
	writer.add_file('app/.wh..wh..opq', []u8{})!
	writer.close()!
	upper := OciDescriptor{ digest: 'sha256:upper' }
	os.write_file_array(blob_path(root, upper.digest), buf.bytes())!
	layout := OciLayout{ root: root, manifest: OciManifest{ layers: [base, upper] } }
	vfs := extract_oci_rootfs(layout, LayerExtractOptions{})!
	assert vfs.read('app/__init__.py')!.len == 0
	assert vfs.read(path)!.len == 0
	assert !vfs.exists('app/.wh..wh..opq')
}
