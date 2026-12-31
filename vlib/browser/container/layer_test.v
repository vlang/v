module container

import archive.tar
import bytes
import compress.gzip
import os
import time

// layer_digest_of builds a syntactically valid sha256 digest for test fixtures.
fn layer_digest_of(tag string) string {
	return 'sha256:' + tag.repeat(64)
}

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

fn make_gzip_tar_layer(name string, data []u8) ![]u8 {
	mut buf := bytes.Buffer{}
	mut w := tar.new_writer(&buf, tar.WriterOptions{})
	w.add_file(name, data)!
	w.close()!
	return gzip.compress(buf.bytes())!
}

fn write_gzip_layers_fixture(root string, blobs [][]u8) ! {
	os.mkdir_all(os.join_path(root, 'blobs', 'sha256'))!
	os.write_file(os.join_path(root, 'oci-layout'), '{"imageLayoutVersion":"1.0.0"}')!
	config_digest := layer_digest_of('b')
	os.write_file(os.join_path(root, 'blobs', 'sha256', config_digest.all_after(':')),
		'{"architecture":"wasm32","os":"wasi","config":{}}')!
	tags := ['2', '3', '4', '5', '6', '7', '8', '9', 'a', 'b', 'c', 'd', 'e', 'f', '1']
	mut layer_descriptors := ''
	for i, blob in blobs {
		digest := layer_digest_of(tags[i % tags.len])
		os.write_bytes(os.join_path(root, 'blobs', 'sha256', digest.all_after(':')), blob)!
		if i > 0 {
			layer_descriptors += ','
		}
		layer_descriptors += '{"mediaType":"application/vnd.oci.image.layer.v1.tar+gzip","digest":"${digest}","size":${blob.len}}'
	}
	manifest_digest := layer_digest_of('a')
	manifest := '{"schemaVersion":2,"config":{"digest":"${config_digest}","size":1},"layers":[${layer_descriptors}]}'
	os.write_file(os.join_path(root, 'blobs', 'sha256', manifest_digest.all_after(':')), manifest)!
	index := '{"schemaVersion":2,"manifests":[{"mediaType":"application/vnd.oci.image.manifest.v1+json","digest":"${manifest_digest}","size":${manifest.len}}]}'
	os.write_file(os.join_path(root, 'index.json'), index)!
}

fn test_extract_oci_rootfs_enforces_max_total_size_across_layers() {
	root := os.join_path(os.temp_dir(), 'v_oci_cumulative_${os.getpid()}_${time.now().unix()}')
	defer {
		os.rmdir_all(root) or {}
	}
	first := make_gzip_tar_layer('first.txt', []u8{len: 60 * 1024})!
	second := make_gzip_tar_layer('second.txt', []u8{len: 60 * 1024})!
	write_gzip_layers_fixture(root, [first, second])!

	extract_oci_layout(root, LayerExtractOptions{ max_total_size: 100 * 1024 }) or {
		assert err.msg().contains('exceeds')
		return
	}
	assert false, 'max_total_size must apply cumulatively across layers'
}

fn test_extract_oci_rootfs_bounds_gzip_decompression() {
	root := os.join_path(os.temp_dir(), 'v_oci_bomb_${os.getpid()}_${time.now().unix()}')
	defer {
		os.rmdir_all(root) or {}
	}
	bomb := make_gzip_tar_layer('bomb.bin', []u8{len: 4 * 1024 * 1024})!
	assert bomb.len < 16 * 1024
	write_gzip_layers_fixture(root, [bomb])!

	extract_oci_layout(root, LayerExtractOptions{ max_total_size: 1024 }) or {
		assert err.msg().contains('inflate: output exceeds'), err.msg()
		return
	}
	assert false, 'gzip decompression must be bounded by the extraction limit'
}