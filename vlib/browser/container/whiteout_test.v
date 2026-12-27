module container

import archive.tar
import bytes
import os

fn write_whiteout_layer(root string, name string, paths []string) !OciDescriptor {
	mut buf := bytes.new_buffer()
	mut writer := tar.new_writer(&buf, tar.WriterOptions{})
	for path in paths {
		data := if path.all_after_last('/').starts_with('.wh.') { []u8{} } else { name.bytes() }
		writer.add_file(path, data)!
	}
	writer.close()!
	layer := OciDescriptor{ digest: 'sha256:${name}' }
	os.write_file_array(blob_path(root, layer.digest), buf.bytes())!
	return layer
}

fn test_oci_whiteouts_only_affect_lower_layers() ! {
	root := os.join_path(os.temp_dir(), 'v_oci_whiteouts_${os.getpid()}')
	defer {
		os.rmdir_all(root) or {}
	}
	os.mkdir_all(os.join_path(root, 'blobs', 'sha256'))!
	base := write_whiteout_layer(root, 'base', ['old', 'dir/old'])!
	check_whiteout(root, base, ['.wh.old'], ['dir/old'])!
	check_whiteout(root, base, ['before', '.wh..wh..opq', 'after'], ['after', 'before'])!
	check_whiteout(root, base, ['dir/new', 'dir/.wh..wh..opq'], ['dir/new', 'old'])!
	check_whiteout(root, base, ['old', '.wh.old'], ['dir/old', 'old'])!
	check_whiteout(root, base, ['.wh.dir'], ['old'])!
	nested := write_whiteout_layer(root, 'nested', ['app/cache/a', 'app/cache/sub/b', 'app/cache2/c'])!
	check_whiteout(root, nested, ['app/cache/new', 'app/.wh.cache'], ['app/cache/new', 'app/cache2/c'])!
	replaced := write_whiteout_layer(root, 'replaced', ['dir', 'dir2'])!
	check_whiteout(root, replaced, ['dir/.wh..wh..opq', 'dir/new'], ['dir/new', 'dir2'])!
}

fn check_whiteout(root string, base OciDescriptor, paths []string, expected []string) ! {
	upper := write_whiteout_layer(root, 'upper', paths)!
	layout := OciLayout{
		root:     root
		manifest: OciManifest{ layers: [base, upper] }
	}
	vfs := extract_oci_rootfs(layout, LayerExtractOptions{})!
	assert vfs.entries().map(it.path) == expected
	for path in paths {
		if !path.contains('.wh.') {
			assert vfs.read(path)!.bytestr() == 'upper'
		}
	}
}
