module container

import archive.tar
import browser.fs
import compress.gzip
import os

// LayerExtractOptions bounds the cumulative file bytes and file entries across all layers.
pub struct LayerExtractOptions {
pub:
	max_total_size u64 = 256 * 1024 * 1024
	max_entries    int = 10000
}

// LayerReader applies a tar layer to a MemoryFileSystem and understands OCI
// whiteout entries.
struct LayerReader {
mut:
	vfs          &fs.MemoryFileSystem = unsafe { nil }
	written      map[string]bool
	current_path string
	current_data []u8
	total_size   u64
	entries      int
	max_size     u64
	max_entries  int
	err          string
}

fn (mut r LayerReader) dir_block(mut read tar.Read, _ u64) {
	if r.err != '' {
		read.stop_early = true
		return
	}
	path := fs.clean_path(read.get_path())
	if path == '' {
		return
	}
	r.vfs.mkdir_all(path) or {
		r.err = err.msg()
		read.stop_early = true
	}
}

fn (mut r LayerReader) file_block(mut read tar.Read, size u64) {
	if r.err != '' {
		read.stop_early = true
		return
	}
	r.entries++
	if r.entries > r.max_entries {
		r.err = 'container: image has more than ${r.max_entries} entries'
		read.stop_early = true
		return
	}
	path := fs.clean_path(read.get_path())
	if path == '' {
		return
	}
	name := path.all_after_last('/')
	prefix := path[..path.len - name.len]
	if name == '.wh..wh..opq' {
		r.hide_lower_tree(prefix.trim_right('/'))
		return
	}
	if name.starts_with('.wh.') {
		if name[4..] in ['', '.', '..'] {
			return
		}
		target := prefix + name[4..]
		if target !in r.written && r.vfs.exists(target) {
			r.vfs.remove(target) or {}
		} else {
			r.hide_lower_tree(target)
		}
		return
	}
	r.current_path = path
	r.current_data = []u8{}
	// Empty tar entries have no data blocks.
	if size == 0 {
		r.finish_file(mut read)
	}
}

fn (mut r LayerReader) data_block(mut read tar.Read, data []u8, pending int) {
	if r.err != '' {
		read.stop_early = true
		return
	}
	if r.current_path == '' {
		return
	}
	r.total_size += u64(data.len)
	if r.total_size > r.max_size {
		r.err = 'container: image exceeds ${r.max_size} bytes'
		read.stop_early = true
		return
	}
	r.current_data << data
	if pending == 0 {
		r.finish_file(mut read)
	}
}

fn (mut r LayerReader) finish_file(mut read tar.Read) {
	r.vfs.write(r.current_path, r.current_data) or {
		r.err = err.msg()
		read.stop_early = true
		return
	}
	r.written[r.current_path] = true
	r.current_path = ''
	r.current_data = []u8{}
}

fn (mut r LayerReader) other_block(mut read tar.Read, _ string) {
	// Links, devices, and FIFOs are intentionally skipped. A browser VFS has
	// no privilege model for them.
	_ = read
}

// Directories are implicit in the memory filesystem. Preserve same-layer writes
// even when the whiteout appears after them in the tar stream.
fn (mut r LayerReader) hide_lower_tree(target string) {
	prefix := if target == '' { '' } else { target + '/' }
	for entry in r.vfs.entries() {
		if (entry.path == target || entry.path.starts_with(prefix)) && entry.path !in r.written {
			r.vfs.remove(entry.path) or {}
		}
	}
}

// read_bounded_blob reads a layer blob without allocating more than `limit` bytes.
fn read_bounded_blob(path string, limit u64) ![]u8 {
	mut f := os.open(path)!
	defer {
		f.close()
	}
	size := os.file_size(path)
	if size >= 0 {
		if u64(size) > limit {
			return error('container: compressed layer blob exceeds ${limit} bytes')
		}
		mut data := []u8{len: int(size)}
		mut total := 0
		for total < data.len {
			n := f.read(mut data[total..])!
			if n <= 0 {
				return error('container: short read of layer blob')
			}
			total += n
		}
		return data
	}
	mut data := []u8{}
	mut chunk := []u8{len: 64 * 1024}
	for {
		n := f.read(mut chunk)!
		if n <= 0 {
			break
		}
		if u64(data.len + n) > limit {
			return error('container: compressed layer blob exceeds ${limit} bytes')
		}
		data << chunk[..n]
	}
	return data
}

// extract_oci_rootfs applies every layer of an OCI image to an in-memory VFS.
// Layers are applied in manifest order; gzip and raw tar layers are supported.
// Compressed blobs and gzip output are bounded before extraction, and
// max_total_size and max_entries apply cumulatively across all layers.
pub fn extract_oci_rootfs(layout OciLayout, options LayerExtractOptions) !&fs.MemoryFileSystem {
	mut vfs := fs.new_memory()
	mut reader := &LayerReader{
		vfs:         vfs
		max_size:    options.max_total_size
		max_entries: options.max_entries
	}
	max_int_limit := u64(2147483647)
	compressed_limit := if options.max_total_size < max_int_limit {
		options.max_total_size
	} else {
		max_int_limit
	}
	for layer in layout.manifest.layers {
		reader.written.clear()
		reader.current_path = ''
		blob := read_bounded_blob(blob_path(layout.root, layer.digest)!, compressed_limit)!
		remaining := if options.max_total_size > reader.total_size {
			options.max_total_size - reader.total_size
		} else {
			0
		}
		if remaining == 0 {
			return error('container: layers exceed ${options.max_total_size} bytes')
		}
		blocks := if blob.len >= 2 && blob[0] == 0x1f && blob[1] == 0x8b {
			decompress_limit := if remaining < max_int_limit {
				int(remaining)
			} else {
				int(max_int_limit)
			}
			gzip.decompress_bounded(blob, decompress_limit)!
		} else {
			if u64(blob.len) > remaining {
				return error('container: layer exceeds ${options.max_total_size} bytes')
			}
			blob
		}
		mut untar := tar.new_untar(reader)
		_ = untar.read_all_blocks(blocks)!
		if reader.err != '' {
			return error(reader.err)
		}
	}
	return vfs
}

// extract_oci_layout reads an OCI layout from disk and extracts its rootfs.
pub fn extract_oci_layout(root string, options LayerExtractOptions) !&fs.MemoryFileSystem {
	layout := read_oci_layout(root)!
	return extract_oci_rootfs(layout, options)
}
