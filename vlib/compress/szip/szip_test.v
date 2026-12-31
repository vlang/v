import compress.szip
import os

const zip_root = os.join_path(os.vtmp_dir(), 'szip_files_${os.getpid()}')
const test_out_zip = os.join_path(zip_root, 'v_test_zip.zip')
const test_path = os.join_path(zip_root, 'zip files')
const test_path2 = os.join_path(zip_root, '.zip folder')
const fname1 = 'file_1.txt'
const fpath1 = os.join_path(test_path, fname1)
const fname2 = 'file_2.txt'
const fpath2 = os.join_path(test_path, fname2)
const fname3 = '.New Text Document.txt'
const fpath3 = os.join_path(test_path2, fname3)

fn testsuite_begin() {
	if os.exists(zip_root) {
		os.rmdir_all(zip_root) or { panic(err) }
	}
	os.mkdir_all(zip_root) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(zip_root) or {}
}

fn create_zip_inputs() ! {
	if os.exists(test_path) {
		return
	}
	os.mkdir(test_path)!
	os.mkdir(test_path2)!
	os.write_file(fpath1, 'file one')!
	os.write_file(fpath2, 'file two')!
	os.write_file(fpath3, 'file three')!
}

fn test_szip_create_temp_files() {
	create_zip_inputs()!
	assert os.exists(fpath1)
	assert os.exists(fpath2)
	assert os.exists(fpath3)
}

fn create_files_archive() ! {
	if !os.exists(test_out_zip) {
		create_zip_inputs()!
		szip.zip_files([fpath1, fpath2, fpath3], test_out_zip)!
	}
}

fn test_zipping_files() {
	create_files_archive()!
	assert os.exists(test_out_zip)
}

fn test_extract_zipped_files() {
	create_files_archive()!
	dir := os.join_path(zip_root, 'extracted files')
	hidden := os.join_path(zip_root, '.extracted folder')
	os.mkdir(dir)!
	os.mkdir(hidden)!
	szip.extract_zip_to_dir(test_out_zip, dir)!
	szip.extract_zip_to_dir(test_out_zip, hidden)!
	one := os.join_path(dir, fname1)
	two := os.join_path(dir, fname2)
	three := os.join_path(hidden, fname3)
	assert os.exists(one)
	assert os.exists(two)
	assert os.exists(three)
	assert os.read_file(one)! == 'file one'
	assert os.read_file(two)! == 'file two'
	assert os.read_file(three)! == 'file three'
}

fn test_reading_zipping_files() {
	file_name_list := ['file_00.txt', 'file_01.txt']
	n_files := file_name_list.len
	dir := os.join_path(zip_root, 'read files')
	archive := os.join_path(zip_root, 'read.zip')
	os.mkdir(dir)!
	files := file_name_list.map(os.join_path(dir, it))
	for c, tmp_path in files {
		os.write_file(tmp_path, 'file ${c:02}')!
		assert os.exists(tmp_path)
	}
	szip.zip_files(files, archive)!
	assert os.exists(archive)

	mut zp := szip.open(archive, .no_compression, .read_only)!
	defer { zp.close() }
	n_entries := zp.total()!
	assert n_entries == n_files

	mut buf := []u8{len: 32}
	for i in 0 .. n_files {
		zp.open_entry_by_index(i)!
		name := zp.name()
		assert name in file_name_list
		n := zp.read_entry_buf(buf.data, buf.len)!
		text := buf[..n].bytestr()
		assert text.starts_with('file ')
		assert text[5..] == name[5..7]
		zp.close_entry()
	}
}

fn check_zip_folder(omit_empty bool) ! {
	source := os.join_path(zip_root, 'test zip folder')
	if !os.exists(source) {
		for i in 1 .. 5 {
			os.mkdir_all(os.join_path(source, i.str(), '1'))!
		}
		os.write_file(os.join_path(source, '1', '1', 'file.txt'), '4')!
		os.write_file(os.join_path(source, '2', '1', 'file.txt'), '5')!
		os.write_file(os.join_path(source, '4', '1', 'file.txt'), '6')!
	}
	dest := os.join_path(zip_root, if omit_empty { 'omit' } else { 'all' })
	archive := dest + '.zip'
	if omit_empty {
		szip.zip_folder(source, archive, omit_empty_folders: true)!
	} else {
		szip.zip_folder(source, archive)!
	}
	assert os.exists(archive)
	os.mkdir(dest)!
	szip.extract_zip_to_dir(archive, dest)!
	assert os.exists(os.join_path(dest, '1', '1'))
	assert os.exists(os.join_path(dest, '2', '1'))
	assert os.exists(os.join_path(dest, '3', '1')) == !omit_empty
	assert os.exists(os.join_path(dest, '4', '1'))
	assert os.read_file(os.join_path(dest, '1', '1', 'file.txt'))! == '4'
	assert os.read_file(os.join_path(dest, '2', '1', 'file.txt'))! == '5'
	assert os.read_file(os.join_path(dest, '4', '1', 'file.txt'))! == '6'
}

fn test_zip_folder() {
	check_zip_folder(false)!
}

fn test_zip_folder_omit_empty_directories() {
	check_zip_folder(true)!
}

fn test_zip_folder_omit_empty_keeps_nonempty_directories() ! {
	source := os.join_path(zip_root, 'omit mixed')
	os.mkdir_all(os.join_path(source, 'nonempty'))!
	os.mkdir_all(os.join_path(source, 'empty'))!
	os.write_file(os.join_path(source, 'nonempty', 'a.txt'), 'a')!
	archive := os.join_path(zip_root, 'omit mixed.zip')
	szip.zip_folder(source, archive, omit_empty_folders: true)!
	mut z := szip.open(archive, .no_compression, .read_only)!
	defer { z.close() }
	mut names := []string{}
	for i in 0 .. z.total()! {
		z.open_entry_by_index(i)!
		names << z.name()
		z.close_entry()
	}
	assert 'nonempty/' in names
	assert 'nonempty/a.txt' in names
	assert 'empty/' !in names
}

fn test_zip_folder_empty_file() {
	dir := os.join_path(zip_root, 'empty file')
	archive := os.join_path(zip_root, 'empty.zip')
	os.mkdir(dir)!
	os.write_file(os.join_path(dir, 'test.txt'), '')!
	szip.zip_folder(dir, archive)!
	assert os.exists(archive)
}

fn test_create_bytes_round_trip() {
	mut z := szip.create_bytes(.default_compression)!
	defer { z.close() }
	z.open_entry('first.txt')!
	z.write_entry('first entry content, first entry content, first entry content'.bytes())!
	z.close_entry()
	z.open_entry('second.bin')!
	z.write_entry([u8(0xff), 0, 0xff, 1, 2, 3])!
	z.close_entry()
	data := z.to_bytes()!
	assert data.len > 22
	assert data[0] == `P` && data[1] == `K`
	assert z.to_bytes()! == data
	mut reader := szip.open_bytes(data)!
	defer { reader.close() }
	assert reader.total()! == 2
	reader.open_entry_by_index(0)!
	assert reader.name() == 'first.txt'
	assert reader.read_entry_bytes()!.bytestr() == 'first entry content, first entry content, first entry content'
	reader.open_entry_by_index(1)!
	assert reader.name() == 'second.bin'
	second := [u8(0xff), 0, 0xff, 1, 2, 3]
	assert reader.read_entry_bytes()! == second
}

fn test_create_bytes_empty_archive() {
	mut z := szip.create_bytes(.no_compression)!
	defer { z.close() }
	data := z.to_bytes()!
	assert data.len == 22
	mut reader := szip.open_bytes(data)!
	defer { reader.close() }
	assert reader.total()! == 0
}

fn test_to_bytes_rejects_file_archive_and_failed_write() {
	file_path := os.join_path(zip_root, 'created_file_backed.zip')
	mut file_zip := szip.open(file_path, .no_compression, .write)!
	mut rejected := false
	file_zip.to_bytes() or { rejected = true }
	assert rejected, 'to_bytes accepted a file-backed archive'
	file_zip.close()

	mut z := szip.create_bytes(.no_compression)!
	defer { z.close() }
	z.open_entry('a'.repeat(0x10000))!
	z.write_entry([u8(1)])!
	z.close_entry()
	rejected = false
	z.to_bytes() or { rejected = true }
	assert rejected, 'to_bytes accepted an archive whose entry could not be written'
}

fn test_finished_memory_archive_rejects_new_entries() {
	for finish_with_close in [false, true] {
		mut z := szip.create_bytes(.no_compression)!
		z.open_entry('a')!
		z.write_entry('first'.bytes())!
		if finish_with_close {
			z.close()
		}
		data := z.to_bytes()!
		mut rejected := 0
		z.write_entry('more'.bytes()) or { rejected += 1 }
		z.open_entry('b') or {
			assert err.msg().contains('already finished')
			rejected++
		}
		z.write_entry('hello'.bytes()) or { rejected += 1 }
		z.close_entry()
		assert rejected == 3
		assert z.total()! == 1
		assert z.to_bytes()! == data
		z.close()
		assert z.to_bytes()! == data
		mut reader := szip.open_bytes(data)!
		assert reader.total()! == 1
		reader.open_entry('a')!
		assert reader.read_entry_bytes()!.bytestr() == 'first'
		reader.close()
	}
}

fn test_failed_memory_archive_stays_failed() {
	mut z := szip.create_bytes(.no_compression)!
	defer { z.close() }
	z.open_entry('a'.repeat(0x10000))!
	mut rejected := 0
	z.to_bytes() or { rejected += 1 }
	z.write_entry('hello'.bytes()) or { rejected += 1 }
	z.open_entry('b') or { rejected += 1 }
	z.to_bytes() or { rejected += 1 }
	assert rejected == 4
}

fn make_archive_bytes() ![]u8 {
	path := os.join_path(zip_root, 'memory.zip')
	if os.exists(path) {
		os.rm(path)!
	}
	mut writer := szip.open(path, .default_compression, .write)!
	writer.open_entry('first.txt')!
	writer.write_entry('first entry content, first entry content, first entry content'.bytes())!
	writer.close_entry()
	writer.open_entry('second.bin')!
	writer.write_entry([u8(0xff), 0, 0xff, 1, 2, 3])!
	writer.close_entry()
	writer.close()
	data := os.read_bytes(path)!
	os.rm(path)!
	return data
}

fn test_open_bytes_reads_entries_without_a_file() {
	data := make_archive_bytes()!
	mut archive := szip.open_bytes(data)!
	defer { archive.close() }
	assert archive.total()! == 2
	archive.open_entry_by_index(0)!
	assert archive.name() == 'first.txt'
	assert archive.read_entry_bytes()!.bytestr() == 'first entry content, first entry content, first entry content'
	archive.open_entry_by_index(1)!
	assert archive.name() == 'second.bin'
	second := [u8(0xff), 0, 0xff, 1, 2, 3]
	assert archive.read_entry_bytes()! == second
}

fn test_open_bytes_with_limits_bounds_entries() {
	data := make_archive_bytes()!
	mut archive := szip.open_bytes_with_limits(data, max_entry_size: 4)!
	defer { archive.close() }
	archive.open_entry_by_index(0)!
	mut rejected := false
	archive.read_entry_bytes() or {
		assert err.msg().contains('max_entry_size')
		rejected = true
	}
	assert rejected, 'oversized entry was accepted'
}

fn test_open_bytes_rejects_invalid_data() {
	mut rejected := 0
	szip.open_bytes([]u8{}) or { rejected += 1 }
	szip.open_bytes([u8(1), 2, 3]) or { rejected += 1 }
	data := make_archive_bytes()!
	truncated := data[..data.len / 2].clone()
	szip.open_bytes(truncated) or { rejected += 1 }
	assert rejected == 3
}

fn test_open_bytes_empty_archive() {
	path := os.join_path(zip_root, 'empty_memory.zip')
	mut writer := szip.open(path, .no_compression, .write)!
	writer.close()
	data := os.read_bytes(path)!
	os.rm(path)!
	mut archive := szip.open_bytes(data)!
	defer { archive.close() }
	assert archive.total()! == 0
}

fn test_append_bytes_round_trip() {
	mut z := szip.create_bytes(.default_compression)!
	z.open_entry('first.txt')!
	z.write_entry('first entry content, first entry content, first entry content'.bytes())!
	z.close_entry()
	data := z.to_bytes()!
	z.close()

	mut app := szip.append_bytes(data, .default_compression)!
	defer { app.close() }
	// Retained entries stay readable while appending.
	app.open_entry_by_index(0)!
	assert app.name() == 'first.txt'
	assert app.read_entry_bytes()!.bytestr() == 'first entry content, first entry content, first entry content'
	app.open_entry('second.txt')!
	app.write_entry('second entry content'.bytes())!
	app.close_entry()
	out := app.to_bytes()!

	mut reader := szip.open_bytes(out)!
	defer { reader.close() }
	assert reader.total()! == 2
	reader.open_entry_by_index(0)!
	assert reader.read_entry_bytes()!.bytestr() == 'first entry content, first entry content, first entry content'
	reader.open_entry_by_index(1)!
	assert reader.name() == 'second.txt'
	assert reader.read_entry_bytes()!.bytestr() == 'second entry content'
}

fn test_append_bytes_with_limits_bounds_retained_entries() {
	mut z := szip.create_bytes(.no_compression)!
	z.open_entry('big.txt')!
	z.write_entry('0123456789'.bytes())!
	z.close_entry()
	data := z.to_bytes()!
	z.close()
	mut rejected := false
	szip.append_bytes_with_limits(data, .no_compression, max_entry_size: 4) or {
		assert err.msg().contains('max_entry_size')
		rejected = true
	}
	assert rejected, 'oversized retained entry was accepted'
}

fn test_append_bytes_rejects_invalid_data() {
	mut rejected := 0
	szip.append_bytes([]u8{}, .no_compression) or { rejected += 1 }
	szip.append_bytes([u8(1), 2, 3], .no_compression) or { rejected += 1 }
	assert rejected == 2
}

fn test_missing_entry_and_binary_content() {
	path := os.join_path(zip_root, 'binary.zip')
	content := [u8(0xff), 0, 0xff]
	mut writer := szip.open(path, .no_compression, .write)!
	writer.open_entry('binary')!
	writer.write_entry(content)!
	writer.close_entry()
	writer.close()
	mut reader := szip.open(path, .no_compression, .read_only)!
	defer { reader.close() }
	mut rejected := false
	reader.open_entry('missing') or {
		assert err.msg() == 'szip: cannot open archive entry'
		rejected = true
	}
	assert rejected, 'missing archive entry was accepted'
	reader.open_entry('binary')!
	defer { reader.close_entry() }
	mut actual := []u8{len: content.len}
	assert reader.read_entry_buf(actual.data, actual.len)! == content.len
	assert actual == content
}

fn test_open_entry_prefers_exact_case_before_first_folded_match() {
	mut writer := szip.create_bytes(.no_compression)!
	defer { writer.close() }
	for name in ['README', 'readme'] {
		writer.open_entry(name)!
		writer.write_entry(name.bytes())!
		writer.close_entry()
	}
	mut reader := szip.open_bytes(writer.to_bytes()!)!
	defer { reader.close() }
	reader.open_entry('readme')!
	assert reader.name() == 'readme'
	assert reader.read_entry_bytes()!.bytestr() == 'readme'
	reader.open_entry('ReadMe')!
	assert reader.name() == 'README'
	assert reader.read_entry_bytes()!.bytestr() == 'README'
}

fn test_zip_folder_rejects_directory_links_before_writing() {
	source := os.join_path(zip_root, 'linked folder')
	real := os.join_path(source, 'real')
	os.mkdir_all(real)!
	os.write_file(os.join_path(real, 'a.txt'), 'x')!
	os.symlink(real, os.join_path(source, 'link')) or {
		$if windows {
			// Creating symlinks may require extra privileges on Windows.
			return
		}
		panic(err)
	}
	archive := os.join_path(zip_root, 'linked.zip')
	for omit in [false, true] {
		szip.zip_folder(source, archive, omit_empty_folders: omit) or {
			assert err.msg().contains('directory link')
			assert !os.exists(archive)
			continue
		}
		assert false, 'zip_folder silently accepted a directory link'
	}
}
