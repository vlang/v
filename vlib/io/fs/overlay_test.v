module fs

import io
import os

fn overlay_test_names(entries []DirEntry) []string {
	mut names := []string{cap: entries.len}
	for entry in entries {
		names << entry.name()
	}
	return names
}

fn test_overlay_reads_upper_then_base() {
	mut base := memfs()
	base.mkdir_all('dir', os.FileMode{})!
	base.write_file('base_only.txt', 'base'.bytes())!
	base.write_file('shared.txt', 'base'.bytes())!
	base.write_file('dir/base.txt', 'base'.bytes())!
	mut upper := memfs()
	upper.write_file('upper_only.txt', 'upper'.bytes())!
	upper.write_file('shared.txt', 'upper'.bytes())!
	over := overlay(base, upper)
	assert read_file(over, 'base_only.txt')! == 'base'.bytes()
	assert read_file(over, 'shared.txt')! == 'upper'.bytes()
	assert read_file(over, 'upper_only.txt')! == 'upper'.bytes()
	assert overlay_test_names(read_dir(over, '.')!) == ['base_only.txt', 'dir', 'shared.txt',
		'upper_only.txt']
	assert overlay_test_names(read_dir(over, 'dir')!) == ['base.txt']
	if _ := read_file(over, 'missing.txt') {
		assert false
	}
}

fn test_overlay_copy_up_and_base_immutability() {
	mut base := memfs()
	base.mkdir_all('tree/sub', os.FileMode{})!
	base.write_file('tree/sub/leaf.txt', 'leaf'.bytes())!
	base.write_file('plain.txt', 'plain'.bytes())!
	mut upper := memfs()
	mut over := overlay(base, upper)
	over.rename('plain.txt', 'renamed.txt')!
	assert read_file(over, 'renamed.txt')! == 'plain'.bytes()
	assert read_file(base, 'plain.txt')! == 'plain'.bytes()
	if _ := read_file(over, 'plain.txt') {
		assert false
	}
	assert read_file(upper, 'renamed.txt')! == 'plain'.bytes()
	over.rename('tree', 'moved')!
	assert read_file(over, 'moved/sub/leaf.txt')! == 'leaf'.bytes()
	assert read_file(base, 'tree/sub/leaf.txt')! == 'leaf'.bytes()
	if _ := read_file(over, 'tree/sub/leaf.txt') {
		assert false
	}
}

fn test_overlay_create_and_mkdir() {
	mut base := memfs()
	mut upper := memfs()
	mut over := overlay(base, upper)
	mut file := over.create('new.txt')!
	mut written := false
	if mut file is io.Writer {
		n := file.write('new data'.bytes())!
		assert n == 8
		written = true
	}
	file.close()
	assert written
	assert read_file(over, 'new.txt')! == 'new data'.bytes()
	assert read_file(upper, 'new.txt')! == 'new data'.bytes()
	if _ := read_file(base, 'new.txt') {
		assert false
	}
	over.mkdir_all('made/deep', os.FileMode{})!
	assert stat(over, 'made/deep')!.is_dir()
	assert stat(upper, 'made/deep')!.is_dir()
}

fn test_overlay_remove_hides_base() {
	mut base := memfs()
	base.write_file('gone.txt', 'base'.bytes())!
	base.mkdir_all('gone_dir', os.FileMode{})!
	base.write_file('gone_dir/child.txt', 'base'.bytes())!
	mut upper := memfs()
	upper.write_file('gone.txt', 'upper'.bytes())!
	mut over := overlay(base, upper)
	over.remove('gone.txt')!
	if _ := read_file(over, 'gone.txt') {
		assert false
	}
	assert read_file(base, 'gone.txt')! == 'base'.bytes()
	over.remove_all('gone_dir')!
	if _ := read_file(over, 'gone_dir/child.txt') {
		assert false
	}
	assert overlay_test_names(read_dir(over, '.')!) == []string{}
	// Recreating the path makes it visible again.
	mut file := over.create('gone.txt')!
	file.close()
	assert read_file(over, 'gone.txt')!.len == 0
}

fn test_overlay_rename_moves_merged_directory_without_reviving_removed_files() {
	mut base := memfs()
	base.mkdir_all('src/sub', os.FileMode{})!
	base.write_file('src/sub/kept.txt', 'base'.bytes())!
	base.write_file('src/sub/gone.txt', 'removed'.bytes())!
	base.write_file('src/sub/shared.txt', 'original'.bytes())!
	mut upper := memfs()
	upper.mkdir_all('src/sub', os.FileMode{})!
	upper.write_file('src/sub/shared.txt', 'replacement'.bytes())!
	mut over := overlay(base, upper)
	over.remove('src/sub/gone.txt')!
	over.rename('src', 'dst')!
	assert overlay_test_names(read_dir(over, 'dst/sub')!) == ['kept.txt', 'shared.txt']
	assert read_file(over, 'dst/sub/kept.txt')! == 'base'.bytes()
	assert read_file(over, 'dst/sub/shared.txt')! == 'replacement'.bytes()
	assert read_file(base, 'src/sub/gone.txt')! == 'removed'.bytes()
	over.mkdir_all('src', os.FileMode{})!
	assert read_dir(over, 'src')!.len == 0
}

fn test_overlay_upper_file_hides_the_base_directory_contents() {
	mut base := memfs()
	base.mkdir_all('d', os.FileMode{})!
	base.write_file('d/f', 'base'.bytes())!
	mut upper := memfs()
	upper.write_file('d', 'replacement'.bytes())!
	over := overlay(base, upper)
	assert read_file(over, 'd')! == 'replacement'.bytes()
	if _ := over.open('d/f') {
		assert false
	}
	if _ := read_file(over, 'd/f') {
		assert false
	}
	if _ := stat(over, 'd/f') {
		assert false
	}
	if _ := read_dir(over, 'd') {
		assert false
	}
}
