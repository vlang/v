module testsession

import os
import time

// A path after `\\?\` has to be absolute, with backslashes only. VTMP can be set to others.
const win_root = os.join_path(os.abs_path(os.vtmp_dir()).replace('/', '\\'),
	'testsession_win_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir_all(win_root)!
}

fn testsuite_end() {
	// `\\?\` also reaches what a failed test leaves here.
	os.rmdir_all(r'\\?\' + win_root) or {}
}

// make_folder makes the folder `path` and its parents. `os.mkdir` drops the `\\?\` prefix of a path.
fn make_folder(path string) {
	made := os.exec(['cmd', '/c', 'mkdir', path])
	assert made.exit_code == 0, made.output
}

// leave_unreachable_names makes a session folder that holds, next to an ordinary file, items that
// a plain Windows path does not reach: it drops a dot or a space at the end of a name, and takes
// a device name as the device.
fn leave_unreachable_names(name string) !string {
	dir := os.join_path(win_root, 'tsession_${name}')
	os.mkdir_all(os.join_path(dir, 'x'))!
	os.write_file(os.join_path(dir, 'x', 'in_x.txt'), 'in x')!
	extended := r'\\?\' + dir
	for file in ['x.', 'x ', 'nul'] {
		os.write_file(extended + '\\' + file, 'the file [${file}]')!
	}
	for folder in ['solo ', 'solo.'] {
		make_folder(extended + '\\' + folder)
		os.write_file(extended + '\\' + folder + '\\inner.txt', 'in [${folder}]')!
	}
	mut listed := os.ls(dir)!
	listed.sort()
	assert listed == ['nul', 'solo ', 'solo.', 'x', 'x ', 'x.']
	return dir
}

fn test_remove_deletes_names_that_a_plain_path_does_not_reach() {
	dir := leave_unreachable_names('absolute')!
	remove(dir)
	assert !os.exists(dir)
}

// VTMP can be set to any of these spellings.
fn test_remove_takes_every_spelling_of_the_folder() {
	slashes := leave_unreachable_names('slashes')!
	remove(slashes.replace('\\', '/'))
	assert !os.exists(slashes)

	dotted := leave_unreachable_names('dotted')!
	remove(os.join_path_single(win_root, r'missing\..\tsession_dotted'))
	assert !os.exists(dotted)

	extended := leave_unreachable_names('extended')!
	remove(r'\\?\' + extended)
	assert !os.exists(extended)

	relative := leave_unreachable_names('relative')!
	old := os.getwd()
	os.chdir(win_root)!
	defer {
		os.chdir(old) or {}
	}
	remove('tsession_relative')
	assert !os.exists(relative)
}

// The session links its object cache to one that all sessions share.
fn test_remove_does_not_follow_links() {
	outside := os.join_path(win_root, 'outside')
	os.mkdir_all(outside)!
	kept := os.join_path(outside, 'shared.o')
	os.write_file(kept, 'object')!
	dir := leave_unreachable_names('links')!
	for folder in [dir, r'\\?\' + dir + r'\solo '] {
		made := os.exec(['cmd', '/c', 'mklink', '/J', folder + r'\junction', outside])
		assert made.exit_code == 0, made.output
	}
	assert os.is_file(os.join_path(dir, 'junction', 'shared.o'))
	remove(dir)
	assert !os.exists(dir)
	assert os.read_file(kept)! == 'object'
}

fn test_remove_deletes_deep_and_read_only_items() {
	dir := leave_unreachable_names('deep')!
	mut deep := r'\\?\' + dir
	for deep.len < 400 {
		deep += '\\' + 'd'.repeat(50)
	}
	make_folder(deep)
	os.write_file(deep + r'\in_deep.txt', 'deep')!
	for path in [dir + r'\x\in_x.txt', dir + r'\x', r'\\?\' + dir + r'\x '] {
		made := os.exec(['attrib', '+R', path])
		assert made.exit_code == 0, made.output
	}
	remove(dir)
	assert !os.exists(dir)
}

fn leave_folder_after(delay time.Duration, next string) {
	time.sleep(delay)
	os.chdir(next) or { panic(err) }
}

// Windows does not remove the current folder of a process.
fn test_remove_tries_again_while_the_folder_is_in_use() {
	dir := leave_unreachable_names('in_use')!
	old := os.getwd()
	os.chdir(dir)!
	defer {
		os.chdir(old) or {}
	}
	remove_tree(dir) or {}
	assert os.exists(dir)
	leaving := spawn leave_folder_after(150 * time.millisecond, old)
	remove(dir)
	leaving.wait()
	assert !os.exists(dir)
}

// All the tries together sleep for half a second.
fn test_remove_stops_when_the_folder_is_gone() {
	mut quickest := time.infinite
	for i in 0 .. 3 {
		dir := os.join_path(win_root, 'tsession_gone_${i}')
		os.mkdir(dir)!
		watch := time.new_stopwatch()
		remove(dir)
		if watch.elapsed() < quickest {
			quickest = watch.elapsed()
		}
		assert !os.exists(dir)
	}
	assert quickest < 400 * time.millisecond
}
