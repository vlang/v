// live_dir and the live views: a development build rescans its source tree on
// every use, keeping the selection the build itself used.
import io.fs
import os

const live_assets = $embed_dir('live_dir')
const live_all = $embed_dir('live_dir', all)
const live_texts = $embed_files("live_dir/**/*.txt")

fn live_dir() string {
	return os.join_path(os.dir(@FILE), 'live_dir')
}

fn live_names(filesystem fs.FS, dir string) ![]string {
	return fs.read_dir(filesystem, dir)!.map(it.name())
}

fn test_live_dir_sees_added_and_removed_files() {
	added := os.join_path(live_dir(), 'added.txt')
	os.rm(added) or {}
	defer {
		os.rm(added) or {}
	}
	live := live_assets.live()
	assert 'added.txt' !in live_names(live, '.')!
	os.write_file(added, 'added')!
	assert 'added.txt' in live_names(live, '.')!
	assert fs.read_file(live, 'added.txt')! == 'added'.bytes()
	os.rm(added)!
	assert 'added.txt' !in live_names(live, '.')!
	if _ := fs.read_file(live, 'added.txt') {
		assert false
	}
}

fn test_live_dir_sees_files_in_subdirectories() {
	added := os.join_path(live_dir(), 'sub', 'added_sub.txt')
	os.rm(added) or {}
	defer {
		os.rm(added) or {}
	}
	live := live_assets.live()
	assert 'added_sub.txt' !in live_names(live, 'sub')!
	os.write_file(added, 'deep')!
	assert 'added_sub.txt' in live_names(live, 'sub')!
	assert fs.read_file(live, 'sub/added_sub.txt')! == 'deep'.bytes()
}

fn test_live_files_keeps_the_glob_selection() {
	md := os.join_path(live_dir(), 'added.md')
	txt := os.join_path(live_dir(), 'added.txt')
	os.rm(md) or {}
	os.rm(txt) or {}
	defer {
		os.rm(md) or {}
		os.rm(txt) or {}
	}
	live := live_texts.live()
	os.write_file(md, 'md')!
	os.write_file(txt, 'txt')!
	assert 'added.md' !in live_names(live, '.')!
	assert 'added.txt' in live_names(live, '.')!
}

fn test_live_dir_hidden_rule() {
	hidden := os.join_path(live_dir(), '.added_hidden.txt')
	os.rm(hidden) or {}
	defer {
		os.rm(hidden) or {}
	}
	os.write_file(hidden, 'hidden')!
	assert '.added_hidden.txt' !in live_names(live_assets.live(), '.')!
	assert '.added_hidden.txt' in live_names(live_all.live(), '.')!
}
