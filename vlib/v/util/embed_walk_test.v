module util

import os

fn test_embed_pattern_prefix_stops_at_the_first_wildcard() {
	assert embed_pattern_prefix('assets/images/logo.png') == 'assets/images/logo.png'
	assert embed_pattern_prefix('assets/*') == 'assets'
	assert embed_pattern_prefix('assets/images/*.png') == 'assets/images'
	assert embed_pattern_prefix('assets/images/?.png') == 'assets/images'
	assert embed_pattern_prefix('assets/[abc].png') == 'assets'
	assert embed_pattern_prefix('[abc]/x.png') == ''
	assert embed_pattern_prefix('assets/*/nested/*.png') == 'assets'
	$if windows {
		// A backslash is a separator only on Windows.
		assert embed_pattern_prefix('assets\\images\\*.png') == 'assets/images'
	} $else {
		// Elsewhere it is an ordinary file name byte, so the wildcard is in the
		// first element.
		assert embed_pattern_prefix('assets\\images\\*.png') == ''
	}
}

fn embed_test_root() !string {
	root := os.join_path(os.vtmp_dir(), 'util_embed_walk_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'sub', 'deep'))!
	os.mkdir_all(os.join_path(root, '.hidden'))!
	os.mkdir_all(os.join_path(root, '_private'))!
	for file in ['visible.v', 'sub/nested.v', 'sub/deep/deep.v', '.hidden/hidden.v',
		'_private/private.v', '.dotfile', '_underscore.v'] {
		os.write_file(os.join_path(root, file), '')!
	}
	return root
}

fn test_embed_walk_skips_hidden_and_underscore_entries() {
	root := embed_test_root()!
	defer {
		os.rmdir_all(root) or {}
	}
	walk := embed_walk(root, false)
	assert walk.files == [
		os.join_path(root, 'sub', 'deep', 'deep.v')
		os.join_path(root, 'sub', 'nested.v')
		os.join_path(root, 'visible.v')
	]
	assert walk.dirs == [
		root
		os.join_path(root, 'sub')
		os.join_path(root, 'sub', 'deep')
	]
}

fn test_embed_walk_include_all_keeps_everything() {
	root := embed_test_root()!
	defer {
		os.rmdir_all(root) or {}
	}
	walk := embed_walk(root, true)
	assert walk.files.len == 7
	assert os.join_path(root, '.dotfile') in walk.files
	assert os.join_path(root, '_underscore.v') in walk.files
	assert os.join_path(root, '_private', 'private.v') in walk.files
	assert os.join_path(root, '.hidden') in walk.dirs
	assert os.join_path(root, '_private') in walk.dirs
}

fn test_embed_walk_of_something_that_is_not_a_directory_is_empty() {
	root := embed_test_root()!
	defer {
		os.rmdir_all(root) or {}
	}
	file := os.join_path(root, 'visible.v')
	for path in [file, os.join_path(root, 'missing')] {
		walk := embed_walk(path, true)
		assert walk.files.len == 0
		assert walk.dirs.len == 0
	}
}

fn make_dir_link(link string, target string) bool {
	$if windows {
		return os.exec(['cmd', '/c', 'mklink', '/J', link, target]).exit_code == 0
	} $else {
		os.symlink(target, link) or { return false }
		return true
	}
}

fn test_embed_walk_does_not_follow_directory_links() {
	root := embed_test_root()!
	link := os.join_path(root, 'linked')
	defer {
		if os.is_link(link) {
			os.rmdir(link) or {}
		}
		os.rmdir_all(root) or {}
	}
	if !make_dir_link(link, os.join_path(root, 'sub')) {
		return
	}
	walk := embed_walk(root, true)
	assert link !in walk.dirs
	assert os.join_path(link, 'nested.v') !in walk.files
}
