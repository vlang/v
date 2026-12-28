import os
import veb.assets

fn test_add_refreshes_minified_asset() {
	dir := os.join_path(os.vtmp_dir(), 'veb_assets_refresh_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'app.js')
	mut am := assets.AssetManager{
		minify:    true
		cache_dir: os.join_path(dir, 'cache')
	}
	os.write_file(path, 'let a = 1;')!
	am.add(.js, path, 'app')!
	old_path := am.get_assets(.js)[0].file_path
	mtime := os.file_last_mod_unix(path) + 10
	os.write_file(path, 'let a = 2;')!
	os.utime(path, mtime, mtime)!
	am.add(.js, path, 'app')!
	items := am.get_assets(.js)
	assert items.len == 1
	assert items[0].file_path != old_path
	assert am.include(.js, 'app') == '<script src="${items[0].file_path}"></script>'
	assert os.read_file(items[0].file_path)! == 'let a = 2;'
}

fn test_add_replaces_without_reordering_bundle() {
	dir := os.join_path(os.vtmp_dir(), 'veb_assets_replace_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	first := os.join_path(dir, 'first.css')
	second := os.join_path(dir, 'second.css')
	os.write_file(first, '.first {}')!
	os.write_file(second, '.second {}')!
	mut am := assets.AssetManager{ cache_dir: dir }
	am.add(.css, second, 'base')!
	am.add(.css, second, 'theme')!
	am.add(.css, first, 'base')!
	am.add(.css, first, 'base')!
	combined := am.combine(.css)!
	assert os.read_file(combined)! == '.first {}\n.second {}\n'
}
