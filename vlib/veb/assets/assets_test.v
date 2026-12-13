import veb.assets
import os

const base_cache_dir = os.join_path(os.vtmp_dir(), 'veb_assets_test_cache_${os.getpid()}')
const first_css_path = os.join_path(base_cache_dir, 'test1.css')
const second_css_path = os.join_path(base_cache_dir, 'test2.css')
const source_js_path = os.join_path(base_cache_dir, 'test1.js')
const first_css = '.one {\n\tcolor: #336699;\n}\n'
const second_css = '.two {\n\tcolor: #996633;\n}\n'

fn testsuite_begin() {
	if os.exists(base_cache_dir) {
		os.rmdir_all(base_cache_dir) or { panic(err) }
	}
	os.mkdir_all(base_cache_dir) or { panic(err) }
	os.write_file(first_css_path, first_css) or { panic(err) }
	os.write_file(second_css_path, second_css) or { panic(err) }
	os.write_file(source_js_path, '{"one": 1}\n') or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(base_cache_dir) or {}
}

// Share the source files while keeping each test's generated assets separate.
fn cache_dir(test_name string) string {
	return os.join_path(base_cache_dir, test_name)
}

fn test_add() {
	mut am := assets.AssetManager{}

	mut errored := false
	am.add(.css, 'test.css', 'test.css') or { errored = true }
	assert errored == true, 'am.add should error'

	errored = false
	am.add(.css, first_css_path, 'included.css') or {
		eprintln(err)
		errored = true
	}
	assert errored == false, 'am.add should not error'

	css_assets := am.get_assets(.css)
	assert css_assets.len == 1
	assert css_assets[0].file_path == first_css_path
	assert css_assets[0].include_name == 'included.css'
}

fn test_add_minify_missing_cache_dir() {
	mut am := assets.AssetManager{
		minify: true
	}
	mut errored := false
	am.add(.js, first_css_path, 'included.js') or {
		assert err.msg() == 'cannot minify asset: cache directory is not valid'
		errored = true
	}

	assert errored == true, 'am.add should return an error'
}

fn test_add_minified() {
	mut am := assets.AssetManager{
		minify:    true
		cache_dir: cache_dir('test_add_minified')
	}

	am.add(.js, source_js_path, 'included.js')!

	js_assets := am.get_assets(.js)
	assert js_assets.len == 1
	assert js_assets[0].file_path.starts_with(am.cache_dir) == true
}

fn test_combine() {
	mut am := assets.AssetManager{
		cache_dir: cache_dir('test_combine')
	}

	am.add(.css, first_css_path, 'test1.css')!
	am.add(.css, second_css_path, 'test2.css')!

	combined_path := am.combine(.css)!
	combined := os.read_file(combined_path)!

	expected := first_css + '\n' + second_css + '\n'
	assert combined == expected
}

fn test_combine_minified() {
	// minify test is simple for now, because assets are not properly minified yet
	mut am := assets.AssetManager{
		cache_dir: cache_dir('test_combine_minified')
		minify:    true
	}

	am.add(.css, first_css_path, 'test1.css')!
	am.add(.css, second_css_path, 'test2.css')!

	combined_path := am.combine(.css)!
	combined := os.read_file(combined_path)!

	// minified version should be 2 lines + one extra newline
	assert combined.split('\n').len == 3
}

fn test_minify_cache_last_modified() {
	mut am := assets.AssetManager{
		minify:    true
		cache_dir: cache_dir('test_cache_last_modified')
	}

	am.add(.js, source_js_path, 'included.js')!
	mut js_assets := am.get_assets(.js)
	assert js_assets.len == 1
	old_cached_path := js_assets[0].file_path

	// then we only add the file, the file is not modified so the "last modified is the same".
	// we expect that the asset manager doesn't cache a minified file if it hasn't been changed
	// the last time it was added
	am.add(.js, source_js_path, 'included.js')!

	js_assets = am.get_assets(.js)
	// check if the file isn't added twice
	assert js_assets.len == 1
	// if the file path was not modified, veb.assets didn't overwrite the file
	assert js_assets[0].file_path == old_cached_path
}

fn test_cleanup_cache() {
	mut am := assets.AssetManager{
		minify:    true
		cache_dir: cache_dir('test_cleanup_cache')
	}
	// manually make the cache dir
	os.mkdir_all(am.cache_dir) or {}

	// write a file to the cache dir isn't added to the asset manager to represent
	// a previously cached file
	path1 := os.join_path(am.cache_dir, 'test1.css')
	os.write_file(path1, 'h1 { color: red; }')!
	assert os.exists(path1) == true

	// add a file to the asset manager and write it
	am.add(.css, second_css_path, 'test2.css')!
	css_assets := am.get_assets(.css)
	// get the cached path
	assert css_assets.len == 1
	path2 := css_assets[0].file_path
	assert os.exists(path2) == true

	am.cleanup_cache()!

	// the first asset wasn't added to the asset manager, so it should not exist
	assert os.exists(path1) == false
	assert os.exists(path2) == true
}

fn test_include() {
	mut am := assets.AssetManager{}

	am.add(.css, first_css_path, 'other.css')!
	am.add(.js, source_js_path, 'js/test.js')!

	assert am.include(.css, 'other.css') == '<link rel="stylesheet" href="${first_css_path}">'
	assert am.include(.js, 'js/test.js') == '<script src="${source_js_path}"></script>'
}
