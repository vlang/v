import os
import veb.assets

const edge_cache_dir = os.join_path(os.vtmp_dir(), 'veb_assets_edges_test_${os.getpid()}')

fn testsuite_begin() {
	os.rmdir_all(edge_cache_dir) or {}
	os.mkdir_all(edge_cache_dir) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(edge_cache_dir) or {}
}

fn test_include_prefixes_a_relative_asset_path_with_a_slash() {
	dir := os.join_path(edge_cache_dir, 'relative')
	os.mkdir_all(dir) or { panic(err) }
	os.write_file(os.join_path(dir, 'rel.css'), '.rel {}') or { panic(err) }
	old_dir := os.getwd()
	os.chdir(dir) or { panic(err) }
	defer {
		os.chdir(old_dir) or {}
	}
	mut am := assets.AssetManager{}
	am.add(.css, 'rel.css', 'rel.css') or { panic(err) }
	assert '${am.include(.css, 'rel.css')}' == '<link rel="stylesheet" href="/rel.css">'
}

fn test_include_rejects_asset_type_all_and_unknown_names() {
	mut am := assets.AssetManager{}
	source := os.join_path(edge_cache_dir, 'source.css')
	os.write_file(source, '.x {}') or { panic(err) }
	am.add(.css, source, 'all.css') or { panic(err) }
	assert '${am.include(.all, 'all.css')}' == ''
	assert '${am.include(.css, 'missing.css')}' == ''
}

fn test_combine_all_writes_css_and_js_and_returns_an_empty_path() {
	mut am := assets.AssetManager{
		cache_dir: os.join_path(edge_cache_dir, 'combine_all')
	}
	css := os.join_path(edge_cache_dir, 'combine.css')
	js := os.join_path(edge_cache_dir, 'combine.js')
	os.write_file(css, '.a {}') or { panic(err) }
	os.write_file(js, 'a()') or { panic(err) }
	am.add(.css, css, 'a.css') or { panic(err) }
	am.add(.js, js, 'a.js') or { panic(err) }
	assert am.combine(.all)! == ''
	assert os.read_file(os.join_path(am.cache_dir, 'combined.css'))! == '.a {}\n'
	assert os.read_file(os.join_path(am.cache_dir, 'combined.js'))! == 'a()\n'
}

fn test_minify_js_keeps_an_escaped_quote_inside_a_string() {
	assert assets.minify_js("const s = 'it\\'s'; // note\nnext()") == "const s = 'it\\'s';\nnext()"
}
