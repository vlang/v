// Coverage for the parts of `veb.assets` that `assets_test.v` does not reach.
//
// `assets_test.v` drives `add`, `combine`, `include` and `cleanup_cache` through
// real files. What it never touches directly are the two minifiers — they are
// only observed as "the combined file has three lines" — and `exists`, which
// decides whether `add` should replace an entry.
//
// `minify_css` and `minify_js` are pure string functions, so their behaviour
// is asserted exactly. Both trim and join non-empty lines with spaces.
import os
import veb.assets

const lookup_dir = os.join_path(os.vtmp_dir(), 'veb_assets_lookup_test_${os.getpid()}')
const lookup_css = os.join_path(lookup_dir, 'in.css')
const lookup_js = os.join_path(lookup_dir, 'in.js')

fn testsuite_begin() {
	os.mkdir_all(lookup_dir) or { panic(err) }
	os.write_file(lookup_css, '.a { color: red; }') or { panic(err) }
	os.write_file(lookup_js, 'var a = 1;') or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(lookup_dir) or {}
}

// Without minification, each manager can register the same read-only sources.
fn lookup_manager() !assets.AssetManager {
	mut am := assets.AssetManager{ cache_dir: lookup_dir }
	am.add(.css, lookup_css, 'a.css')!
	am.add(.js, lookup_js, 'a.js')!
	return am
}

// ---------------------------------------------------------------------
// exists
// ---------------------------------------------------------------------

fn test_exists_finds_a_registered_include_name() {
	am := lookup_manager()!
	assert am.exists(.css, 'a.css') == true
	assert am.exists(.js, 'a.js') == true
}

fn test_exists_rejects_an_unregistered_include_name() {
	am := lookup_manager()!
	assert am.exists(.css, 'a.js') == false
	assert am.exists(.js, 'a.css') == false
	assert am.exists(.css, 'not-registered.css') == false
	assert am.exists(.css, '') == false
}

fn test_exists_is_keyed_by_asset_type() {
	am := lookup_manager()!
	// The same include name under a different type is a different asset.
	assert am.exists(.css, 'a.css') == true
	assert am.exists(.js, 'a.css') == false
	assert am.exists(.css, 'a.js') == false
	// `.all` is not a type anything is registered under, but `get_assets(.all)`
	// returns the css and js lists concatenated, so an include name that
	// exists under either type answers true.
	assert am.exists(.all, 'a.css') == true
	assert am.exists(.all, 'a.js') == true
	assert am.exists(.all, 'not-registered.css') == false
}

// ---------------------------------------------------------------------
// get_assets
// ---------------------------------------------------------------------

fn test_get_assets_returns_only_the_requested_type() {
	am := lookup_manager()!
	css_assets := am.get_assets(.css)
	assert css_assets.len == 1
	assert css_assets[0].include_name == 'a.css'
	js_assets := am.get_assets(.js)
	assert js_assets.len == 1
	assert js_assets[0].include_name == 'a.js'
	// Without `minify` set, `add` registers the path it was given, so the
	// cache directory is not involved at all.
	assert css_assets[0].file_path == lookup_css
	assert js_assets[0].file_path == lookup_js
}

fn test_get_assets_of_all_is_css_then_js() {
	am := lookup_manager()!
	every := am.get_assets(.all)
	assert every.len == 2
	assert every[0].kind == .css
	assert every[1].kind == .js
}

fn test_get_assets_of_an_empty_manager_is_empty() {
	am := assets.AssetManager{}
	assert am.get_assets(.css).len == 0
	assert am.get_assets(.js).len == 0
	assert am.get_assets(.all).len == 0
}

// ---------------------------------------------------------------------
// minify_css and minify_js
// ---------------------------------------------------------------------

fn test_minify_css_trims_each_line() {
	// Each non-empty line keeps a separating space so CSS tokens stay distinct.
	assert assets.minify_css('.one {\n\tcolor: #336699;\n}\n') == '.one { color: #336699; }'
}

fn test_minify_css_drops_blank_lines() {
	assert assets.minify_css('a { b: c }\n\n\nd { e: f }\n') == 'a { b: c } d { e: f }'
	assert assets.minify_css('   \n\t\n  \n') == ''
	assert assets.minify_css('\n\n') == ''
	assert assets.minify_css('') == ''
}

fn test_minify_css_keeps_a_single_line_as_is() {
	assert assets.minify_css('no newline') == 'no newline'
	// `trim_space` removes the carriage return as well, so a CRLF document
	// minifies to the same as an LF one.
	assert assets.minify_css('\r\n a \r\n b \r\n') == 'a b'
}

fn test_minify_js_joins_lines_with_a_space() {
	assert assets.minify_js('var a = 1;\nvar b = 2;\n') == 'var a = 1; var b = 2;'
	assert assets.minify_js('') == ''
}

fn test_minifiers_drop_blank_lines_and_js_line_comments() {
	// NOTE: neither minifier does full minification. A `/* */` comment survives
	// in CSS, and attribute order is preserved: both are still
	// `TODO: implement proper minification` upstream. This asserts what the
	// code does today rather than what a minifier should do.
	css := 'a {\n  /* keep */\n  color: red;\n}\n'
	assert assets.minify_css(css) == 'a { /* keep */ color: red; }'
	// A `//` line comment is dropped so it cannot swallow the next line.
	js := '// note\nvar a = 1;\n'
	assert assets.minify_js(js) == 'var a = 1;'
}
