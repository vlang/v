module assets

import crypto.md5
import os
import strings
import time
import veb

pub enum AssetType {
	css
	js
	all
}

pub struct Asset {
pub:
	kind          AssetType
	file_path     string
	last_modified time.Time
	include_name  string
}

pub struct AssetManager {
mut:
	css               []Asset
	js                []Asset
	cached_file_names []string
pub mut:
	// when true assets will be minified
	minify bool
	// the directory to store the cached/combined files
	cache_dir string
	// how a combined file should be named. For example for css the extension '.css'
	// will be added to the end of `combined_file_name`
	combined_file_name string = 'combined'
}

fn (mut am AssetManager) add_asset_directory(directory_path string, traversed_path string) ! {
	files := os.ls(directory_path)!
	if files.len > 0 {
		for file in files {
			full_path := os.join_path(directory_path, file)
			relative_path := os.join_path(traversed_path, file)

			if os.is_dir(full_path) {
				am.add_asset_directory(full_path, relative_path)!
			} else {
				ext := os.file_ext(full_path)
				match ext {
					'.css' { am.add(.css, full_path, relative_path)! }
					'.js' { am.add(.js, full_path, relative_path)! }
					// ignore non css/js files
					else {}
				}
			}
		}
	}
}

// handle_assets recursively walks `directory_path` and adds any assets to the asset manager
pub fn (mut am AssetManager) handle_assets(directory_path string) ! {
	return am.add_asset_directory(directory_path, '')
}

// handle_assets_at recursively walks `directory_path` and adds any assets to the asset manager.
// The include name of assets are prefixed with `prepend`
pub fn (mut am AssetManager) handle_assets_at(directory_path string, prepend string) ! {
	// remove trailing '/'
	return am.add_asset_directory(directory_path, prepend.trim_right('/'))
}

// get all assets of type `asset_type`
pub fn (am AssetManager) get_assets(asset_type AssetType) []Asset {
	return match asset_type {
		.css {
			am.css
		}
		.js {
			am.js
		}
		.all {
			mut assets := []Asset{}
			assets << am.css
			assets << am.js
			assets
		}
	}
}

// add registers an asset or replaces the same type and include name in place.
pub fn (mut am AssetManager) add(asset_type AssetType, file_path string, include_name string) ! {
	if asset_type == .all {
		return error('cannot minify asset of type "all"')
	}
	if !os.exists(file_path) {
		return error('cannot add asset: file "${file_path}" does not exist')
	}

	last_modified_unix := os.file_last_mod_unix(file_path)

	mut real_path := file_path

	if am.minify {
		// minify and cache file if it was modified
		real_path = am.minify_and_cache(asset_type, file_path, last_modified_unix)!
	}

	asset := Asset{
		kind:          asset_type
		file_path:     real_path
		last_modified: time.unix(last_modified_unix)
		include_name:  include_name
	}

	old_path := match asset_type {
		.css { add_asset(mut am.css, asset) }
		.js { add_asset(mut am.js, asset) }
		else { '' }
	}

	if am.minify && am.is_unused_cache_file(old_path) {
		os.rm(old_path)!
	}
}

// add_asset appends `asset`, or replaces the item with the same include name.
// It returns the file path of the replaced item, or an empty string.
fn add_asset(mut items []Asset, asset Asset) string {
	for i, item in items {
		if item.include_name == asset.include_name {
			items[i] = asset
			return item.file_path
		}
	}
	items << asset
	return ''
}

// is_used reports whether a registered asset points to `file_path`.
fn (am &AssetManager) is_used(file_path string) bool {
	return am.css.any(it.file_path == file_path) || am.js.any(it.file_path == file_path)
}

// is_unused_cache_file reports whether `file_path` is a cached file that no registered asset needs.
fn (am &AssetManager) is_unused_cache_file(file_path string) bool {
	name := os.file_name(file_path)
	return name in am.cached_file_names && file_path == os.join_path(am.cache_dir, name)
		&& os.exists(file_path) && !am.is_used(file_path)
}

fn (mut am AssetManager) minify_and_cache(asset_type AssetType, file_path string, last_modified i64) !string {
	if asset_type == .all {
		return error('cannot minify asset of type "all"')
	}

	if am.cache_dir == '' {
		return error('cannot minify asset: cache directory is not valid')
	} else if !os.exists(am.cache_dir) {
		os.mkdir_all(am.cache_dir)!
	}

	cache_key := am.get_cache_key(file_path, last_modified)
	output_file := '${cache_key}.${asset_type}'
	output_path := os.join_path(am.cache_dir, output_file)

	if os.exists(output_path) {
		// the output path already exists, this means that the file has
		// been minifed and cached before and hasn't changed in the meantime
		am.cached_file_names << output_file
		return output_path
	} else {
		// check if the file has been minified before, but is modified.
		// if that's the case we remove the old cached file, unless an asset still uses it
		cached_files := os.ls(am.cache_dir)!
		hash := cache_key.all_before('-')
		for file in cached_files {
			old_path := os.join_path(am.cache_dir, file)
			if file.starts_with(hash) && !am.is_used(old_path) {
				os.rm(old_path)!
			}
		}
	}

	txt := os.read_file(file_path)!
	minified := match asset_type {
		.css { minify_css(txt) }
		.js { minify_js(txt) }
		else { '' }
	}

	os.write_file(output_path, minified)!

	am.cached_file_names << output_file
	return output_path
}

fn (mut am AssetManager) get_cache_key(file_path string, last_modified i64) string {
	abs_path := if os.is_abs_path(file_path) { file_path } else { os.resource_abs_path(file_path) }
	hash := md5.sum(abs_path.bytes())
	return '${hash.hex()}-${last_modified}'
}

// cleanup_cache removes all files in the cache directory that aren't cached at the time
// this function is called
pub fn (mut am AssetManager) cleanup_cache() ! {
	if am.cache_dir == '' {
		return error('[veb.assets]: cache directory is not valid')
	}
	cached_files := os.ls(am.cache_dir)!

	// loop over all the files in the cache directory. If a file isn't cached, remove it
	for file in cached_files {
		ext := os.file_ext(file)
		if ext !in ['.css', '.js'] || file in am.cached_file_names {
			continue
		} else if !file.starts_with(am.combined_file_name) {
			os.rm(os.join_path(am.cache_dir, file))!
		}
	}
}

// check if an asset is already added to the asset manager
pub fn (am AssetManager) exists(asset_type AssetType, include_name string) bool {
	assets := am.get_assets(asset_type)

	return assets.any(it.include_name == include_name)
}

// include css/js files in your veb app from templates
// Usage example:
// ```html
// @{app.am.include(.css, 'main.css')}
// ```
pub fn (am AssetManager) include(asset_type AssetType, include_name string) veb.RawHtml {
	assets := am.get_assets(asset_type)
	for asset in assets {
		if asset.include_name == include_name {
			// always add link/src from root of web server ('/css/main.css'),
			// but leave absolute paths intact
			mut real_path := asset.file_path
			if real_path[0] != `/` && !os.is_abs_path(real_path) {
				real_path = '/${asset.file_path}'
			}

			return match asset_type {
				.css {
					'<link rel="stylesheet" href="${real_path}">'
				}
				.js {
					'<script src="${real_path}"></script>'
				}
				else {
					eprintln('[veb.assets] can only include css or js assets')
					''
				}
			}
		}
	}
	eprintln('[veb.assets] no asset with include name "${include_name}" exists!')
	return ''
}

// combine assets of type `asset_type` into a single file and return the outputted file path.
// If you call `combine` with asset type `all` the function will return an empty string,
// the minified files will be available at `combined_file_name`.`asset_type`
pub fn (mut am AssetManager) combine(asset_type AssetType) !string {
	if asset_type == .all {
		am.combine(.css)!
		am.combine(.js)!
		return ''
	}
	if am.cache_dir == '' {
		return error('cannot combine assets: cache directory is not valid')
	} else if !os.exists(am.cache_dir) {
		os.mkdir_all(am.cache_dir)!
	}

	assets := am.get_assets(asset_type)
	combined_file_path := os.join_path(am.cache_dir, '${am.combined_file_name}.${asset_type}')
	mut f := os.create(combined_file_path)!

	for asset in assets {
		bytes := os.read_bytes(asset.file_path)!
		f.write(bytes)!
		f.write_string('\n')!
	}

	f.close()

	return combined_file_path
}

// TODO: implement proper minification
// minify_css trims lines while preserving selector whitespace and escaped line breaks.
@[manualfree]
pub fn minify_css(css string) string {
	// A string continuation consumes its newline, while an inserted space becomes string data.
	// Preserve these inputs, including meaningful indentation on the following line.
	if css.contains('\\\n') || css.contains('\\\r') || css.contains('\\\f') {
		return css.trim_space()
	}
	mut lines := css.split('\n')
	// estimate arbitrary number of characters for a line of css
	mut sb := strings.new_builder(lines.len * 20)
	defer {
		unsafe { sb.free() }
	}

	for line in lines {
		trimmed := line.trim_space()
		if trimmed != '' {
			if sb.len > 0 {
				sb.write_u8(` `)
			}
			sb.write_string(trimmed)
		}
	}

	return sb.str()
}

// js_before_line_comment returns the code part of one JS line: a `//` comment
// marker outside a quoted string or a `/* ... */` block comment ends it, so a
// joined line cannot be swallowed by the comment of the line before it.
// `in_block_start` and `in_template_start` say whether a block comment or a
// template literal is open at the start of the line; the second and third
// return values say whether one is still open at its end. Block comments
// themselves are kept. Regex literals and `${}` inside template literals are
// not distinguished.
fn js_before_line_comment(line string, in_block_start bool, in_template_start bool) (string, bool, bool) {
	mut in_block := in_block_start
	mut quote := if in_template_start { u8(`\``) } else { u8(0) }
	mut i := 0
	for i < line.len {
		c := line[i]
		if in_block {
			if c == `*` && i + 1 < line.len && line[i + 1] == `/` {
				in_block = false
				i += 2
				continue
			}
		} else if quote != 0 {
			if c == `\\` {
				// Skip the escaped character, which may be the closing quote.
				i += 2
				continue
			}
			if c == quote {
				quote = 0
			}
		} else if c == `\\` {
			// Skip an escaped character outside a string too, e.g. `\/` in a
			// regex literal, so `/^https?:\/\//` does not start a comment.
			i += 2
			continue
		} else if c == `'` || c == `"` || c == `\`` {
			quote = c
		} else if c == `/` && i + 1 < line.len && line[i + 1] == `*` {
			// A `//` inside a block comment, e.g. a URL in a licence banner,
			// must not cut the line before the closing `*/`.
			in_block = true
			i += 2
			continue
		} else if c == `/` && i + 1 < line.len && line[i + 1] == `/` {
			return line[..i], false, false
		}
		i++
	}
	return line, in_block, quote == `\``
}

// TODO: implement proper minification
// minify_js removes blank lines and line comments while preserving line breaks
// for automatic semicolon insertion and whitespace inside template literals.
@[manualfree]
pub fn minify_js(js string) string {
	mut lines := js.split('\n')
	// estimate arbitrary number of characters for a line of js
	mut sb := strings.new_builder(lines.len * 40)
	defer {
		unsafe { sb.free() }
	}

	mut in_block_comment := false
	mut in_template := false
	for line in lines {
		code, still_in_block, still_in_template := js_before_line_comment(line, in_block_comment,
			in_template)
		in_block_comment = still_in_block
		trimmed := if in_template && still_in_template {
			code
		} else if in_template {
			code.trim_space_right()
		} else if still_in_template {
			code.trim_space_left()
		} else {
			code.trim_space()
		}
		if in_template || trimmed != '' {
			if sb.len > 0 {
				sb.write_u8(`\n`)
			}
			sb.write_string(trimmed)
		}
		in_template = still_in_template
	}

	return sb.str()
}
