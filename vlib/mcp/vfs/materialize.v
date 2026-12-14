module vfs

import crypto.sha256
import json2 as json
import os
import strings

// manifest_name is the file in the materialized root that records the mapping
// from portable names back to MCP names.
const manifest_name = '.mcpfs.json'

// max_plain_path is the length above which a Windows path switches to the
// `\\?\` long-path form. It leaves room below MAX_PATH (260) for the API's
// trailing NUL and a final component.
const max_plain_path = 240

// MaterializeOptions controls a directory mirror. `refresh` drops every
// resource cache first, so contents are fetched again. `include_tools` writes
// the tool descriptor files.
pub struct MaterializeOptions {
pub:
	refresh       bool
	include_tools bool = true
}

// MaterializeReport summarizes one mirror. `skipped` lists the relative paths
// that were deliberately left out (tools when disabled) or could not be read.
pub struct MaterializeReport {
pub mut:
	files       int
	directories int
	bytes       i64
	skipped     []string
}

// ManifestEntry recovers the MCP identity of one materialized file. `kind` is
// `resource`, `tool` or `search`, and `target` is the original URI, tool name,
// or search index name.
struct ManifestEntry {
	kind   string
	target string
}

// Manifest is the JSON document written to `.mcpfs.json`.
struct Manifest {
	version int = 1
mut:
	entries map[string]ManifestEntry
}

// materialize mirrors the mounted tree into `dir`: directories, resource
// bytes, tool descriptors, the search index, and a manifest that maps every
// written file back to its MCP URI or tool name. Names are made portable for
// the local filesystem.
pub fn (v &Vfs) materialize(dir string, options MaterializeOptions) !MaterializeReport {
	if dir.trim_space() == '' {
		return error('vfs: materialize needs a directory')
	}
	root := os.abs_path(dir)
	if options.refresh {
		v.clear_caches()
	}
	os.mkdir_all(root)!
	mut report := MaterializeReport{}
	mut manifest := Manifest{
		entries: map[string]ManifestEntry{}
	}
	v.materialize_node(1, '', root, options, mut report, mut manifest)!
	os.write_file(os.join_path(root, manifest_name), json.encode(manifest, prettify: true))!
	return report
}

// clear_caches empties every server's resource cache.
fn (v &Vfs) clear_caches() {
	v.mu.lock()
	for index in 0 .. v.backends.len {
		v.backends[index].cache.clear()
	}
	v.mu.unlock()
}

// materialize_node walks one inode and its children. The tree is read-only, so
// the walk only borrows it.
fn (v &Vfs) materialize_node(
	ino u64,
	relative string,
	root string,
	options MaterializeOptions,
	mut report MaterializeReport,
	mut manifest Manifest
) ! {
	node := v.tree.nodes[int(ino) - 1]
	if node.entry.kind == .directory {
		if relative != '' {
			path := materialized_path(root, relative)
			os.mkdir_all(path)!
			report.directories++
		}
		for child in node.children {
			child_relative := if relative == '' {
				child.name
			} else {
				'${relative}/${child.name}'
			}
			v.materialize_node(child.ino, child_relative, root, options, mut report,
				mut manifest)!
		}
		return
	}
	if node.entry.kind == .tool && !options.include_tools {
		report.skipped << relative
		return
	}
	data := if node.entry.kind == .resource {
		v.read_file(relative) or {
			report.skipped << relative
			return
		}
	} else if node.entry.kind == .search {
		materialized_search_index(&v.tree)
	} else {
		v.tree.read(ino)!
	}
	path := materialized_path(root, relative)
	os.mkdir_all(os.dir(path))!
	os.write_bytes(path, data)!
	report.files++
	report.bytes += data.len
	manifest.entries[portable_relative(relative)] = manifest_entry(node)
}

// materialized_search_index lists paths using the same names as the files on disk.
fn materialized_search_index(tree &Tree) []u8 {
	mut paths := tree.merged_files().map(portable_relative(it.path))
	paths.sort()
	mut out := strings.new_builder(paths.len * 16)
	for path in paths {
		out.writeln(path)
	}
	return out.str().bytes()
}

// manifest_entry records where one materialized file came from.
fn manifest_entry(node Node) ManifestEntry {
	match node.entry.kind {
		.resource {
			uri := node.entry.attrs[attr_uri] or { '' }
			return ManifestEntry{
				kind:   'resource'
				target: uri
			}
		}
		.tool {
			name := node.entry.attrs[attr_name] or { '' }
			return ManifestEntry{
				kind:   'tool'
				target: name
			}
		}
		.search {
			return ManifestEntry{
				kind:   'search'
				target: 'search'
			}
		}
		.directory {
			return ManifestEntry{}
		}
	}
}

// materialized_path joins a relative tree path onto the root, mapping every
// component to a portable name and switching to a Windows long path when
// needed.
fn materialized_path(root string, relative string) string {
	mut path := root
	for component in relative.split('/') {
		if component == '' {
			continue
		}
		path = os.join_path(path, portable_component(component))
	}
	return long_path(path)
}

// portable_relative renders a tree-relative path with the same component
// mapping as the files on disk, so the manifest keys name real paths.
fn portable_relative(relative string) string {
	mut parts := []string{}
	for component in relative.split('/') {
		if component == '' {
			continue
		}
		parts << portable_component(component)
	}
	return parts.join('/')
}

// portable_component maps one tree name to a name every filesystem accepts.
// Unsafe bytes and literal percent signs become uppercase percent escapes, dot
// segments become their reserved names, and Windows device names get a `%`
// prefix. Overlong names use a separate SHA-256 marker from projected names.
fn portable_component(name string) string {
	mut out := strings.new_builder(name.len)
	for b in name.bytes() {
		if is_portable_byte(b) {
			out.write_u8(b)
		} else {
			out.write_string('%${b:02X}')
		}
	}
	mut result := out.str()
	if result == '' {
		result = empty_component
	}
	if result == '.' || result == '..' {
		result = encode_component(result)
	}
	if is_reserved_device_name(result) {
		result = '%${result}'
	}
	if result.len > max_component_bytes {
		return '~portable-sha256-' + sha256.hexhash(result)
	}
	return result
}

// is_portable_byte reports whether a byte may appear literally in a file name
// on every supported filesystem. The Windows forbidden set and the ASCII
// control bytes are excluded. Percent is escaped to keep the mapping distinct.
fn is_portable_byte(b u8) bool {
	if b < 32 || b == 127 || b == `%` {
		return false
	}
	return b != `\\` && b != `/` && b != `:` && b != `*` && b != `?` && b != `"` && b != `<`
		&& b != `>` && b != `|`
}

// is_reserved_device_name reports whether Windows would treat a component as a
// device instead of a file. The check is case-insensitive and ignores an
// extension, as Windows does.
fn is_reserved_device_name(name string) bool {
	base := name.all_before('.').to_upper()
	if base in ['CON', 'PRN', 'AUX', 'NUL'] {
		return true
	}
	if base.len == 4 && (base.starts_with('COM') || base.starts_with('LPT')) {
		return base[3] >= `1` && base[3] <= `9`
	}
	return false
}

// long_path switches a Windows path to the `\\?\` form when it may exceed
// MAX_PATH. Other platforms keep the path unchanged.
fn long_path(path string) string {
	$if windows {
		if path.len < max_plain_path {
			return path
		}
		absolute := os.abs_path(path)
		if absolute.starts_with('\\\\?\\') {
			return absolute
		}
		if absolute.starts_with('\\\\') {
			return '\\\\?\\UNC\\' + absolute[2..]
		}
		return '\\\\?\\' + absolute
	} $else {
		return path
	}
}
