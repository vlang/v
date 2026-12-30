module filesystem

import encoding.base64
import mcp
import os

// max_resource_entries bounds how many resources a filesystem exposes at
// registration, and how many entries one directory resource lists.
pub const max_resource_entries = 10_000

// directory_mime_type is the MIME type of directory resources.
pub const directory_mime_type = 'inode/directory'

// resources returns one resource per entry below the root, root included, up
// to max_resource_entries.
fn (f &FileSystem) resources() []mcp.Resource {
	mut resources := []mcp.Resource{}
	resources << f.directory_resource('.')
	for rel in f.walk_relative('.', -1, max_resource_entries - 1) {
		path := f.absolute_path(rel)
		f.resolve(path) or { continue }
		if os.is_dir(path) {
			resources << f.directory_resource(rel)
		} else {
			resources << f.file_resource(rel)
		}
	}
	return resources
}

// resource_templates returns the parameterized resources of the tree.
fn (f &FileSystem) resource_templates() []mcp.ResourceTemplate {
	return [
		mcp.ResourceTemplate{
			uri_template: 'file://{+path}'
			name:         'filesystem'
			description:  'Any file or directory below the filesystem root, addressed by its file:// URI.'
		},
	]
}

// directory_resource describes the directory at `rel`.
fn (f &FileSystem) directory_resource(rel string) mcp.Resource {
	return mcp.Resource{
		uri:         file_uri(f.absolute_path(rel))
		name:        f.entry_name(rel)
		description: 'Directory'
		mime_type:   directory_mime_type
	}
}

// file_resource describes the file at `rel`.
fn (f &FileSystem) file_resource(rel string) mcp.Resource {
	logical := f.absolute_path(rel)
	return mcp.Resource{
		uri:       file_uri(logical)
		name:      rel
		mime_type: mime_type_for(logical)
		size:      int(os.file_size(logical))
	}
}

// entry_name is the display name of a relative path: the root's base name for
// the root itself, and the relative path otherwise.
fn (f &FileSystem) entry_name(rel string) string {
	if rel == '' || rel == '.' {
		name := os.file_name(f.root)
		return if name == '' { f.root } else { name }
	}
	return rel
}

// read_resource returns the contents of one `file://` resource. Text files
// come back as `text`, binary files as base64 `blob`, and directories as a
// text listing.
pub fn (f &FileSystem) read_resource(uri string) !mcp.ReadResourceResult {
	path := path_from_uri(uri)!
	full := f.resolve(path)!
	if os.is_dir(full) {
		entries := f.os_fs.read_dir(path)!
		mut lines := []string{}
		for entry in entries {
			if lines.len >= max_resource_entries {
				lines << '... (truncated)'
				break
			}
			if entry.is_dir() {
				lines << 'd ${entry.name()}/'
			} else {
				info := entry.info() or { continue }
				lines << 'f ${entry.name()} (${info.size()} bytes)'
			}
		}
		return mcp.ReadResourceResult{
			contents: [
				mcp.ResourceContents{
					uri:       uri
					mime_type: directory_mime_type
					text:      lines.join('\n')
				},
			]
		}
	}
	data := f.read_file(path)!
	mime := mime_type_for(path)
	if is_text_data(data) {
		return mcp.ReadResourceResult{
			contents: [
				mcp.ResourceContents{
					uri:       uri
					mime_type: mime
					text:      data.bytestr()
				},
			]
		}
	}
	return mcp.ReadResourceResult{
		contents: [
			mcp.ResourceContents{
				uri:       uri
				mime_type: mime
				blob:      base64.encode(data)
			},
		]
	}
}
