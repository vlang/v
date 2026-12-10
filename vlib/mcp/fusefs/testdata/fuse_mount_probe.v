// Run explicitly on Linux with libfuse3 installed. The child process serves
// resources whose sizes are omitted, and the parent mounts their VFS view.
module main

import mcp
import mcp.fusefs
import mcp.vfs
import os

const probe_content = 'hello from mcpfs\n'.repeat(4096)

fn serve() ! {
	mut server := mcp.new_server(name: 'fuse-probe', version: '1.0.0')
	server.add_resource(mcp.Resource{
		uri:       'test://demo/content'
		name:      'content'
		mime_type: 'text/plain'
	}, fn (_ mcp.Context, uri string) !mcp.ReadResourceResult {
		return mcp.ReadResourceResult{
			contents: [
				mcp.ResourceContents{
					uri:       uri
					mime_type: 'text/plain'
					text:      probe_content
				},
			]
		}
	})!
	server.serve_stdio()!
}

fn main() {
	if os.args.len == 2 && os.args[1] == '--serve' {
		serve() or { panic(err) }
		return
	}
	if os.args.len != 2 {
		panic('usage: fuse_mount_probe MOUNTPOINT')
	}
	mounted, _ := vfs.connect([
		vfs.ServerSpec{
			uri:     'stdio://'
			command: [os.executable(), '--serve']
		},
	], vfs.Config{}) or { panic(err) }
	defer {
		mounted.close()
	}
	fusefs.mount(mounted, os.args[1]) or { panic(err) }
}
