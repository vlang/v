// Module `fusefs` mounts a `mcp.vfs.Vfs` as a real filesystem with FUSE.
//
// The adapter is Linux-only: it needs the FUSE 3 kernel interface and the
// libfuse3 development files. On other platforms `mount` returns an error, so
// importing the module never makes a program platform-specific.
module fusefs

import mcp.vfs

// mount serves `filesystem` at `mountpoint` until it is unmounted.
//
// The mount is read-only and runs in the foreground, so the call blocks until
// `fusermount3 -u` (or an unmount) ends it. `mountpoint` must be an existing
// directory, and the program must be built with libfuse3 available.
pub fn mount(filesystem &vfs.Vfs, mountpoint string) ! {
	$if linux {
		return mount_linux(filesystem, mountpoint)
	} $else {
		return error('mcp.fusefs: FUSE mounting is only implemented on Linux')
	}
}
