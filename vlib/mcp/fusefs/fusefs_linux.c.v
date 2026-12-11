// The Linux FUSE adapter: it indexes a mounted VFS once, then answers the
// kernel's getattr, readdir, open and read calls from that index.
//
// The C side lives in fuse_shim.h so that `struct fuse_operations` is filled
// against the installed fuse.h; this file only keeps the index and the few
// exported callbacks the shim calls.
module fusefs

import mcp.vfs
import os

$if linux {
	#flag linux -D_FILE_OFFSET_BITS=64
	#flag linux -lfuse3
	#insert "@VMODROOT/vlib/mcp/fusefs/fuse_shim.h"
}

// v_mcpfs_fuse_run is the shim's entry point: it mounts `mountpoint` and
// returns when it is unmounted.
fn C.v_mcpfs_fuse_run(mountpoint &char, state voidptr) int

// MountNode is one indexed path. `kind` is 0 for a directory and 1 for a file,
// matching the values the shim compares against.
struct MountNode {
	path string
	kind int
	size i64
}

// MountState is the inode table the FUSE callbacks share through the shim's
// private data. A read-only, single threaded mount needs no lock.
struct MountState {
mut:
	nodes   map[u64]MountNode
	by_path map[string]u64
	names   map[u64][]string
	next    u64 = 2
	vfs     &vfs.Vfs
}

// mount_linux indexes `filesystem` and serves it with FUSE until unmounted.
fn mount_linux(filesystem &vfs.Vfs, mountpoint string) ! {
	if !os.is_dir(mountpoint) {
		return error('mcp.fusefs: `${mountpoint}` is not a directory')
	}
	mut state := build_mount_state(filesystem)!
	rc := C.v_mcpfs_fuse_run(mountpoint.str, voidptr(state))
	if rc != 0 {
		return error('mcp.fusefs: FUSE exited with code ${rc}')
	}
}

// build_mount_state walks the whole namespace once. The tree is immutable
// after it is built, so a single walk is enough for the life of the mount.
fn build_mount_state(filesystem &vfs.Vfs) !&MountState {
	mut state := &MountState{
		// The mount call blocks until unmounted, so the caller's Vfs outlives
		// the state that borrows it.
		vfs: unsafe { filesystem }
	}
	state.nodes[1] = MountNode{
		path: '/'
		kind: 0
	}
	state.by_path['/'] = 1
	state.index(1, '/')!
	return state
}

// index records `path`'s children under `ino` and recurses into directories.
fn (mut s MountState) index(ino u64, path string) ! {
	entries := s.vfs.read_dir(path)!
	mut names := []string{cap: entries.len}
	for entry in entries {
		name := entry.name()
		child_path := if path == '/' { '/${name}' } else { '${path}/${name}' }
		child := s.next
		s.next++
		is_dir := entry.is_dir()
		mut size := i64(0)
		if !is_dir {
			info := entry.info()!
			size = i64(info.size())
		}
		s.nodes[child] = MountNode{
			path: child_path
			kind: if is_dir { 0 } else { 1 }
			size: size
		}
		s.by_path[child_path] = child
		names << name
		if is_dir {
			s.index(child, child_path)!
		}
	}
	s.names[ino] = names
}

$if linux {
	// v_mcpfs_ino resolves a mount path to its inode, or 0 when it does not exist.
	@[export: 'v_mcpfs_ino']
	@[markused]
	fn v_mcpfs_ino(state voidptr, path &char) u64 {
		mounted := unsafe { &MountState(state) }
		requested := unsafe { path.vstring() }
		return mounted.by_path[requested] or { 0 }
	}

	// v_mcpfs_kind returns 0 for a directory and 1 for a file, or -1 for an
	// unknown inode.
	@[export: 'v_mcpfs_kind']
	@[markused]
	fn v_mcpfs_kind(state voidptr, ino u64) int {
		mounted := unsafe { &MountState(state) }
		node := mounted.nodes[ino] or { return -1 }
		return node.kind
	}

	// v_mcpfs_size returns an entry's advertised size, or -1 for an unknown
	// inode.
	@[export: 'v_mcpfs_size']
	@[markused]
	fn v_mcpfs_size(state voidptr, ino u64) i64 {
		mounted := unsafe { &MountState(state) }
		node := mounted.nodes[ino] or { return -1 }
		return node.size
	}

	// v_mcpfs_readdir returns the index-th child name of a directory inode:
	// 1 with the name filled in, 0 at the end, negative on error.
	@[export: 'v_mcpfs_readdir']
	@[markused]
	fn v_mcpfs_readdir(state voidptr, ino u64, index int, name_buf &char, name_len int) int {
		mounted := unsafe { &MountState(state) }
		names := mounted.names[ino] or { return 0 }
		if index < 0 || index >= names.len {
			return 0
		}
		name := names[index]
		if name.len + 1 > name_len {
			return -1
		}
		unsafe {
			vmemcpy(name_buf, name.str, name.len)
			name_buf[name.len] = `\0`
		}
		return 1
	}

	// v_mcpfs_read copies up to `size` bytes of a file inode at `offset`.
	@[export: 'v_mcpfs_read']
	@[markused]
	fn v_mcpfs_read(state voidptr, ino u64, offset i64, buf &char, size int) int {
		mounted := unsafe { &MountState(state) }
		node := mounted.nodes[ino] or { return -2 }
		data := mounted.vfs.read_file(node.path) or { return -5 } // -EIO
		if offset < 0 || offset >= i64(data.len) {
			return 0
		}
		available := data.len - int(offset)
		count := if size < available { size } else { available }
		unsafe {
			vmemcpy(buf, data.data + int(offset), count)
		}
		return count
	}
}
