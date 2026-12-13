/*
 * The FUSE side of `mcp.fusefs`.
 *
 * Keeping `struct fuse_operations` here, in C compiled against the installed
 * fuse.h, means the V side never has to mirror a libfuse struct layout - a
 * mismatch there would corrupt every callback slot. The callbacks call a few
 * small exported V functions with plain C types and scalar return values.
 */
#ifndef V_MCPFS_FUSE_SHIM_H
#define V_MCPFS_FUSE_SHIM_H

#include <errno.h>
#include <fcntl.h>
#include <stdint.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

/* fuse.h refuses to compile without an explicit API version. 31 is the FUSE 3
 * baseline and the installed 3.14 headers are backwards compatible with it. */
#define FUSE_USE_VERSION 31
#include <fuse3/fuse.h>

/* Exported from V. `state` is the opaque pointer handed to fuse_main_real.
 * An inode of 0 means "not found"; kind is 0 for a directory and 1 for a file. */
extern uint64_t v_mcpfs_ino(void* state, char* path);
extern int v_mcpfs_kind(void* state, uint64_t ino);
extern int64_t v_mcpfs_size(void* state, uint64_t ino);
extern int v_mcpfs_readdir(void* state, uint64_t ino, int index, char* name, int name_len);
extern int v_mcpfs_read(void* state, uint64_t ino, int64_t offset, char* buf, int size);

static uint64_t v_mcpfs_shim_ino(const char* path) {
	return v_mcpfs_ino(fuse_get_context()->private_data, (char*)path);
}

static int v_mcpfs_shim_getattr(const char* path, struct stat* st, struct fuse_file_info* fi) {
	(void)fi;
	uint64_t ino = v_mcpfs_shim_ino(path);
	if (ino == 0) {
		return -ENOENT;
	}
	int kind = v_mcpfs_kind(fuse_get_context()->private_data, ino);
	if (kind < 0) {
		return -ENOENT;
	}
	memset(st, 0, sizeof(*st));
	st->st_ino = (ino_t)ino;
	if (kind == 0) {
		st->st_mode = S_IFDIR | 0555;
		st->st_nlink = 2;
	} else {
		st->st_mode = S_IFREG | 0444;
		st->st_nlink = 1;
		st->st_size = (off_t)v_mcpfs_size(fuse_get_context()->private_data, ino);
	}
	return 0;
}

static int v_mcpfs_shim_readdir(const char* path, void* buf, fuse_fill_dir_t filler,
	off_t offset, struct fuse_file_info* fi, enum fuse_readdir_flags flags) {
	(void)offset;
	(void)fi;
	(void)flags;
	uint64_t ino = v_mcpfs_shim_ino(path);
	if (ino == 0) {
		return -ENOENT;
	}
	if (v_mcpfs_kind(fuse_get_context()->private_data, ino) != 0) {
		return -ENOTDIR;
	}
	filler(buf, ".", NULL, 0, 0);
	filler(buf, "..", NULL, 0, 0);
	char name[1024];
	for (int index = 0;; index++) {
		int got = v_mcpfs_readdir(fuse_get_context()->private_data, ino, index, name,
			(int)sizeof(name));
		if (got <= 0) {
			break;
		}
		if (filler(buf, name, NULL, 0, 0) != 0) {
			break;
		}
	}
	return 0;
}

static int v_mcpfs_shim_open(const char* path, struct fuse_file_info* fi) {
	uint64_t ino = v_mcpfs_shim_ino(path);
	if (ino == 0) {
		return -ENOENT;
	}
	if (v_mcpfs_kind(fuse_get_context()->private_data, ino) == 0) {
		return -EISDIR;
	}
	if ((fi->flags & O_ACCMODE) != O_RDONLY) {
		return -EROFS;
	}
	fi->fh = ino;
	/* Resource sizes may be unknown until read. Let the read callback determine
	 * EOF instead of limiting reads to the catalog's advertised st_size. */
	fi->direct_io = 1;
	return 0;
}

static int v_mcpfs_shim_read(const char* path, char* buf, size_t size, off_t offset,
	struct fuse_file_info* fi) {
	(void)path;
	return v_mcpfs_read(fuse_get_context()->private_data, fi->fh, (int64_t)offset, buf,
		(int)size);
}

/* v_mcpfs_fuse_run mounts `mountpoint` read-only, in the foreground and single
 * threaded, and returns when it is unmounted. */
static int v_mcpfs_fuse_run(const char* mountpoint, void* state) {
	static struct fuse_operations ops;
	memset(&ops, 0, sizeof(ops));
	ops.getattr = v_mcpfs_shim_getattr;
	ops.readdir = v_mcpfs_shim_readdir;
	ops.open = v_mcpfs_shim_open;
	ops.read = v_mcpfs_shim_read;
	char* argv[] = {
		(char*)"mcpfs",
		(char*)mountpoint,
		(char*)"-f",
		(char*)"-s",
		(char*)"-o",
		(char*)"ro",
		NULL,
	};
	int argc = 6;
	return fuse_main_real(argc, argv, &ops, sizeof(ops), state);
}

#endif
