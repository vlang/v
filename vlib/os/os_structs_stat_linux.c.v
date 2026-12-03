module os

$if arm64 {
	// Linux arm64 uses the kernel's generic `struct stat`
	// (include/uapi/asm-generic/stat.h); arm64 has no header of its own.
	// Fields: st_dev, st_ino, st_mode (u32), st_nlink (u32), st_uid, st_gid, ...
	pub struct C.stat {
		st_dev        u64 // 8
		st_ino        u64 // 8
		st_mode       u32 // 4
		st_nlink      u32 // 4
		st_uid        u32 // 4
		st_gid        u32 // 4
		st_rdev       u64 // 8
		__pad1        u64 // 8
		st_size       i64 // 8
		st_blksize    i32 // 4
		__pad2        i32 // 4
		st_blocks     i64 // 8
		st_atime      i64 // 8
		st_atime_nsec u64 // 8
		st_mtime      i64 // 8
		st_mtime_nsec u64 // 8
		st_ctime      i64 // 8
		st_ctime_nsec u64 // 8
		__unused4     u32 // 4
		__unused5     u32 // 4
	}
} $else {
	// The directory entry of Linux, with its fields in the order in which glibc, musl and bionic
	// lay them out on a 64-bit (amd64) system.
	pub struct C.stat {
		st_dev        u64 // 8
		st_ino        u64 // 8
		st_nlink      u64 // 8
		st_mode       u32 // 4
		st_uid        u32 // 4
		st_gid        u32 // 4
		st_rdev       u64 // 8
		st_size       u64 // 8
		st_blksize    u64 // 8
		st_blocks     u64 // 8
		st_atime      i64 // 8
		st_atime_nsec i64 // 8
		st_mtime      i64 // 8
		st_mtime_nsec i64 // 8
		st_ctime      i64 // 8
		st_ctime_nsec i64 // 8
		__unused      [3]i64 // 24
	}
}

pub struct C.__stat64 {
	st_mode  u32
	st_size  u64
	st_mtime u64
}
