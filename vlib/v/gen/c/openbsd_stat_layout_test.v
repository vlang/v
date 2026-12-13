module c

// OpenBSD keeps `__st_birthtim` after `st_gen`, at the end of `struct stat`.
// With it before `st_size`, `st_size` read `st_blksize | st_flags << 32`
// (16384 for most files), which truncated every source file bigger than
// 16 KiB that the parser read through `fstat`.
fn test_headerless_openbsd_stat_keeps_birthtime_last() {
	mut g := FlatGen.new()
	g.headerless_openbsd_stat_struct()
	c_code := g.sb.str()
	assert c_code.contains('long st_ctimensec; i64 st_size; i64 st_blocks;'), c_code
	assert c_code.trim_space().ends_with('u32 st_gen; i64 __st_birthtime; long __st_birthtimensec; };'), c_code
}
