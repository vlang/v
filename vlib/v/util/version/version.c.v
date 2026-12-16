module version

// vhash returns the build hash injected by gen_vc into the C bootstrap, if available.
pub fn vhash() string {
	$if native ? {
		return ''
	} $else {
		mut buf := [50]u8{}
		buf[0] = 0
		unsafe {
			bp := &u8(&buf[0])
			C.snprintf(&char(bp), 50, c'%s', C.V_COMMIT_HASH)
			return tos_clone(bp)
		}
	}
}
