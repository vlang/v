module builtin

// tos wraps `len` readable bytes at `s` as a V string without copying.
// Keep the input storage live while using the result. It panics if `s` is nil.
// C APIs that expect a C string need a zero byte at `s[len]`.
@[unsafe]
pub fn tos(s &u8, len int) string {
	if s == 0 {
		panic('tos(): nil string')
	}
	return string{
		str: unsafe { s }
		len: len
	}
}
