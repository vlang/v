module aerr

// ErrorKind shares its name with loop.ErrorKind, so an optional of it is
// declared under this module.
pub enum ErrorKind as i32 {
	unknown     = 0x100
	cannot_open = 0x01
}

// kind returns .cannot_open when ok is true and none otherwise.
pub fn kind(ok bool) ?ErrorKind {
	if ok {
		return .cannot_open
	}
	return none
}
