module os

// File owns an open file until closed or moved. Standard streams are borrowed.
pub struct File implements Drop {
mut:
	cfile    voidptr // Using void* instead of FILE*
	borrowed bool
pub:
	fd int
pub mut:
	is_opened bool
}

// drop closes an owned file when its owner leaves scope.
fn (mut f File) drop() {
	if f.borrowed {
		return
	}
	$if !freestanding && !syscalls {
		if isnil(f.cfile) {
			return
		}
	}
	f.close()
}
