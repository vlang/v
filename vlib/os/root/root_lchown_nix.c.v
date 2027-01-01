module root

import os

fn C.lchown(&char, i32, i32) i32

fn root_lchown(path string, owner int, group int) ! {
	if C.lchown(&char(path.str), owner, group) != 0 {
		return os.last_error()
	}
}
