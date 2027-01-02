module waitpid_i32_decl

#include <sys/wait.h>

fn C.waitpid(pid i32, status &i32, options i32) i32

// no_child_to_reap reports whether waitpid finds no child to wait for.
pub fn no_child_to_reap() bool {
	mut status := i32(0)
	return C.waitpid(-1, &status, 0) == -1
}
