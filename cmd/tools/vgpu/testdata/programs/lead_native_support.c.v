// C support files are compiled at link time: a .c file, and a header with static functions.
#flag darwin @VEXEROOT/vlib/v/bench/peak_rss.o
#insert "@VEXEROOT/vlib/os/filelock/filelock_helpers.h"

fn C.v_filelock_unlock(fd i32, start u64, length u64) i32
fn C.v_filelock_lock(fd i32, exclusive i32, immediate i32, start u64, length u64) i32

fn main() {
	println(C.v_filelock_lock(-1, 1, 1, 0, 0))
	println(C.v_filelock_unlock(-1, 0, 0))
}
