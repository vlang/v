module os

pub type FN_SA_Handler = fn (sig int)

// C.sigaction is the platform's `struct sigaction`. System-header builds use the libc
// definition; headerless builds use the per-target layout in the C preamble. `sa_handler`
// and `sa_sigaction` share storage, and `sa_mask` is the platform's sigset_t.
pub struct C.sigaction {
mut:
	sa_mask      int
	sa_sigaction voidptr
	sa_flags     i32
	sa_handler   FN_SA_Handler
}
