module tempname

import os
import time

// unique_token returns a process-local suffix for temporary paths. The monotonic timestamp
// distinguishes sequential calls, while the stack address distinguishes concurrent workers.
pub fn unique_token() string {
	stack_marker := u8(0)
	stack_id := uint(voidptr(&stack_marker))
	return '${os.getpid()}.${time.sys_mono_now()}.${stack_id}'
}

// compact_unique_token preserves the process, timestamp and stack identity used by
// unique_token, encoding the same integers in hexadecimal for shorter paths.
pub fn compact_unique_token() string {
	stack_marker := u8(0)
	stack_id := uint(voidptr(&stack_marker))
	return '${os.getpid():x}.${time.sys_mono_now():x}.${stack_id:x}'
}
