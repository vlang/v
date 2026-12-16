## Description

`os.filelock` provides advisory locks on files that coordinate separate
processes, using the operating system's file locking (`flock` and record locks
on Unix, `LockFileEx` on Windows).

- `filelock.new(path)` creates a sidecar lock file that is removed again when
  the lock is released.
- `filelock.new_file(path, options)` locks an existing file. `LockOptions`
  selects a `shared` (read) or `exclusive` (write) `mode`, and an optional byte
  range with `start` and `len`.
- `acquire()` blocks until the lock is acquired, `try_acquire()` returns
  immediately, and `wait_acquire(timeout)` retries until the timeout expires.
- `release()` unlocks and closes the underlying file descriptor or handle.

```v
import os
import os.filelock
import time

fn main() {
	path := os.join_path(os.temp_dir(), 'v_filelock_example.lock')
	mut l := filelock.new(path)
	if l.try_acquire() {
		released := l.release()
		assert released
	}
	mut waited := filelock.new(path)
	if waited.wait_acquire(100 * time.millisecond) {
		released := waited.release()
		assert released
	}
}
```
