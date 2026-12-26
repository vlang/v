module os

// OwnedProcess owns a synchronous process descriptor in ownership mode.
// Its child runs only during wait. Dropping an unused owner never starts it.
@[noinit]
pub struct OwnedProcess implements Drop {
mut:
	inner &Process
}

// new_owned_process creates an unstarted process, taking ownership of filename.
// Use new_process for asynchronous execution or manual pipe management.
pub fn new_owned_process(filename string) OwnedProcess {
	return OwnedProcess{
		inner: new_process(filename)
	}
}

// filename borrows the executable path while the descriptor is alive.
pub fn (owner &'a OwnedProcess) filename['a]() &'a string {
	assert !isnil(owner.inner)
	return &owner.inner.filename
}

// set_args takes ownership of the literal child arguments before the first wait.
pub fn (mut owner OwnedProcess) set_args(args []string) {
	assert !isnil(owner.inner)
	if owner.inner.status != .not_started {
		panic('cannot set arguments after OwnedProcess.wait')
	}
	// Only this owner can access or replace the private argument array.
	unsafe { owner.inner.args.free() }
	owner.inner.set_args(args)
}

// wait runs the child once and returns its exit code. Later calls return the same code.
@[manualfree]
pub fn (mut owner OwnedProcess) wait() int {
	assert !isnil(owner.inner)
	$if windows {
		// Windows may replace a relative filename while resolving the executable.
		// Keep the original allocation only until we know whether it was replaced.
		original := unsafe { owner.inner.filename }
		owner.inner.wait()
		if original.str != owner.inner.filename.str {
			unsafe { original.free() }
		}
	} $else {
		owner.inner.wait()
	}
	return owner.inner.code
}

// drop closes the descriptor and releases the storage owned by this process.
pub fn (mut owner OwnedProcess) drop() {
	if isnil(owner.inner) {
		return
	}
	// Process.free closes the handles and frees the filename, error, arguments
	// and environment. The descriptor and Windows process data are separate allocations.
	unsafe {
		owner.inner.free()
		$if windows {
			if !isnil(owner.inner.wdata) {
				free(owner.inner.wdata)
			}
		}
		free(owner.inner)
		owner.inner = nil
	}
}
