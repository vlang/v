module clipboard

// OwnedClipboard releases its clipboard at scope exit in ownership mode.
@[noinit]
pub struct OwnedClipboard implements Drop {
mut:
	inner &Clipboard
}

// new_owned creates a scope-owned alternative to new.
pub fn new_owned() OwnedClipboard {
	return OwnedClipboard{
		inner: new()
	}
}

// get borrows the clipboard for the lifetime of this owner. Do not destroy it manually.
pub fn (owner &'a OwnedClipboard) get['a]() &'a Clipboard {
	assert !isnil(owner.inner)
	return owner.inner
}

// drop releases the clipboard resources and heap allocation after all users have finished.
pub fn (mut owner OwnedClipboard) drop() {
	if isnil(owner.inner) {
		return
	}
	owner.inner.destroy()
	// The owner holds the sole allocation returned by new.
	unsafe { free(owner.inner) }
	owner.inner = unsafe { nil }
}
