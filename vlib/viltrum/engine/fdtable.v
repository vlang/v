module engine

const fd_table_min = 16 // slots, a power of two

// FdTable maps the fds of the connections one worker has open to their Conns. fd numbers
// are shared by the whole process, so an array indexed by fd grows in every worker to the
// highest fd any of them opened: a million connections over 64 workers made 64 arrays of a
// million pointers, half a GiB, resident and scanned by the GC. This holds the worker's
// own fds only: open addressing with linear probing, at most half full.
// shortcut: it never shrinks (12 B per slot, as many as the worker's peak needed), as the
// pooled Conns it points to do not either.
struct FdTable {
mut:
	keys  []i32   = []i32{len: fd_table_min, init: -1}               // the fd in each slot, -1 when the slot is empty
	vals  []&Conn = []&Conn{len: fd_table_min, init: unsafe { nil }} // its connection, or nil
	n     int // fds in the table
	shift u32 = 28 // 32 - log2(keys.len): the hash's top bits pick the slot
}

// slot is where the probe for fd starts. Fibonacci hashing: a worker's fds are any
// subset of the process's and may come in strides, which fd & mask would pile up.
@[inline]
fn (t &FdTable) slot(fd int) int {
	return int((u32(fd) * u32(0x9e3779b1)) >> t.shift)
}

// get is the connection on fd, or nil.
@[direct_array_access; inline]
fn (t &FdTable) get(fd int) &Conn {
	mask := t.keys.len - 1
	mut i := t.slot(fd)
	for t.keys[i] != fd && t.keys[i] >= 0 {
		i = (i + 1) & mask
	}
	return t.vals[i] // nil in an empty slot, where the probe for an unknown fd, or -1, ends
}

// set puts c on fd, which is not in the table.
@[direct_array_access]
fn (mut t FdTable) set(fd int, c &Conn) {
	if (t.n + 1) * 2 > t.keys.len {
		t.grow()
	}
	mask := t.keys.len - 1
	mut i := t.slot(fd)
	for t.keys[i] >= 0 {
		i = (i + 1) & mask
	}
	t.keys[i] = i32(fd)
	t.vals[i] = unsafe { c }
	t.n++
}

// delete takes fd out of the table. Each later entry of its run that may sit in the
// freed slot moves back into it (backward-shift deletion), so no slot is a tombstone.
@[direct_array_access]
fn (mut t FdTable) delete(fd int) {
	if isnil(t.get(fd)) {
		return
	}
	mask := t.keys.len - 1
	mut i := t.slot(fd)
	for t.keys[i] != fd {
		i = (i + 1) & mask
	}
	mut j := i
	for {
		j = (j + 1) & mask
		k := t.keys[j]
		if k < 0 {
			break
		}
		// k moves back to i when that is no further from where its probe starts
		if (j - t.slot(k)) & mask >= (j - i) & mask {
			t.keys[i] = k
			t.vals[i] = t.vals[j]
			i = j
		}
	}
	t.keys[i] = -1
	t.vals[i] = unsafe { nil }
	t.n--
}

// grow doubles the table. cold: only past the most fds the worker ever had open.
fn (mut t FdTable) grow() {
	keys := t.keys
	vals := t.vals
	size := keys.len * 2
	t.keys = []i32{len: size, init: -1}
	t.vals = []&Conn{len: size, init: unsafe { nil }}
	t.n = 0
	t.shift--
	for i, fd in keys {
		if fd >= 0 {
			t.set(fd, vals[i])
		}
	}
}
