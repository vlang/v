module crdt

import rand
import time

// LWWRegister represents a state-based Last-Write-Wins Register (LWW-Register) in CRDT.
// It stores a single value together with the timestamp and replica that wrote it.
// Concurrent writes are resolved deterministically: the newer timestamp wins, and
// equal timestamps are broken by the lexicographically greater writer identity.
// Replica identities are expected to be unique.
pub struct LWWRegister[T] {
	replica_id string
mut:
	has_value bool
	value     T
	timestamp i64
	writer    string
}

// new_lwwregister creates a new empty LWWRegister with a random replica identity.
pub fn new_lwwregister[T]() LWWRegister[T] {
	return LWWRegister[T]{
		replica_id: rand.ulid().str()
	}
}

// new_lwwregister_with_id creates a new empty LWWRegister with the given replica identity.
pub fn new_lwwregister_with_id[T](id string) LWWRegister[T] {
	return LWWRegister[T]{
		replica_id: id
	}
}

// id returns the replica identity of this register.
pub fn (r &LWWRegister[T]) id() string {
	return r.replica_id
}

// is_newer reports whether a write with the given timestamp and writer should replace
// the current contents of the register.
fn (r &LWWRegister[T]) is_newer(timestamp i64, writer string) bool {
	if !r.has_value {
		return true
	}
	if timestamp != r.timestamp {
		return timestamp > r.timestamp
	}
	return writer > r.writer
}

// get returns the current value of the register, or none if no write has been performed.
pub fn (r &LWWRegister[T]) get() ?T {
	if !r.has_value {
		return none
	}
	return r.value
}

// set writes a value using the current UTC time as its timestamp.
// Local timestamps increase strictly. set panics if the timestamp has reached max_i64.
pub fn (mut r LWWRegister[T]) set(value T) {
	mut timestamp := time.utc().unix_nano()
	if r.has_value && timestamp <= r.timestamp {
		if r.timestamp == max_i64 {
			panic('crdt: LWWRegister timestamp exhausted')
		}
		timestamp = r.timestamp + 1
	}
	r.set_with_timestamp(value, timestamp)
}

// set_with_timestamp writes a value with an explicit timestamp.
// Writes whose (timestamp, replica identity) pair is not newer than the current state
// are ignored, so local state only moves forward.
pub fn (mut r LWWRegister[T]) set_with_timestamp(value T, timestamp i64) {
	if !r.is_newer(timestamp, r.replica_id) {
		return
	}
	r.value = value
	r.timestamp = timestamp
	r.writer = r.replica_id.clone()
	r.has_value = true
}

// clone_lww_value returns an independent copy for builtin owning values, since
// generic field assignments do not get an ownership clone from the compiler.
fn clone_lww_value[T](value T) T {
	$if T is string {
		return value.clone()
	} $else $if T is $array {
		return value.clone()
	} $else $if T is $map {
		return value.clone()
	} $else {
		return value
	}
}

// merge combines another LWWRegister into this one, keeping the newer write.
// This operation is commutative, associative, and idempotent.
pub fn (mut r LWWRegister[T]) merge(other &LWWRegister[T]) {
	if !other.has_value {
		return
	}
	if r.is_newer(other.timestamp, other.writer) {
		r.value = clone_lww_value(other.value)
		r.timestamp = other.timestamp
		r.writer = other.writer.clone()
		r.has_value = true
	}
}

// == checks whether two LWWRegisters hold the same state.
pub fn (l &LWWRegister[T]) == (r &LWWRegister[T]) bool {
	if l.has_value != r.has_value {
		return false
	}
	if !l.has_value {
		return true
	}
	return l.timestamp == r.timestamp && l.writer == r.writer && l.value == r.value
}
