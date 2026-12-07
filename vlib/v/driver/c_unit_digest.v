module driver

import crypto.sha256

// c_unit_digest_step is the distance in bytes between the digest states that a
// CUnitDigestMemo remembers. It is a multiple of the SHA-256 block size, so a
// remembered state holds no partial block.
const c_unit_digest_step = 4096

// CUnitDigestMemo computes the SHA-256 of the C of the cached module units of one
// build. Every unit starts with the declarations of the program, so the units of
// a build share a long first part. The memo keeps the start of the last unit that
// it hashed, with the state of the digest after every c_unit_digest_step bytes of
// it. The next unit is compared with that text, byte for byte, and its digest
// continues from the last state before the first difference. The result is the
// SHA-256 of all of the unit, as sha256.hexhash returns it: only the work is shared.
@[heap]
struct CUnitDigestMemo {
mut:
	// The first `steps` whole steps of the last unit hashed. What `text` holds
	// after them is left from a longer unit, and is not read.
	text []u8
	// states[i], for i < steps, is the state of the digest after the first i + 1
	// steps of `text`.
	states []&sha256.Digest
	steps  int
	work   &sha256.Digest = sha256.new()
	// The bytes that were hashed, and those that a remembered state stood for.
	hashed_bytes i64
	reused_bytes i64
}

// hexhash returns sha256.hexhash(source).
fn (mut m CUnitDigestMemo) hexhash(source string) string {
	$if prealloc {
		// The memo outlives the arena of the module that is being compiled: its
		// text and states are allocated outside of the nested compiler arenas.
		scope := unsafe { prealloc_scope_retain_current() }
		if scope != unsafe { nil } {
			state := unsafe { prealloc_scope_suspend(scope) }
			defer {
				unsafe {
					prealloc_scope_resume(scope, state)
					prealloc_scope_release(scope)
				}
			}
			if state == unsafe { nil } {
				return sha256.hexhash(source)
			}
			return m.hexhash(source)
		}
	}
	step := c_unit_digest_step
	steps := source.len / step
	known := if m.steps < steps { m.steps } else { steps }
	mut same := 0
	for same < known {
		// Both buffers hold at least `known` whole steps.
		if unsafe { vmemcmp(&u8(m.text.data) + same * step, source.str + same * step, step) } != 0 {
			break
		}
		same++
	}
	if same > 0 {
		m.work.copy_from(m.states[same - 1])
	} else {
		m.work.reset()
	}
	if m.text.len < steps * step {
		m.text << []u8{len: steps * step - m.text.len}
	}
	for i in same .. steps {
		// The step is inside `source`, and inside `text`, which was grown to hold it.
		unsafe {
			m.work.write((source.str + i * step).vbytes(step)) or { panic(err) }
			vmemcpy(&u8(m.text.data) + i * step, source.str + i * step, step)
		}
		if i == m.states.len {
			m.states << sha256.new()
		}
		m.states[i].copy_from(m.work)
	}
	m.steps = steps
	if source.len > steps * step {
		// The rest of `source`, shorter than a step.
		unsafe {
			m.work.write((source.str + steps * step).vbytes(source.len - steps * step)) or {
				panic(err)
			}
		}
	}
	m.reused_bytes += i64(same) * step
	m.hashed_bytes += i64(source.len) - i64(same) * step
	mut sum := []u8{len: sha256.size}
	m.work.checksum_into(mut sum)
	return sum.hex()
}
