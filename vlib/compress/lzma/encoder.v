module lzma

// EncodeOptions controls LZMA1 encoding.
struct EncodeOptions {
pub:
	lc        int = 3
	lp        int
	pb        int = 2
	dict_size int = 8 * 1024 * 1024
	level     int = 6
}

// The encoder keeps every LZMA probability in one flat array. These offsets
// describe that private layout; decoders only care about the sequence of
// coded decisions, not about where the probabilities live in memory. Only the
// models this encoder emits are laid out: it writes literals and new matches,
// never repeated-distance matches.
const enc_num_states = 12
const enc_num_pos_states = 16
const enc_match_min_len = 2
const enc_match_max_len = 273
const enc_is_match_off = 0
const enc_is_match_size = enc_num_states * enc_num_pos_states
const enc_is_rep_off = enc_is_match_off + enc_is_match_size
const enc_pos_slot_off = enc_is_rep_off + enc_num_states
const enc_pos_spec_off = enc_pos_slot_off + 4 * 64
const enc_align_off = enc_pos_spec_off + 128
const enc_len_off = enc_align_off + 16
// Layout of one length coder: choice, choice2, 16 low trees of 8
// entries, 16 mid trees of 8 entries, one 256-entry high tree.
const enc_len_size = 2 + 16 * 8 + 16 * 8 + 256
const enc_literal_off = enc_len_off + 2 * enc_len_size
const enc_prob_init = 1024

// RangeEncoder is the LZMA range coder. It mirrors the arithmetic used by the
// decoder: low is 64-bit so the carry out of the 32-bit range can be kept, and
// pending 0xFF bytes are delayed through cache/cache_size.
struct RangeEncoder {
mut:
	low        u64
	range      u32 = 0xFFFFFFFF
	cache      u8
	cache_size u64 = 1
	out        []u8
}

// shift_low emits the pending top byte and any delayed 0xFF bytes.
fn (mut rc RangeEncoder) shift_low() {
	low32 := u32(rc.low)
	high := u32(rc.low >> 32)
	if low32 < 0xFF000000 || high != 0 {
		mut temp := rc.cache
		for {
			rc.out << u8((u32(temp) + high) & 0xFF)
			temp = 0xFF
			rc.cache_size--
			if rc.cache_size == 0 {
				break
			}
		}
		rc.cache = u8(low32 >> 24)
	}
	rc.cache_size++
	rc.low = u64(low32 << 8)
}

// encode_bit codes one bit with the given probability and returns the updated
// probability, exactly as the decoder updates its copy.
fn (mut rc RangeEncoder) encode_bit(prob u16, bit u32) u16 {
	bound := (rc.range >> 11) * u32(prob)
	mut p := u32(prob)
	if bit == 0 {
		rc.range = bound
		p += (2048 - p) >> 5
	} else {
		rc.low += u64(bound)
		rc.range -= bound
		p -= p >> 5
	}
	if rc.range < 0x1000000 {
		rc.range <<= 8
		rc.shift_low()
	}
	return u16(p)
}

// encode_direct_bits codes num_bits bits of value without a probability model.
fn (mut rc RangeEncoder) encode_direct_bits(value u32, num_bits int) {
	for i := num_bits - 1; i >= 0; i-- {
		rc.range >>= 1
		if ((value >> u32(i)) & 1) != 0 {
			rc.low += u64(rc.range)
		}
		if rc.range < 0x1000000 {
			rc.range <<= 8
			rc.shift_low()
		}
	}
}

// flush writes the five bytes that terminate a range-coded stream.
fn (mut rc RangeEncoder) flush() []u8 {
	for _ in 0 .. 5 {
		rc.shift_low()
	}
	return rc.out
}

// Lzma1Encoder holds the probability model, the LZMA state machine and the
// hash-chain match finder used to parse the input.
struct Lzma1Encoder {
mut:
	rc          RangeEncoder
	probs       []u16
	data        []u8
	lc          int
	pb_mask     int
	lp_mask     int
	dict_size   int
	max_depth   int
	nice_len    int
	state       int
	reps        [4]u32
	head        []i32
	prev        []i32
	hash_mask   int
	window_mask int
	next_insert int
}

// new_lzma1_encoder validates the options and allocates the model and match
// finder for data.
fn new_lzma1_encoder(data []u8, opts EncodeOptions) !Lzma1Encoder {
	if opts.lc < 0 || opts.lc > 8 {
		return error('lzma: lc must be 0..8, got ${opts.lc}')
	}
	if opts.lp < 0 || opts.lp > 4 {
		return error('lzma: lp must be 0..4, got ${opts.lp}')
	}
	if opts.pb < 0 || opts.pb > 4 {
		return error('lzma: pb must be 0..4, got ${opts.pb}')
	}
	if opts.lc + opts.lp > 4 {
		return error('lzma: lc + lp must be at most 4, got ${opts.lc + opts.lp}')
	}
	if opts.dict_size < 4096 {
		return error('lzma: dictionary size must be at least 4096, got ${opts.dict_size}')
	}
	// Cap the match finder window by the input length: positions never
	// exceed data.len, so a bigger window only wastes memory.
	window_limit := if data.len < opts.dict_size { data.len + 1 } else { opts.dict_size }
	mut window_size := 1
	for window_size < window_limit {
		window_size <<= 1
	}
	mut hash_bits := 10
	for (1 << hash_bits) < window_size && hash_bits < 20 {
		hash_bits++
	}
	level := if opts.level < 0 {
		0
	} else if opts.level > 9 {
		9
	} else {
		opts.level
	}
	max_depth := 8 + level * 8
	return Lzma1Encoder{
		probs:       []u16{len: enc_literal_off + (0x300 << (opts.lc + opts.lp)), init: enc_prob_init}
		data:        data
		lc:          opts.lc
		pb_mask:     (1 << opts.pb) - 1
		lp_mask:     (1 << opts.lp) - 1
		dict_size:   opts.dict_size
		max_depth:   max_depth
		nice_len:    if max_depth + 32 < enc_match_max_len {
			max_depth + 32
		} else {
			enc_match_max_len
		}
		head:        []i32{len: 1 << hash_bits, init: -1}
		prev:        []i32{len: window_size, init: -1}
		hash_mask:   (1 << hash_bits) - 1
		window_mask: window_size - 1
	}
}

// hash_at returns the bucket of the three bytes starting at pos.
fn (e &Lzma1Encoder) hash_at(pos int) int {
	h := (u32(e.data[pos]) << 16) | (u32(e.data[pos + 1]) << 8) | u32(e.data[pos + 2])
	return int(h & u32(e.hash_mask))
}

// insert adds pos to its hash chain so later positions can match against it.
fn (mut e Lzma1Encoder) insert(pos int) {
	if pos + 2 >= e.data.len {
		return
	}
	h := e.hash_at(pos)
	k := pos & e.window_mask
	e.prev[k] = e.head[h]
	e.head[h] = i32(pos)
}

// find_match returns the longest match at pos as (length, offset), or (0, 0)
// when nothing of length two or more is available. Only matches inside the
// dictionary window and before pos are considered.
fn (mut e Lzma1Encoder) find_match(pos int) (int, int) {
	n := e.data.len
	if pos + 2 >= n {
		return 0, 0
	}
	max_len := if n - pos < enc_match_max_len { n - pos } else { enc_match_max_len }
	mut best_len := 1
	mut best_dist := 0
	mut cand := e.head[e.hash_at(pos)]
	mut depth := e.max_depth
	for cand >= 0 && depth > 0 {
		delta := pos - int(cand)
		if delta <= 0 || delta > e.dict_size {
			break
		}
		if best_len >= max_len {
			break
		}
		if e.data[int(cand) + best_len] == e.data[pos + best_len] {
			mut l := 0
			for l < max_len && e.data[int(cand) + l] == e.data[pos + l] {
				l++
			}
			if l > best_len {
				best_len = l
				best_dist = delta
				if l >= max_len || l >= e.nice_len {
					break
				}
			}
		}
		cand = e.prev[int(cand) & e.window_mask]
		depth--
	}
	if best_len >= enc_match_min_len {
		return best_len, best_dist
	}
	return 0, 0
}

// bit codes one bit through the probability at idx.
fn (mut e Lzma1Encoder) bit(idx int, b u32) {
	e.probs[idx] = e.rc.encode_bit(e.probs[idx], b)
}

// tree_encode codes symbol with num_bits bits, most significant first, using a
// binary tree rooted at base + 1.
fn (mut e Lzma1Encoder) tree_encode(base int, num_bits int, symbol u32) {
	mut m := 1
	for i := num_bits - 1; i >= 0; i-- {
		b := (symbol >> u32(i)) & 1
		e.bit(base + m, b)
		m = int((u32(m) << 1) | b)
	}
}

// reverse_tree_encode is tree_encode with the bits taken least significant
// first, as used for the distance model.
fn (mut e Lzma1Encoder) reverse_tree_encode(base int, num_bits int, symbol u32) {
	mut m := 1
	mut sym := symbol
	for _ in 0 .. num_bits {
		b := sym & 1
		sym >>= 1
		e.bit(base + m, b)
		m = int((u32(m) << 1) | b)
	}
}

// enc_pos_slot returns the LZMA position slot of a zero-based match distance.
fn enc_pos_slot(d u32) int {
	if d < 4 {
		return int(d)
	}
	mut n := 0
	mut w := d
	for w > 1 {
		w >>= 1
		n++
	}
	return 2 * n + int((d >> u32(n - 1)) & 1)
}

// encode_literal codes the byte at pos, using the literal context and, after a
// match, the matched-literal model against the byte at distance reps[0].
fn (mut e Lzma1Encoder) encode_literal(pos int) {
	e.bit(enc_is_match_off + e.state * enc_num_pos_states + (pos & e.pb_mask), 0)
	byte := e.data[pos]
	prev_byte := if pos > 0 { e.data[pos - 1] } else { u8(0) }
	lit_state := ((pos & e.lp_mask) << e.lc) + (int(prev_byte) >> (8 - e.lc))
	mut m := 1
	if e.state < 7 {
		for i := 7; i >= 0; i-- {
			b := (u32(byte) >> u32(i)) & 1
			e.bit(enc_literal_off + lit_state * 0x300 + m, b)
			m = int((u32(m) << 1) | b)
		}
	} else {
		// Matched literal: the context follows the byte at distance reps[0]
		// as long as the bits still agree with it. sym keeps the full
		// shifted symbol because offs is updated from sym's high bits.
		mut match_byte := u32(e.data[pos - int(e.reps[0])])
		mut offs := u32(0x100)
		mut sym := u32(byte) | 0x100
		for _ in 0 .. 8 {
			match_byte <<= 1
			b := (sym >> 7) & 1
			idx := int(offs + (match_byte & offs)) + int(sym >> 8)
			e.bit(enc_literal_off + lit_state * 0x300 + idx, b)
			sym <<= 1
			offs &= ~(match_byte ^ sym)
		}
	}
	if e.state < 4 {
		e.state = 0
	} else if e.state < 10 {
		e.state -= 3
	} else {
		e.state -= 6
	}
}

// encode_len codes a match length symbol (length - 2) with the length coder at
// base, selecting the tree by pos_state.
fn (mut e Lzma1Encoder) encode_len(base int, sym int, pos_state int) {
	if sym < 8 {
		e.bit(base, 0)
		e.tree_encode(base + 2 + pos_state * 8, 3, u32(sym))
	} else {
		e.bit(base, 1)
		if sym < 16 {
			e.bit(base + 1, 0)
			e.tree_encode(base + 2 + 128 + pos_state * 8, 3, u32(sym - 8))
		} else {
			e.bit(base + 1, 1)
			e.tree_encode(base + 258, 8, u32(sym - 16))
		}
	}
}

// encode_match codes a new (non-repeated) match of length bytes at offset
// dist, updating the state and the repeated-distance history.
fn (mut e Lzma1Encoder) encode_match(pos int, length int, dist int) {
	pos_state := pos & e.pb_mask
	e.bit(enc_is_match_off + e.state * enc_num_pos_states + pos_state, 1)
	e.bit(enc_is_rep_off + e.state, 0)
	e.state = if e.state < 7 { 7 } else { 10 }
	e.encode_len(enc_len_off, length - 2, pos_state)
	e.reps[3] = e.reps[2]
	e.reps[2] = e.reps[1]
	e.reps[1] = e.reps[0]
	e.reps[0] = u32(dist)
	d := u32(dist - 1)
	len_state := if length - 2 < 3 { length - 2 } else { 3 }
	slot := enc_pos_slot(d)
	e.tree_encode(enc_pos_slot_off + len_state * 64, 6, u32(slot))
	if d >= 4 {
		footer_bits := (slot >> 1) - 1
		base := (2 | (slot & 1)) << footer_bits
		if d < 128 {
			e.reverse_tree_encode(enc_pos_spec_off + base, footer_bits, d - u32(base))
		} else {
			e.rc.encode_direct_bits(d >> 4, footer_bits - 4)
			e.reverse_tree_encode(enc_align_off, 4, d & 0xF)
		}
	}
}

// encode_end_marker codes the marker that tells a decoder the stream is over.
// It is a match with length two and the reserved distance 0xFFFFFFFF.
fn (mut e Lzma1Encoder) encode_end_marker(pos int) {
	pos_state := pos & e.pb_mask
	e.bit(enc_is_match_off + e.state * enc_num_pos_states + pos_state, 1)
	e.bit(enc_is_rep_off + e.state, 0)
	e.state = if e.state < 7 { 7 } else { 10 }
	e.encode_len(enc_len_off, 0, pos_state)
	e.tree_encode(enc_pos_slot_off, 6, 63)
	e.rc.encode_direct_bits(0x3FFFFFF, 26)
	e.reverse_tree_encode(enc_align_off, 4, 0xF)
}

// run parses the input with a lazy greedy strategy and codes every symbol.
fn (mut e Lzma1Encoder) run() {
	n := e.data.len
	mut pos := 0
	for pos < n {
		for e.next_insert < pos {
			e.insert(e.next_insert)
			e.next_insert++
		}
		length, dist := e.find_match(pos)
		if length < enc_match_min_len {
			e.encode_literal(pos)
			pos++
			continue
		}
		if length < e.nice_len && pos + 1 < n {
			// One step of lazy evaluation: keep the match only if the next
			// position cannot start a longer one.
			e.insert(pos)
			e.next_insert = pos + 1
			next_len, _ := e.find_match(pos + 1)
			if next_len > length {
				e.encode_literal(pos)
				pos++
				continue
			}
		}
		e.encode_match(pos, length, dist)
		pos += length
	}
}

// finish codes the remaining symbols (an end marker when the size is not
// known) and flushes the range coder.
fn (mut e Lzma1Encoder) finish(end_marker bool) []u8 {
	e.run()
	if end_marker {
		e.encode_end_marker(e.data.len)
	}
	return e.rc.flush()
}

// encode_lzma1_alone encodes data as a .lzma "alone" stream: the 13-byte
// header (properties + uncompressed size) followed by a raw LZMA1 stream.
fn encode_lzma1_alone(data []u8, opts EncodeOptions) ![]u8 {
	mut enc := new_lzma1_encoder(data, opts)!
	payload := enc.finish(false)
	props := Properties{
		lc:        opts.lc
		lp:        opts.lp
		pb:        opts.pb
		dict_size: opts.dict_size
	}
	mut out := props.encode()
	mut size := u64(data.len)
	for _ in 0 .. 8 {
		out << u8(size)
		size >>= 8
	}
	out << payload
	return out
}

// encode_lzma1_raw encodes data as a raw LZMA1 range-coded stream terminated
// by an end marker.
fn encode_lzma1_raw(data []u8, opts EncodeOptions) ![]u8 {
	mut enc := new_lzma1_encoder(data, opts)!
	return enc.finish(true)
}
