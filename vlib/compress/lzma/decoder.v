module lzma

// LZMA1 model constants, following the LZMA SDK (LzmaDec.c). The `dec_`
// prefix keeps these file-local names from clashing with the encoder's.
const dec_num_states = 12
const dec_num_states2 = 16
const dec_num_lit_states = 7
const dec_num_pos_bits_max = 4
const dec_num_pos_states_max = 1 << dec_num_pos_bits_max
const dec_num_len_to_pos_states = 4
const dec_num_pos_slot_bits = 6
const dec_start_pos_model_index = 4
const dec_end_pos_model_index = 14
const dec_num_full_distances = 1 << (dec_end_pos_model_index >> 1)
const dec_num_align_bits = 4
const dec_align_table_size = 1 << dec_num_align_bits
const dec_len_num_low_bits = 3
const dec_len_num_low_symbols = 1 << dec_len_num_low_bits
const dec_len_num_high_bits = 8
const dec_len_num_high_symbols = 1 << dec_len_num_high_bits
const dec_match_min_len = 2
const dec_bit_model_total = 1 << 11
const dec_move_bits = 5
const dec_top_value = 1 << 24
const dec_len_probs_size = 2 * (dec_num_pos_states_max << dec_len_num_low_bits) + dec_len_num_high_symbols
const dec_len_choice = 0
const dec_len_choice2 = dec_len_choice + dec_len_num_low_symbols
const dec_len_low = 0
const dec_len_high = 2 * (dec_num_pos_states_max << dec_len_num_low_bits)
// Offsets inside the flat probability array, in the SDK order.
const dec_spec_pos = 0
const dec_is_rep0_long = dec_spec_pos + dec_num_full_distances
const dec_rep_len_coder = dec_is_rep0_long + (dec_num_states2 << dec_num_pos_bits_max)
const dec_len_coder = dec_rep_len_coder + dec_len_probs_size
const dec_is_match = dec_len_coder + dec_len_probs_size
const dec_align = dec_is_match + (dec_num_states2 << dec_num_pos_bits_max)
const dec_is_rep = dec_align + dec_align_table_size
const dec_is_rep_g0 = dec_is_rep + dec_num_states
const dec_is_rep_g1 = dec_is_rep_g0 + dec_num_states
const dec_is_rep_g2 = dec_is_rep_g1 + dec_num_states
const dec_pos_slot = dec_is_rep_g2 + dec_num_states
const dec_literal = dec_pos_slot + (dec_num_len_to_pos_states << dec_num_pos_slot_bits)
const dec_base_probs = dec_literal

// Lzma1Decoder decodes a raw LZMA1 range-coded stream. Decoded bytes are kept
// as history, so LZMA2 chunks can continue the stream after state/properties
// resets without losing the dictionary.
struct Lzma1Decoder {
mut:
	props    Properties
	memlimit u64
	out      []u8
	// Probability model and LZMA state, flat like the SDK's probs array.
	probs []u16
	state u32
	rep0  u32
	rep1  u32
	rep2  u32
	rep3  u32
	// Range decoder state for the current chunk.
	input     []u8
	input_pos int
	range     u32
	code      u32
}

// new_lzma1_decoder creates a decoder for a raw LZMA1 stream. preset_dict is
// optional history placed before the decoded output; it becomes the start of
// the history and the stream position continues after it.
fn new_lzma1_decoder(props Properties, preset_dict []u8, memlimit u64) !&Lzma1Decoder {
	dec_check_props(props, memlimit)!
	preset_start := if props.dict_size >= 0 && preset_dict.len > props.dict_size {
		preset_dict.len - props.dict_size
	} else {
		0
	}
	check_output_growth(0, preset_dict.len - preset_start, memlimit - u64(props.dict_size))!
	return &Lzma1Decoder{
		props:    props
		memlimit: memlimit
		out:      preset_dict[preset_start..].clone()
		probs:    []u16{len: dec_probs_count(props.lc, props.lp), init: u16(dec_bit_model_total / 2)}
		rep0:     1
		rep1:     1
		rep2:     1
		rep3:     1
	}
}

// dec_check_props validates properties and the dictionary's fit in memlimit.
fn dec_check_props(props Properties, memlimit u64) ! {
	props.validate()!
	if u64(props.dict_size) > memlimit {
		return error('lzma: dictionary size ${props.dict_size} exceeds memlimit ${memlimit}')
	}
}

// dec_probs_count returns the number of probability slots for lc/lp.
fn dec_probs_count(lc int, lp int) int {
	return dec_base_probs + (0x300 << (lc + lp))
}

// decode_chunk decodes one range-coded chunk from input, appending exactly
// out_size bytes to the output. When out_size is negative, it decodes until
// an end marker (end_marker must be true in that case).
fn (mut d Lzma1Decoder) decode_chunk(input []u8, out_size i64, end_marker bool) ! {
	if out_size < 0 && !end_marker {
		return error('invalid lzma stream: unknown size requires an end marker')
	}
	// Nothing to decode; the stream may be empty and have no range coder.
	if out_size == 0 {
		return
	}
	if input.len < 5 {
		return error('invalid lzma stream: truncated range coder header')
	}
	if input[0] != 0 {
		return error('invalid lzma stream: range coder header must start with zero')
	}
	d.input = input
	d.input_pos = 5
	d.range = u32(0xFFFFFFFF)
	d.code = u32(input[1]) << 24 | u32(input[2]) << 16 | u32(input[3]) << 8 | u32(input[4])

	decoded := u64(d.out.len)
	if d.memlimit < u64(d.props.dict_size) {
		return error('lzma: dictionary size ${d.props.dict_size} exceeds memlimit ${d.memlimit}')
	}
	limit_left := d.memlimit - u64(d.props.dict_size)
	if decoded > limit_left {
		return error('lzma: decoded output exceeds memlimit ${d.memlimit}')
	}
	mut target := i64(-1)
	if out_size > 0 {
		if u64(out_size) > limit_left - decoded {
			return error('lzma: declared output size exceeds memlimit ${d.memlimit}')
		}
		if out_size > max_i64 - i64(d.out.len) {
			return error('lzma: output size is too large')
		}
		target = i64(d.out.len) + out_size
	}

	pb_mask := (1 << d.props.pb) - 1
	for {
		if target >= 0 && i64(d.out.len) >= target {
			return
		}
		pos := u64(d.out.len)
		pos_state := int(pos & u64(pb_mask)) << dec_num_pos_bits_max
		if d.decode_bit(dec_is_match + pos_state + int(d.state))! == 0 {
			// Literal
			check_output_growth(d.out.len, 1, limit_left)!
			prev_byte := if d.out.len > 0 { u32(d.out[d.out.len - 1]) } else { u32(0) }
			lp_mask := u32((0x100 << d.props.lp) - (0x100 >> d.props.lc))
			lit_ctx := ((pos << 8) + u64(prev_byte)) & u64(lp_mask)
			lit_base := int(3 * (lit_ctx << d.props.lc))
			if d.state < dec_num_lit_states {
				d.state = if d.state < 4 { u32(0) } else { d.state - 3 }
				mut symbol := u32(1)
				for symbol < 0x100 {
					bit := d.decode_bit(dec_literal + lit_base + int(symbol))!
					symbol = (symbol << 1) | bit
				}
				d.out << u8(symbol & 0xFF)
			} else {
				if d.rep0 == 0 || u64(d.rep0) > u64(d.out.len) {
					return error('invalid lzma stream: match distance ${d.rep0} exceeds available history ${d.out.len}')
				}
				mut match_byte := u32(d.out[d.out.len - int(d.rep0)])
				mut offs := u32(0x100)
				mut symbol := u32(1)
				for symbol < 0x100 {
					match_byte <<= 1
					bit := offs
					offs &= match_byte
					b := d.decode_bit(dec_literal + lit_base + int(offs + bit + symbol))!
					symbol = (symbol << 1) | b
					if b == 0 {
						offs ^= bit
					}
				}
				d.out << u8(symbol & 0xFF)
				d.state = if d.state < 10 { d.state - 3 } else { d.state - 6 }
			}
			continue
		}
		// Match or repeated match
		if d.decode_bit(dec_is_rep + int(d.state))! == 0 {
			d.state += dec_num_states
			match_len := d.decode_len(dec_len_coder, pos_state)!
			distance := d.decode_distance(match_len)!
			if distance == 0xFFFFFFFF {
				// End marker
				d.state -= dec_num_states
				d.range_normalize()!
				if d.code != 0 {
					return error('invalid lzma stream: non-zero code after end marker')
				}
				if target >= 0 && i64(d.out.len) < target {
					return error('invalid lzma stream: end marker before expected output size')
				}
				return
			}
			avail := d.available_history()
			if u64(distance) >= avail {
				return error('invalid lzma stream: match distance ${distance + 1} exceeds available history ${avail}')
			}
			d.rep3 = d.rep2
			d.rep2 = d.rep1
			d.rep1 = d.rep0
			d.rep0 = distance + 1
			d.state = if d.state < dec_num_states + dec_num_lit_states {
				u32(dec_num_lit_states)
			} else {
				u32(dec_num_lit_states + 3)
			}
			d.copy_match(d.rep0, match_len + dec_match_min_len, target)!
		} else {
			if d.decode_bit(dec_is_rep_g0 + int(d.state))! == 0 {
				if d.decode_bit(dec_is_rep0_long + pos_state + int(d.state))! == 0 {
					// Short repeated match: a single byte at rep0.
					d.copy_match(d.rep0, 1, target)!
					d.state = if d.state < dec_num_lit_states { u32(9) } else { u32(11) }
					continue
				}
			} else {
				mut distance := u32(0)
				if d.decode_bit(dec_is_rep_g1 + int(d.state))! == 0 {
					distance = d.rep1
				} else {
					if d.decode_bit(dec_is_rep_g2 + int(d.state))! == 0 {
						distance = d.rep2
					} else {
						distance = d.rep3
						d.rep3 = d.rep2
					}
					d.rep2 = d.rep1
				}
				d.rep1 = d.rep0
				d.rep0 = distance
			}
			d.state = if d.state < dec_num_lit_states { u32(8) } else { u32(11) }
			rep_len := d.decode_len(dec_rep_len_coder, pos_state)!
			d.copy_match(d.rep0, rep_len + dec_match_min_len, target)!
		}
	}
}

// reset_state clears the probability model, LZMA state and rep distances,
// keeping the dictionary and the stream position.
fn (mut d Lzma1Decoder) reset_state() {
	for i in 0 .. d.probs.len {
		d.probs[i] = u16(dec_bit_model_total / 2)
	}
	d.state = 0
	d.rep0 = 1
	d.rep1 = 1
	d.rep2 = 1
	d.rep3 = 1
	d.range = 0
	d.code = 0
	d.input_pos = 0
}

// reset_props switches to new properties (this also resets the model state).
fn (mut d Lzma1Decoder) reset_props(props Properties) ! {
	dec_check_props(props, d.memlimit)!
	d.props = props
	probs_len := dec_probs_count(props.lc, props.lp)
	if probs_len != d.probs.len {
		d.probs = []u16{len: probs_len, init: u16(dec_bit_model_total / 2)}
	}
	d.reset_state()
}

// output returns the decoded bytes so far, including any preset history.
fn (d &Lzma1Decoder) output() []u8 {
	return d.out
}

// available_history returns how many bytes before the write position can be
// referenced, limited by the dictionary size.
fn (d &Lzma1Decoder) available_history() u64 {
	mut avail := u64(d.out.len)
	dict := u64(d.props.dict_size)
	if avail > dict {
		avail = dict
	}
	return avail
}

// Check the logical output size before appending, including the platform's
// array length limit even when the caller supplies a larger memory budget.
fn check_output_growth(used int, growth int, limit u64) ! {
	if growth > max_int - used || u64(used) + u64(growth) > limit {
		return error('lzma: decoded output exceeds memlimit or array length limit')
	}
}

// copy_match appends count bytes copied from dist bytes back, one byte at a
// time so overlapping matches repeat correctly. When target is not negative
// the copy stops at target.
fn (mut d Lzma1Decoder) copy_match(dist u32, count u32, target i64) ! {
	if dist == 0 || u64(dist) > u64(d.out.len) {
		return error('invalid lzma stream: match distance ${dist} exceeds available history ${d.out.len}')
	}
	mut n := count
	if target >= 0 {
		rem := target - i64(d.out.len)
		if rem <= 0 {
			return
		}
		if i64(n) > rem {
			n = u32(rem)
		}
	}
	check_output_growth(d.out.len, int(n), d.memlimit - u64(d.props.dict_size))!
	for _ in 0 .. n {
		b := d.out[d.out.len - int(dist)]
		d.out << b
	}
}

// range_normalize shifts new input bytes into the range decoder while its
// range is below the top value.
fn (mut d Lzma1Decoder) range_normalize() ! {
	if d.range < u32(dec_top_value) {
		if d.input_pos >= d.input.len {
			return error('invalid lzma stream: unexpected end of input')
		}
		d.range <<= 8
		d.code = (d.code << 8) | u32(d.input[d.input_pos])
		d.input_pos++
	}
}

// decode_bit decodes one binary decision with the probability at prob_index.
fn (mut d Lzma1Decoder) decode_bit(prob_index int) !u32 {
	if prob_index < 0 || prob_index >= d.probs.len {
		return error('invalid lzma stream: probability index out of range')
	}
	d.range_normalize()!
	prob := u32(d.probs[prob_index])
	bound := (d.range >> 11) * prob
	if d.code < bound {
		d.range = bound
		d.probs[prob_index] = u16(prob + ((u32(dec_bit_model_total) - prob) >> dec_move_bits))
		return u32(0)
	}
	d.range -= bound
	d.code -= bound
	d.probs[prob_index] = u16(prob - (prob >> dec_move_bits))
	return u32(1)
}

// decode_tree decodes a bit tree of num_bits bits and returns its symbol.
fn (mut d Lzma1Decoder) decode_tree(probs_base int, num_bits int) !u32 {
	mut m := u32(1)
	for _ in 0 .. num_bits {
		b := d.decode_bit(probs_base + int(m))!
		m = (m << 1) | b
	}
	return m - (u32(1) << num_bits)
}

// decode_reverse_tree decodes a bit tree least-significant bit first.
fn (mut d Lzma1Decoder) decode_reverse_tree(probs_base int, num_bits int) !u32 {
	mut m := u32(1)
	mut symbol := u32(0)
	for i in 0 .. num_bits {
		b := d.decode_bit(probs_base + int(m))!
		m = (m << 1) | b
		symbol |= b << i
	}
	return symbol
}

// decode_len decodes a match length code (0..271) from a length coder.
fn (mut d Lzma1Decoder) decode_len(coder_base int, pos_state int) !u32 {
	choice := d.decode_bit(coder_base + dec_len_choice)!
	if choice == 0 {
		return d.decode_tree(coder_base + dec_len_low + pos_state, dec_len_num_low_bits)!
	}
	choice2 := d.decode_bit(coder_base + dec_len_choice2)!
	if choice2 == 0 {
		low := d.decode_tree(coder_base + dec_len_low + pos_state + dec_len_num_low_symbols, dec_len_num_low_bits)!
		return low + dec_len_num_low_symbols
	}
	high := d.decode_tree(coder_base + dec_len_high, dec_len_num_high_bits)!
	return high + dec_len_num_low_symbols * 2
}

// decode_distance decodes a match distance (0-based; rep0 is distance + 1).
// A return value of 0xFFFFFFFF is the end marker.
fn (mut d Lzma1Decoder) decode_distance(len u32) !u32 {
	l := int(len)
	len_state := if l < dec_num_len_to_pos_states { l } else { dec_num_len_to_pos_states - 1 }
	slot := d.decode_tree(dec_pos_slot + (len_state << dec_num_pos_slot_bits), dec_num_pos_slot_bits)!
	if slot < dec_start_pos_model_index {
		return slot
	}
	num_direct_bits := int((slot >> 1) - 1)
	mut distance := u32(2) | (slot & 1)
	if slot < dec_end_pos_model_index {
		distance <<= num_direct_bits
		distance++
		mut m := u32(1)
		mut n := num_direct_bits
		for n > 0 {
			b := d.decode_bit(dec_spec_pos + int(distance))!
			if b == 0 {
				distance += m
				m <<= 1
			} else {
				m <<= 1
				distance += m
			}
			n--
		}
		distance -= m
	} else {
		mut n := num_direct_bits - dec_num_align_bits
		for n > 0 {
			d.range_normalize()!
			d.range >>= 1
			if d.code >= d.range {
				d.code -= d.range
				distance = (distance << 1) + 1
			} else {
				distance <<= 1
			}
			n--
		}
		align_value := d.decode_reverse_tree(dec_align, dec_num_align_bits)!
		distance = (distance << dec_num_align_bits) | align_value
	}
	return distance
}

// decode_lzma1 decodes a complete raw LZMA1 stream in one call.
// expected_size < 0 means the stream is terminated by an end marker.
fn decode_lzma1(input []u8, props Properties, expected_size i64, memlimit u64) ![]u8 {
	mut d := new_lzma1_decoder(props, []u8{}, memlimit)!
	if expected_size >= 0 {
		d.decode_chunk(input, expected_size, false)!
	} else {
		d.decode_chunk(input, -1, true)!
	}
	return d.output()
}
