module optimize

import v.ssa

// vrange_simplify performs a conservative value-range analysis over SSA integer
// values and uses the results to fold provably constant comparisons, branches,
// bounds checks, and singleton arithmetic. The domain is a cyclic interval of
// bit patterns (LLVM's ConstantRange): full, empty, or a clockwise half-open
// arc [lo, hi) over an integer of width w. Set operations and wrap-around
// arithmetic are exact or over-approximations; calls, memory, floats, shifts by
// non-constants, and unknown opcodes deliberately yield the full range.
// Returns true when the module changed.
pub fn vrange_simplify(mut m ssa.Module) bool {
	rebuild_use_lists(mut m)
	mut any_changed := false
	for round in 0 .. 3 {
		build_cfg(mut m)
		mut changed := false
		for fi in 0 .. m.funcs.len {
			if vrange_simplify_function(mut m, fi, round >= 2) {
				changed = true
			}
		}
		if !changed {
			break
		}
		build_cfg(mut m)
		remove_unreachable_blocks(mut m)
		build_cfg(mut m)
		rebuild_use_lists(mut m)
		prune_phi_operands(mut m)
		if simplify_phi_nodes(mut m) {
			build_cfg(mut m)
		}
		build_cfg(mut m)
		rebuild_use_lists(mut m)
		any_changed = true
	}
	return any_changed
}

// --- Range domain ---

struct Vrange {
	lo    u64
	hi    u64
	full  bool
	empty bool
}

struct VrangeSeg {
	lo u64
	hi u64 // inclusive, unsigned
}

struct VrangeSSeg {
	lo i64
	hi i64 // inclusive, signed
}

enum VrangeCmpResult {
	unknown
	always_true
	always_false
}

const vrange_max_rounds = 24
const vrange_widen_at = 6

fn vrange_mask(w int) u64 {
	if w >= 64 {
		return u64(0xffffffffffffffff)
	}
	return (u64(1) << u64(w)) - 1
}

fn vrange_full() Vrange {
	return Vrange{ full: true }
}

fn vrange_empty() Vrange {
	return Vrange{ empty: true }
}

// vrange_from_lo_size builds the clockwise arc of `size` bit patterns starting
// at `lo`. Zero or over-flowing sizes widen to the full set.
fn vrange_from_lo_size(lo u64, size u64, w int) Vrange {
	if size == 0 || size > vrange_mask(w) {
		return vrange_full()
	}
	mask := vrange_mask(w)
	start := lo & mask
	end := (start + size) & mask
	if start == end {
		return vrange_full()
	}
	return Vrange{
		lo: start
		hi: end
	}
}

fn vrange_const(v u64, w int) Vrange {
	return vrange_from_lo_size(v, 1, w)
}

fn vrange_size(r Vrange, w int) u64 {
	if r.full {
		return vrange_mask(w) + 1
	}
	if r.empty {
		return 0
	}
	return (r.hi - r.lo) & vrange_mask(w)
}

fn vrange_offset(r Vrange, p u64, w int) u64 {
	return (p - r.lo) & vrange_mask(w)
}

fn vrange_contains(r Vrange, p u64, w int) bool {
	if r.full {
		return true
	}
	if r.empty {
		return false
	}
	return vrange_offset(r, p, w) < vrange_size(r, w)
}

fn vrange_contains_arc(sup Vrange, sub Vrange, w int) bool {
	if sup.full || sub.empty {
		return true
	}
	if sub.full {
		return false
	}
	s_sub := vrange_size(sub, w)
	s_sup := vrange_size(sup, w)
	if s_sub > s_sup {
		return false
	}
	return vrange_offset(sup, sub.lo, w) <= s_sup - s_sub
}

// vrange_join is the convex hull of two arcs on the bit-pattern circle.
fn vrange_join(a Vrange, b Vrange, w int) Vrange {
	if a.empty {
		return b
	}
	if b.empty {
		return a
	}
	if a.full || b.full {
		return vrange_full()
	}
	if vrange_contains_arc(a, b, w) {
		return a
	}
	if vrange_contains_arc(b, a, w) {
		return b
	}
	points := [a.lo, a.hi, b.lo, b.hi]
	mut best := vrange_full()
	mut best_size := u64(0)
	for p in points {
		for q in points {
			if p == q {
				continue
			}
			cand := Vrange{ lo: p, hi: q }
			if !vrange_contains_arc(cand, a, w) || !vrange_contains_arc(cand, b, w) {
				continue
			}
			sz := vrange_size(cand, w)
			if sz > 0 && (best_size == 0 || sz < best_size) {
				best = cand
				best_size = sz
			}
		}
	}
	return best
}

// vrange_meet over-approximates the intersection of two arcs by the smallest
// arc containing every arc segment that lies in both operands.
fn vrange_meet(a Vrange, b Vrange, w int) Vrange {
	if a.empty || b.empty {
		return vrange_empty()
	}
	if a.full {
		return b
	}
	if b.full {
		return a
	}
	points := [a.lo, a.hi, b.lo, b.hi]
	mut result := vrange_empty()
	for p in points {
		for q in points {
			if p == q {
				continue
			}
			cand := Vrange{ lo: p, hi: q }
			if vrange_contains_arc(a, cand, w) && vrange_contains_arc(b, cand, w) {
				result = vrange_join(result, cand, w)
			}
		}
	}
	return result
}

fn vrange_span_sum(a Vrange, b Vrange, w int) u64 {
	mask := vrange_mask(w)
	sa := vrange_size(a, w)
	sb := vrange_size(b, w)
	if sa > mask - (sb - 1) {
		return 0 // full set
	}
	return sa + sb - 1
}

fn vrange_add(a Vrange, b Vrange, w int) Vrange {
	if a.empty || b.empty {
		return vrange_empty()
	}
	if a.full || b.full {
		return vrange_full()
	}
	lo := (a.lo + b.lo) & vrange_mask(w)
	return vrange_from_lo_size(lo, vrange_span_sum(a, b, w), w)
}

fn vrange_sub(a Vrange, b Vrange, w int) Vrange {
	if a.empty || b.empty {
		return vrange_empty()
	}
	if a.full || b.full {
		return vrange_full()
	}
	mask := vrange_mask(w)
	lo := (a.lo - b.hi + 1) & mask
	return vrange_from_lo_size(lo, vrange_span_sum(a, b, w), w)
}

fn vrange_mul_const(a Vrange, c u64, w int) Vrange {
	if a.empty {
		return vrange_empty()
	}
	mask := vrange_mask(w)
	factor := c & mask
	if factor == 0 {
		return vrange_const(0, w)
	}
	if a.full {
		return vrange_full()
	}
	if factor == 1 {
		return a
	}
	size := vrange_size(a, w)
	if size - 1 > mask / factor {
		return vrange_full()
	}
	span := (size - 1) * factor + 1
	return vrange_from_lo_size(a.lo * factor, span, w)
}

fn vrange_and_const(a Vrange, c u64, w int) Vrange {
	if a.empty {
		return vrange_empty()
	}
	mask := vrange_mask(w)
	bits := c & mask
	if !a.full && vrange_size(a, w) == 1 {
		return vrange_const(a.lo & bits, w)
	}
	return vrange_from_lo_size(0, bits + 1, w)
}

fn vrange_shl_const(a Vrange, shift u64, w int) Vrange {
	if a.empty {
		return vrange_empty()
	}
	if shift >= u64(w) {
		return vrange_full()
	}
	if a.full {
		return vrange_full()
	}
	mask := vrange_mask(w)
	step := u64(1) << shift
	mut result := vrange_empty()
	for seg in vrange_arc_unsigned_segments(a, w) {
		size := seg.hi - seg.lo + 1
		if size - 1 > mask / step {
			return vrange_full()
		}
		span := (size - 1) * step + 1
		result = vrange_join(result, vrange_from_lo_size(seg.lo * step, span, w), w)
	}
	return result
}

fn vrange_lshr_const(a Vrange, shift u64, w int) Vrange {
	if a.empty {
		return vrange_empty()
	}
	if shift >= u64(w) {
		return vrange_full()
	}
	if a.full {
		return vrange_full()
	}
	mut result := vrange_empty()
	for seg in vrange_arc_unsigned_segments(a, w) {
		lo := seg.lo >> shift
		hi := seg.hi >> shift
		result = vrange_join(result, vrange_from_lo_size(lo, hi - lo + 1, w), w)
	}
	return result
}

fn vrange_trunc(a Vrange, from_w int, to_w int) Vrange {
	if a.empty {
		return vrange_empty()
	}
	if a.full {
		return vrange_full()
	}
	mask_to := vrange_mask(to_w)
	if vrange_size(a, from_w) > mask_to {
		return vrange_full()
	}
	mut result := vrange_empty()
	for seg in vrange_arc_unsigned_segments(a, from_w) {
		len := seg.hi - seg.lo + 1
		result = vrange_join(result, vrange_from_lo_size(seg.lo & mask_to, len, to_w), to_w)
	}
	return result
}

fn vrange_zext(a Vrange, from_w int, to_w int) Vrange {
	if a.empty {
		return vrange_empty()
	}
	if a.full {
		return vrange_from_lo_size(0, vrange_mask(from_w) + 1, to_w)
	}
	// A wrapped source arc splits into two low segments; widening must keep
	// both segments instead of carrying the modular wrap into the wider type.
	mut result := vrange_empty()
	for seg in vrange_arc_unsigned_segments(a, from_w) {
		len := seg.hi - seg.lo + 1
		result = vrange_join(result, vrange_from_lo_size(seg.lo, len, to_w), to_w)
	}
	return result
}

fn vrange_sext(a Vrange, from_w int, to_w int) Vrange {
	if a.empty {
		return vrange_empty()
	}
	if from_w == 1 {
		return vrange_zext(a, from_w, to_w)
	}
	if a.full {
		// Sign bits are either all clear or all set: the two sign halves.
		lo_half := vrange_from_lo_size(0, u64(1) << u64(from_w - 1), from_w)
		hi_half := vrange_from_lo_size(u64(1) << u64(from_w - 1), u64(1) << u64(from_w - 1),
			from_w)
		return vrange_join(vrange_zext(lo_half, from_w, to_w),
			vrange_sub(vrange_zext(hi_half, from_w, to_w),
				vrange_const(u64(1) << u64(from_w), to_w), to_w), to_w)
	}
	signbit := u64(1) << u64(from_w - 1)
	lo_half := vrange_meet(a, vrange_from_lo_size(0, signbit, from_w), from_w)
	hi_half := vrange_meet(a, vrange_from_lo_size(signbit, signbit, from_w), from_w)
	mut result := vrange_zext(lo_half, from_w, to_w)
	if !hi_half.empty {
		extended := vrange_sub(vrange_zext(hi_half, from_w, to_w),
			vrange_const(u64(1) << u64(from_w), to_w), to_w)
		result = vrange_join(result, extended, to_w)
	}
	return result
}

// vrange_arc_unsigned_segments splits an arc over its own width w into at most
// two non-wrapping closed intervals in unsigned bit-pattern order.
fn vrange_arc_unsigned_segments(r Vrange, w int) []VrangeSeg {
	if r.empty {
		return []
	}
	mask := vrange_mask(w)
	if r.full {
		return [VrangeSeg{ lo: 0, hi: mask }]
	}
	if r.lo < r.hi {
		return [VrangeSeg{ lo: r.lo, hi: r.hi - 1 }]
	}
	if r.hi == 0 {
		return [VrangeSeg{ lo: r.lo, hi: mask }]
	}
	return [VrangeSeg{ lo: r.lo, hi: mask }, VrangeSeg{ lo: 0, hi: r.hi - 1 }]
}

fn vrange_signed_value(bits u64, w int) i64 {
	mask := vrange_mask(w)
	v := bits & mask
	// One-bit SSA integers are booleans (0/1), never signed -1.
	if w > 1 && w < 64 && v & (u64(1) << u64(w - 1)) != 0 {
		return i64(v | ~mask)
	}
	return i64(v)
}

// vrange_signed_segments returns monotone signed intervals, splitting unsigned
// segments at the sign boundary when they straddle it.
fn vrange_signed_segments(r Vrange, w int) []VrangeSSeg {
	signbit := u64(1) << u64(w - 1)
	mut result := []VrangeSSeg{}
	for seg in vrange_arc_unsigned_segments(r, w) {
		if seg.lo < signbit && seg.hi >= signbit {
			result << VrangeSSeg{
				lo: vrange_signed_value(signbit, w)
				hi: -1
			}
			result << VrangeSSeg{
				lo: vrange_signed_value(seg.lo, w)
				hi: vrange_signed_value(signbit - 1, w)
			}
		} else {
			result << VrangeSSeg{
				lo: vrange_signed_value(seg.lo, w)
				hi: vrange_signed_value(seg.hi, w)
			}
		}
	}
	return result
}

fn vrange_seg_cmp_unsigned(op ssa.OpCode, a VrangeSeg, b VrangeSeg) VrangeCmpResult {
	mut yes := false
	mut no := false
	match op {
		.ult {
			yes = a.hi < b.lo
			no = a.lo >= b.hi
		}
		.ule {
			yes = a.hi <= b.lo
			no = a.lo > b.hi
		}
		.ugt {
			yes = a.lo > b.hi
			no = a.hi <= b.lo
		}
		.uge {
			yes = a.lo >= b.hi
			no = a.hi < b.lo
		}
		.eq {
			yes = a.lo == a.hi && b.lo == b.hi && a.lo == b.lo
			no = a.hi < b.lo || b.hi < a.lo
		}
		.ne {
			yes = a.hi < b.lo || b.hi < a.lo
			no = a.lo == a.hi && b.lo == b.hi && a.lo == b.lo
		}
		else {
			return .unknown
		}
	}
	return vrange_combine_cmp(yes, no)
}

fn vrange_seg_cmp_signed(op ssa.OpCode, a VrangeSSeg, b VrangeSSeg) VrangeCmpResult {
	mut yes := false
	mut no := false
	match op {
		.lt {
			yes = a.hi < b.lo
			no = a.lo >= b.hi
		}
		.le {
			yes = a.hi <= b.lo
			no = a.lo > b.hi
		}
		.gt {
			yes = a.lo > b.hi
			no = a.hi <= b.lo
		}
		.ge {
			yes = a.lo >= b.hi
			no = a.hi < b.lo
		}
		.eq {
			yes = a.lo == a.hi && b.lo == b.hi && a.lo == b.lo
			no = a.hi < b.lo || b.hi < a.lo
		}
		.ne {
			yes = a.hi < b.lo || b.hi < a.lo
			no = a.lo == a.hi && b.lo == b.hi && a.lo == b.lo
		}
		else {
			return .unknown
		}
	}
	return vrange_combine_cmp(yes, no)
}

@[inline]
fn vrange_combine_cmp(yes bool, no bool) VrangeCmpResult {
	if yes {
		return .always_true
	}
	if no {
		return .always_false
	}
	return .unknown
}

fn vrange_cmp(op ssa.OpCode, a Vrange, b Vrange, w int) VrangeCmpResult {
	if a.empty || b.empty {
		return .unknown
	}
	mut cmp_op := op
	if w == 1 {
		// One-bit SSA integers are unsigned booleans; use unsigned comparisons.
		cmp_op = match op {
			.lt { .ult }
			.le { .ule }
			.gt { .ugt }
			.ge { .uge }
			else { op }
		}
	}
	if cmp_op in [.lt, .le, .gt, .ge] {
		left_segs := vrange_signed_segments(a, w)
		right_segs := vrange_signed_segments(b, w)
		mut saw_true := false
		mut saw_false := false
		for sa in left_segs {
			for sb in right_segs {
				match vrange_seg_cmp_signed(cmp_op, sa, sb) {
					.always_true { saw_true = true }
					.always_false { saw_false = true }
					.unknown { return .unknown }
				}
			}
		}
		if saw_true && !saw_false {
			return .always_true
		}
		if saw_false && !saw_true {
			return .always_false
		}
		return .unknown
	}
	if cmp_op !in [.eq, .ne, .ult, .ule, .ugt, .uge] {
		return .unknown
	}
	left_segs := vrange_arc_unsigned_segments(a, w)
	right_segs := vrange_arc_unsigned_segments(b, w)
	mut saw_true := false
	mut saw_false := false
	for sa in left_segs {
		for sb in right_segs {
			match vrange_seg_cmp_unsigned(cmp_op, sa, sb) {
				.always_true { saw_true = true }
				.always_false { saw_false = true }
				.unknown { return .unknown }
			}
		}
	}
	if saw_true && !saw_false {
		return .always_true
	}
	if saw_false && !saw_true {
		return .always_false
	}
	return .unknown
}

// vrange_satisfying returns the set of w-bit values x such that `x op c` holds.
// It is exact for a single constant c and returns full for `.ne`.
fn vrange_satisfying(op ssa.OpCode, c u64, w int) Vrange {
	mask := vrange_mask(w)
	value := c & mask
	match op {
		.eq { return vrange_const(value, w) }
		.ne { return vrange_full() }
		.ult { return vrange_from_lo_size(0, value, w) }
		.ule { return vrange_from_lo_size(0, value + 1, w) }
		.ugt { return vrange_from_lo_size((value + 1) & mask, mask - value, w) }
		.uge { return vrange_from_lo_size(value, mask - value + 1, w) }
		.lt, .le, .gt, .ge {
			if w == 1 {
				// Bool comparisons use unsigned 0/1 semantics.
				return match op {
					.lt { vrange_from_lo_size(0, value, 1) }
					.le { vrange_from_lo_size(0, value + 1, 1) }
					.gt { vrange_from_lo_size((value + 1) & 1, 1 - value, 1) }
					else { vrange_from_lo_size(value, 2 - value, 1) }
				}
			}
			signbit := u64(1) << u64(w - 1)
			smax := signbit - 1
			return match op {
				.lt { vrange_from_lo_size(signbit, (value - signbit) & mask, w) }
				.le {
					if value == smax {
						vrange_full()
					} else {
						vrange_from_lo_size(signbit, (value + 1 - signbit) & mask, w)
					}
				}
				.gt {
					next := (value + 1) & mask
					vrange_from_lo_size(next, (signbit - next) & mask, w)
				}
				else {
					if value == signbit {
						vrange_full()
					} else {
						vrange_from_lo_size(value, (signbit - value) & mask, w)
					}
				}
			}
		}
		else {}
	}
	return vrange_full()
}

fn vrange_inverse_cmp(op ssa.OpCode) ssa.OpCode {
	return match op {
		.eq { .ne }
		.ne { .eq }
		.lt { .ge }
		.ge { .lt }
		.gt { .le }
		.le { .gt }
		.ult { .uge }
		.uge { .ult }
		.ugt { .ule }
		.ule { .ugt }
		else { op }
	}
}

fn vrange_is_cmp(op ssa.OpCode) bool {
	return op in [.eq, .ne, .lt, .gt, .le, .ge, .ult, .ugt, .ule, .uge]
}

// --- Environment helpers ---

fn vrange_type_width(m &ssa.Module, typ ssa.TypeID) ?int {
	if typ <= 0 || typ >= m.type_store.types.len {
		return none
	}
	t := m.type_store.types[typ]
	if t.kind == .int_t && t.width > 0 && t.width <= 64 {
		return t.width
	}
	return none
}

@[inline]
fn vrange_width_eq(m &ssa.Module, typ ssa.TypeID, w int) bool {
	return vrange_type_width(m, typ) or { return false } == w
}

fn vrange_const_bits(m &ssa.Module, id ssa.ValueID) ?u64 {
	if id <= 0 || id >= m.values.len {
		return none
	}
	v := m.values[id]
	if v.kind != .constant || v.name == 'undef' {
		return none
	}
	val := integer_constant_value(m, v) or { return none }
	w := vrange_type_width(m, v.typ) or { return none }
	return u64(val) & vrange_mask(w)
}

fn vrange_get(m &ssa.Module, env map[ssa.ValueID]Vrange, id ssa.ValueID) Vrange {
	if bits := vrange_const_bits(m, id) {
		w := vrange_type_width(m, m.values[id].typ) or { return vrange_full() }
		return vrange_const(bits, w)
	}
	return env[id] or { vrange_full() }
}

fn vrange_set(mut env map[ssa.ValueID]Vrange, id ssa.ValueID, r Vrange) {
	if r.full || r.empty || id <= 0 {
		env.delete(id)
	} else {
		env[id] = r
	}
}

fn vrange_env_clone(env map[ssa.ValueID]Vrange) map[ssa.ValueID]Vrange {
	mut out := map[ssa.ValueID]Vrange{}
	for id, r in env {
		out[id] = r
	}
	return out
}

fn vrange_env_join(mut dest map[ssa.ValueID]Vrange, src map[ssa.ValueID]Vrange, m &ssa.Module) bool {
	mut changed := false
	for id, r in src {
		if prev := dest[id] {
			joined := vrange_join(prev, r, vrange_width_of(m, id))
			if joined != prev {
				dest[id] = joined
				changed = true
			}
		} else {
			dest[id] = r
			changed = true
		}
	}
	// A value constrained on one path but absent (unconstrained) on another
	// must widen to full at the join.
	for id in dest.keys() {
		if id !in src {
			dest.delete(id)
			changed = true
		}
	}
	return changed
}

fn vrange_width_of(m &ssa.Module, id ssa.ValueID) int {
	if id > 0 && id < m.values.len {
		if w := vrange_type_width(m, m.values[id].typ) {
			return w
		}
	}
	return 64
}

fn vrange_singleton_const(m &ssa.Module, typ ssa.TypeID, bits u64) ?ssa.ValueID {
	w := vrange_type_width(m, typ) or { return none }
	t := m.type_store.types[typ]
	canonical := if t.is_unsigned {
		i64(bits & vrange_mask(w))
	} else {
		vrange_signed_value(bits, w)
	}
	return m.get_or_add_const(typ, canonical.str())
}

// --- Transfer functions ---

// vrange_instr computes the range produced by an instruction from its operands.
// All operands must match the result width unless the opcode is a cast.
fn vrange_instr(m &ssa.Module, env map[ssa.ValueID]Vrange, val_id ssa.ValueID) Vrange {
	val := m.values[val_id]
	if val.kind != .instruction {
		return vrange_full()
	}
	w := vrange_type_width(m, val.typ) or { return vrange_full() }
	instr := m.instrs[val.index]
	ops := instr.operands
	match instr.op {
		.add, .sub, .mul, .and_ {
			if ops.len != 2 || !vrange_width_eq(m, m.values[ops[0]].typ, w)
				|| !vrange_width_eq(m, m.values[ops[1]].typ, w) {
				return vrange_full()
			}
			a := vrange_get(m, env, ops[0])
			b := vrange_get(m, env, ops[1])
			return match instr.op {
				.add { vrange_add(a, b, w) }
				.sub { vrange_sub(a, b, w) }
				.mul {
					if vrange_size(a, w) == 1 {
						vrange_mul_const(b, a.lo, w)
					} else if vrange_size(b, w) == 1 {
						vrange_mul_const(a, b.lo, w)
					} else {
						vrange_full()
					}
				}
				.and_ {
					if vrange_size(a, w) == 1 {
						vrange_and_const(b, a.lo, w)
					} else if vrange_size(b, w) == 1 {
						vrange_and_const(a, b.lo, w)
					} else {
						vrange_full()
					}
				}
				else { vrange_full() }
			}
		}
		.shl, .lshr {
			if ops.len != 2 || !vrange_width_eq(m, m.values[ops[0]].typ, w) {
				return vrange_full()
			}
			if shift := vrange_const_bits(m, ops[1]) {
				a := vrange_get(m, env, ops[0])
				return if instr.op == .shl {
					vrange_shl_const(a, shift, w)
				} else {
					vrange_lshr_const(a, shift, w)
				}
			}
			return vrange_full()
		}
		.neg {
			if ops.len != 1 || !vrange_width_eq(m, m.values[ops[0]].typ, w) {
				return vrange_full()
			}
			return vrange_sub(vrange_const(0, w), vrange_get(m, env, ops[0]), w)
		}
		.zext, .sext, .trunc {
			if ops.len != 1 {
				return vrange_full()
			}
			from_w := vrange_type_width(m, m.values[ops[0]].typ) or { return vrange_full() }
			a := vrange_get(m, env, ops[0])
			return match instr.op {
				.trunc {
					if from_w <= w {
						vrange_zext(a, from_w, w)
					} else {
						vrange_trunc(a, from_w, w)
					}
				}
				.zext {
					if from_w >= w { vrange_full() } else { vrange_zext(a, from_w, w) }
				}
				.sext {
					if from_w >= w { vrange_full() } else { vrange_sext(a, from_w, w) }
				}
				else { vrange_full() }
			}
		}
		.bitcast {
			if ops.len != 1 || !vrange_width_eq(m, m.values[ops[0]].typ, w) {
				return vrange_full()
			}
			return vrange_get(m, env, ops[0])
		}
		.select {
			if ops.len != 3 || !vrange_width_eq(m, m.values[ops[2]].typ, w) {
				return vrange_full()
			}
			c := vrange_get(m, env, ops[0])
			cw := vrange_width_of(m, ops[0])
			if !vrange_contains(c, 0, cw) {
				return vrange_get(m, env, ops[1])
			}
			if vrange_size(c, cw) == 1 {
				return vrange_get(m, env, ops[2])
			}
			return vrange_join(vrange_get(m, env, ops[1]), vrange_get(m, env, ops[2]), w)
		}
		else {}
	}
	if vrange_is_cmp(instr.op) && ops.len == 2 {
		cw := vrange_type_width(m, m.values[ops[0]].typ) or { return vrange_full() }
		if !vrange_width_eq(m, m.values[ops[1]].typ, cw) || w != 1 {
			return vrange_full()
		}
		cmp := vrange_cmp(instr.op, vrange_get(m, env, ops[0]), vrange_get(m, env, ops[1]), cw)
		return match cmp {
			.always_true { vrange_const(1, 1) }
			.always_false { vrange_const(0, 1) }
			.unknown { vrange_from_lo_size(0, 2, 1) }
		}
	}
	return vrange_full()
}

// vrange_phi joins each incoming value in the environment at the end of its
// predecessor block. Stale or unreachable incoming edges are ignored.
fn vrange_phi(m &ssa.Module, edge_envs map[u64]map[ssa.ValueID]Vrange, blk int,
	instr ssa.Instruction, w int) Vrange {
	preds := m.blocks[blk].preds
	mut result := vrange_empty()
	for i := 0; i + 1 < instr.operands.len; i += 2 {
		pred := int(instr.operands[i + 1])
		if pred < 0 || pred >= m.blocks.len || pred !in preds {
			continue
		}
		if env := edge_envs[(u64(pred) << 32) | u64(blk)] {
			result = vrange_join(result, vrange_get(m, env, instr.operands[i]), w)
		} else {
			return vrange_full()
		}
	}
	return result
}

// vrange_edge_env refines the environment for the edge `pred -> target`.
// Returns none when the comparison on the branch already proves the edge
// cannot be taken.
fn vrange_edge_env(m &ssa.Module, env map[ssa.ValueID]Vrange, pred int,
	target int) ?map[ssa.ValueID]Vrange {
	blk := m.blocks[pred]
	if blk.instrs.len == 0 {
		return env.clone()
	}
	term_id := blk.instrs.last()
	term := m.instrs[m.values[term_id].index]
	mut refined := env.clone()
	if term.op == .jmp {
		return refined
	}
	if term.op != .br || term.operands.len != 3 {
		return refined
	}
	cond_id := term.operands[0]
	want_true := target == int(term.operands[1])
	if !want_true && target != int(term.operands[2]) {
		return refined
	}
	if term.operands[1] == term.operands[2] {
		// Both edges reach the same block; neither edge's facts hold on entry.
		return refined
	}
	cw := vrange_type_width(m, m.values[cond_id].typ) or { return refined }
	cond_range := vrange_get(m, env, cond_id)
	// The branch tests cond != 0 (or == 0 on the false edge).
	nonzero := vrange_from_lo_size(1, vrange_mask(cw), cw)
	target_cond := if want_true {
		vrange_meet(cond_range, nonzero, cw)
	} else {
		vrange_meet(cond_range, vrange_const(0, cw), cw)
	}
	if target_cond.empty {
		return none
	}
	vrange_set(mut refined, cond_id, target_cond)
	if m.values[cond_id].kind != .instruction {
		return refined
	}
	cmp := m.instrs[m.values[cond_id].index]
	if !vrange_is_cmp(cmp.op) || cmp.operands.len != 2 {
		return refined
	}
	lhs := cmp.operands[0]
	rhs := cmp.operands[1]
	lw := vrange_type_width(m, m.values[lhs].typ) or { return refined }
	if !vrange_width_eq(m, m.values[rhs].typ, lw) {
		return refined
	}
	op := if want_true { cmp.op } else { vrange_inverse_cmp(cmp.op) }
	lr := vrange_get(m, env, lhs)
	rr := vrange_get(m, env, rhs)
	if vrange_cmp(op, lr, rr, lw) == .always_false {
		return none
	}
	return refined
}

// vrange_rpo returns a reverse postorder of the blocks of one function.
fn vrange_rpo(m &ssa.Module, fi int) []int {
	blocks := m.funcs[fi].blocks
	mut state := map[int]u8{}
	mut post := []int{}
	mut stack := []int{}
	mut next_succ := []int{}
	entry := int(blocks[0])
	stack << entry
	next_succ << 0
	state[entry] = 1
	for stack.len > 0 {
		top := stack.len - 1
		b := stack[top]
		succs := m.blocks[b].succs
		if next_succ[top] < succs.len {
			s := int(succs[next_succ[top]])
			next_succ[top]++
			if state[s] == 0 {
				state[s] = 1
				stack << s
				next_succ << 0
			}
			continue
		}
		post << b
		stack.delete_last()
		next_succ.delete_last()
	}
	mut order := []int{cap: post.len}
	for i := post.len - 1; i >= 0; i-- {
		order << post[i]
	}
	for b in blocks {
		if state[int(b)] == 0 {
			order << int(b)
		}
	}
	return order
}

struct VrangeBranchFold {
	term_id ssa.ValueID
	target  ssa.BlockID
}

struct VrangeValueFold {
	val_id   ssa.ValueID
	const_id ssa.ValueID
}

fn vrange_simplify_function(mut m ssa.Module, fi int, widen bool) bool {
	blocks := m.funcs[fi].blocks
	if blocks.len == 0 {
		return false
	}
	order := vrange_rpo(m, fi)
	mut in_states := map[int]map[ssa.ValueID]Vrange{}
	mut out_states := map[int]map[ssa.ValueID]Vrange{}
	in_states[int(blocks[0])] = map[ssa.ValueID]Vrange{}

	// Forward dataflow with a bounded iteration count; on the final rounds all
	// phis widen to full, so cyclic loop ranges cannot diverge.
	mut converged := false
	for iter in 0 .. vrange_max_rounds {
		mut edge_envs := map[u64]map[ssa.ValueID]Vrange{}
		for pred in m.blocks {
			if out := out_states[pred.id] {
				for succ in m.blocks[pred.id].succs {
					if eff := vrange_edge_env(m, out, pred.id, int(succ)) {
						edge_envs[(u64(pred.id) << 32) | u64(succ)] = eff
					}
				}
			}
		}
		mut changed := false
		for b in order {
			blk := m.blocks[b]
			mut env := if state := in_states[b] {
				state.clone()
			} else {
				map[ssa.ValueID]Vrange{}
			}
			for val_id in blk.instrs {
				val := m.values[val_id]
				if val.kind != .instruction {
					continue
				}
				instr := m.instrs[val.index]
				mut r := vrange_full()
				if instr.op == .phi {
					if !widen && iter < vrange_widen_at {
						if w := vrange_type_width(m, val.typ) {
							r = vrange_phi(m, edge_envs, b, instr, w)
						}
					}
				} else {
					r = vrange_instr(m, env, val_id)
				}
				if !r.full && !r.empty {
					env[val_id] = r
				}
			}
			if prev := out_states[b] {
				if !vrange_env_equal(prev, env) {
					changed = true
				}
			} else {
				changed = true
			}
			out_states[b] = env
		}
		for b in order {
			if b == int(blocks[0]) {
				continue
			}
			mut joined := map[ssa.ValueID]Vrange{}
			mut all_preds := true
			for pred in m.blocks[b].preds {
				if eff := edge_envs[(u64(pred) << 32) | u64(b)] {
					vrange_env_join(mut joined, eff, m)
				} else {
					all_preds = false
					break
				}
			}
			if !all_preds {
				joined.clear()
			}
			if prev := in_states[b] {
				mut merged := prev.clone()
				if vrange_env_join(mut merged, joined, m) {
					in_states[b] = merged
					changed = true
				}
			} else if joined.len > 0 {
				in_states[b] = joined
				changed = true
			}
		}
		if !changed {
			converged = true
			break
		}
	}
	if !converged {
		// The iteration cap was reached while ranges were still widening.
		// Discard partial states: out_states/edge_envs would be one iteration
		// behind in_states and could under-approximate loop-carried values.
		in_states.clear()
		out_states.clear()
	}

	// Decide rewrites from the converged states, then apply them in a batch.
	mut edge_envs := map[u64]map[ssa.ValueID]Vrange{}
	for pred in m.blocks {
		if out := out_states[pred.id] {
			for succ in m.blocks[pred.id].succs {
				if eff := vrange_edge_env(m, out, pred.id, int(succ)) {
					edge_envs[(u64(pred.id) << 32) | u64(succ)] = eff
				}
			}
		}
	}
	mut branches := []VrangeBranchFold{}
	mut values := []VrangeValueFold{}
	for b in order {
		blk := m.blocks[b]
		mut env := if state := in_states[b] {
			state.clone()
		} else {
			map[ssa.ValueID]Vrange{}
		}
		for val_id in blk.instrs {
			val := m.values[val_id]
			if val.kind != .instruction {
				continue
			}
			instr := m.instrs[val.index]
			if instr.op == .phi {
				if w := vrange_type_width(m, val.typ) {
					env[val_id] = vrange_phi(m, edge_envs, b, instr, w)
				}
				continue
			}
			r := vrange_instr(m, env, val_id)
			if vrange_is_cmp(instr.op) && instr.operands.len == 2 {
				cw := vrange_type_width(m, m.values[instr.operands[0]].typ) or { continue }
				if vrange_width_eq(m, m.values[instr.operands[1]].typ, cw) {
					cmp := vrange_cmp(instr.op, vrange_get(m, env, instr.operands[0]),
						vrange_get(m, env, instr.operands[1]), cw)
					if cmp != .unknown {
						mut bit := u64(0)
						if cmp == .always_true {
							bit = 1
						}
						if val.uses.len > 0 {
							if const_id := vrange_singleton_const(m, val.typ, bit) {
								values << VrangeValueFold{ val_id: val_id, const_id: const_id }
								env[val_id] = vrange_const(bit, 1)
								continue
							}
						}
					}
				}
			}
			if !r.full && !r.empty && vrange_size(r, vrange_width_of(m, val_id)) == 1
				&& val.uses.len > 0 {
				if const_id := vrange_singleton_const(m, val.typ, r.lo) {
					values << VrangeValueFold{ val_id: val_id, const_id: const_id }
					env[val_id] = r
					continue
				}
			}
			vrange_set(mut env, val_id, r)
		}
		if blk.instrs.len == 0 {
			continue
		}
		term_id := blk.instrs.last()
		term := m.instrs[m.values[term_id].index]
		if term.op != .br || term.operands.len != 3 {
			continue
		}
		target := vrange_branch_target(m, term, env)
		if target >= 0 {
			branches << VrangeBranchFold{ term_id: term_id, target: ssa.BlockID(target) }
		}
	}
	if branches.len == 0 && values.len == 0 {
		return false
	}
	for fold in values {
		if fold.val_id > 0 && fold.val_id < m.values.len
			&& m.values[fold.val_id].kind == .instruction {
			m.replace_uses(fold.val_id, fold.const_id)
		}
	}
	for fold in branches {
		if fold.term_id > 0 && fold.term_id < m.values.len
			&& m.values[fold.term_id].kind == .instruction {
			m.rewrite_instruction(fold.term_id, .jmp, [ssa.ValueID(fold.target)])
		}
	}
	return true
}

fn vrange_branch_target(m &ssa.Module, term ssa.Instruction,
	env map[ssa.ValueID]Vrange) int {
	cond_id := term.operands[0]
	true_b := int(term.operands[1])
	false_b := int(term.operands[2])
	// A comparison result may already have been folded to a constant.
	if cbits := vrange_const_bits(m, cond_id) {
		return if cbits != 0 { true_b } else { false_b }
	}
	cr := env[cond_id] or { vrange_full() }
	cw := vrange_width_of(m, cond_id)
	if !vrange_contains(cr, 0, cw) {
		return true_b
	}
	if vrange_size(cr, cw) == 1 {
		return if cr.lo == 0 { false_b } else { true_b }
	}
	if m.values[cond_id].kind == .instruction {
		cmp := m.instrs[m.values[cond_id].index]
		if vrange_is_cmp(cmp.op) && cmp.operands.len == 2 {
			lw := vrange_type_width(m, m.values[cmp.operands[0]].typ) or { return -1 }
			if vrange_width_eq(m, m.values[cmp.operands[1]].typ, lw) {
				decision := vrange_cmp(cmp.op, vrange_get(m, env, cmp.operands[0]),
					vrange_get(m, env, cmp.operands[1]), lw)
				if decision == .always_true {
					return true_b
				}
				if decision == .always_false {
					return false_b
				}
			}
		}
	}
	return -1
}

fn vrange_env_equal(a map[ssa.ValueID]Vrange, b map[ssa.ValueID]Vrange) bool {
	if a.len != b.len {
		return false
	}
	for id, r in a {
		if other := b[id] {
			if other != r {
				return false
			}
		} else {
			return false
		}
	}
	return true
}
