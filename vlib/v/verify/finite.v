module verify

import crypto.sha256
import strconv

// finite_certificate independently checks all generated Boolean and bit-vector
// queries. Only the verifier's own scripts are evaluated. Replay compares the
// canonical result with the supplied certificate without parsing its contents.
pub fn finite_certificate(source string, goals []&Obligation) !string {
	if goals.len == 0 { return error('no queries to certify') }
	mut lines := ['v-finite-v1', sha256.hexhash(source)]
	mut budget := 12_000_000
	for goal in goals {
		if goal.open_hole { return error('cannot certify an open proof hole') }
		query := goal.query()
		if query.len > 65536 { return error('certificate query too large') }
		tokens := query.replace_each(['(', ' ( ', ')', ' ) ']).fields()
		mut rows := 1
		mut witness := -1
		for row := 0; row < rows; row++ {
			budget -= tokens.len
			if budget < 0 { return error('finite certificate work limit exceeded') }
			mut reader := ModelReader{ tokens: tokens }
			sat, width := reader.evaluate_row(row)!
			rows = 1 << width
			if sat {
				if goal.kind == .proof {
					return error('certificate refuted on row ${row} of ${goal.function_name}')
				}
				witness = row
				break
			}
		}
		if goal.kind == .precondition_satisfiable && witness < 0 {
			return error('no witness for preconditions of ${goal.function_name}')
		}
		answer := if witness < 0 { 'unsat ${rows}' } else { 'sat ${witness}' }
		lines << '${goal.function_name} ${sha256.hexhash(query)} ${answer}'
	}
	return lines.join('\n') + '\n'
}

// Width zero distinguishes Bool from a one-bit vector.
struct FiniteValue {
	bits  u64
	width int
}

fn finite_mask(width int) u64 {
	return if width == 64 { ~u64(0) } else { (u64(1) << width) - 1 }
}

fn finite_bool(value bool) FiniteValue {
	return FiniteValue{u64(value), 0}
}

fn (mut r ModelReader) finite_index() !int {
	token := r.next()!
	return int(strconv.parse_uint(token, 10, 8)!)
}

fn (mut r ModelReader) finite_sort() !int {
	sort := r.next()!
	if sort == 'Bool' { return 0 }
	if sort != '(' { return error('expected a finite sort') }
	r.expect('_')!
	r.expect('BitVec')!
	width := r.finite_index()!
	if width < 1 || width > 64 { return error('unsupported bit-vector width') }
	r.expect(')')!
	return width
}

fn (mut r ModelReader) evaluate_row(row int) !(bool, int) {
	r.expect('(')!
	r.expect('set-logic')!
	r.expect('QF_BV')!
	r.expect(')')!
	mut variables := map[string]FiniteValue{}
	mut offset := 0
	mut assertions := 0
	mut sat := true
	for {
		r.expect('(')!
		command := r.next()!
		match command {
			'declare-fun', 'define-fun' {
				name := r.next()!
				if name in variables || name in ['true', 'false'] {
					return error('duplicate finite binding')
				}
				r.expect('(')!
				r.expect(')')!
				width := r.finite_sort()!
				if command == 'declare-fun' {
					size := if width == 0 { 1 } else { width }
					if offset + size > 16 {
						return error('finite certificate supports at most 16 input bits per query')
					}
					variables[name] = FiniteValue{(u64(row) >> offset) & finite_mask(size), width}
					offset += size
				} else {
					value := r.finite_term(variables, 0)!
					if value.width != width { return error('finite definition sort mismatch') }
					variables[name] = value
				}
			}
			'assert' {
				value := r.finite_term(variables, 0)!
				if value.width != 0 { return error('expected a Boolean assertion') }
				sat = sat && value.bits == 1
				assertions++
			}
			'check-sat' {
				r.expect(')')!
				if assertions == 0 || r.index != r.tokens.len {
					return error('incomplete finite query')
				}
				return sat, offset
			}
			else { return error('unsupported finite command `${command}`') }
		}
		r.expect(')')!
	}
	return error('missing finite query')
}

fn (mut r ModelReader) finite_term(variables map[string]FiniteValue, depth int) !FiniteValue {
	if depth > 128 { return error('finite expression too deep') }
	token := r.next()!
	if token in ['true', 'false'] { return finite_bool(token == 'true') }
	if token != '(' {
		return variables[token] or { return error('unknown finite binding `${token}`') }
	}
	op := r.next()!
	value := r.finite_operation(op, variables, depth + 1)!
	r.expect(')')!
	return value
}

fn (mut r ModelReader) finite_operation(op string, variables map[string]FiniteValue, depth int) !FiniteValue {
	if op == '_' {
		literal := r.next()!
		width := r.finite_index()!
		if !literal.starts_with('bv') || width < 1 || width > 64 {
			return error('invalid finite literal')
		}
		bits := strconv.parse_uint(literal[2..], 10, 64)!
		return FiniteValue{bits & finite_mask(width), width}
	}
	if op == '(' {
		r.expect('_')!
		mode := r.next()!
		n := r.finite_index()!
		low := if mode == 'extract' { r.finite_index()! } else { 0 }
		r.expect(')')!
		x := r.finite_term(variables, depth)!
		if x.width == 0 { return error('expected a bit-vector') }
		if mode == 'extract' && low <= n && n < x.width {
			width := n - low + 1
			return FiniteValue{(x.bits >> low) & finite_mask(width), width}
		}
		if mode !in ['sign_extend', 'zero_extend'] || x.width + n > 64 {
			return error('unsupported finite conversion')
		}
		negative := mode == 'sign_extend' && (x.bits >> (x.width - 1)) == 1
		bits := if negative { x.bits | ~finite_mask(x.width) } else { x.bits }
		return FiniteValue{bits & finite_mask(x.width + n), x.width + n}
	}
	x := r.finite_term(variables, depth)!
	if op == 'not' && x.width == 0 { return finite_bool(x.bits == 0) }
	if op in ['bvnot', 'bvneg'] && x.width > 0 {
		bits := if op == 'bvnot' { ~x.bits } else { u64(0) - x.bits }
		return FiniteValue{bits & finite_mask(x.width), x.width}
	}
	y := r.finite_term(variables, depth)!
	if op == 'ite' && x.width == 0 {
		z := r.finite_term(variables, depth)!
		if y.width != z.width { return error('finite branch sort mismatch') }
		return if x.bits == 1 { y } else { z }
	}
	if x.width != y.width { return error('finite operand sort mismatch') }
	if op == '=' { return finite_bool(x.bits == y.bits) }
	if x.width == 0 {
		return match op {
			'and' { finite_bool(x.bits == 1 && y.bits == 1) }
			'or' { finite_bool(x.bits == 1 || y.bits == 1) }
			'=>' { finite_bool(x.bits == 0 || y.bits == 1) }
			'xor' { finite_bool(x.bits != y.bits) }
			else { return error('unsupported Boolean operator `${op}`') }
		}
	}
	// Flipping the sign bit maps signed order to unsigned order.
	sign := if op.starts_with('bvs') { u64(1) << (x.width - 1) } else { u64(0) }
	a := x.bits ^ sign
	b := y.bits ^ sign
	match op {
		'bvult', 'bvslt' { return finite_bool(a < b) }
		'bvule', 'bvsle' { return finite_bool(a <= b) }
		'bvugt', 'bvsgt' { return finite_bool(a > b) }
		'bvuge', 'bvsge' { return finite_bool(a >= b) }
		else {}
	}
	bits := match op {
		'bvadd' { x.bits + y.bits }
		'bvsub' { x.bits - y.bits }
		'bvmul' { x.bits * y.bits }
		'bvand' { x.bits & y.bits }
		'bvor' { x.bits | y.bits }
		'bvxor' { x.bits ^ y.bits }
		else { return error('unsupported bit-vector operator `${op}`') }
	}
	return FiniteValue{bits & finite_mask(x.width), x.width}
}
