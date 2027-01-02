module verify

import os

// Loops that end because every iteration gets closer to the end, such as binary searches.

fn measures_config() ?SolverConfig {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		return none
	}
	return SolverConfig{ kind: kind, executable: solver, timeout_ms: 20000 }
}

// open_goals gives the goals of a function that are not proved.
fn open_goals(source string, config SolverConfig) ![]string {
	mut left := []string{}
	for bits in [32, 64] {
		program := generate_partial('measures.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut open := []string{}
		for goal in program.obligations {
			if check(goal, config)!.status != .proved { open << goal.description }
		}
		if bits == 64 {
			assert open == left, open.str()
		}
		left = open.clone()
	}
	return left
}

const closer_goal = closer_claim + ': '

fn test_binary_searches_end_and_stay_in_bounds() {
	config := measures_config() or { return }
	assert open_goals('fn above(lines []int, line int) int {
	mut lo := 0
	mut hi := lines.len
	for lo < hi {
		mid := lo + (hi - lo) / 2
		if lines[mid] <= line {
			lo = mid + 1
		} else {
			hi = mid
		}
	}
	assert lo >= 0 && lo <= lines.len
	return lo
}', config)! == []
	assert open_goals('fn find(lines []int, line int) int {
	mut lo := 0
	mut hi := lines.len - 1
	for hi >= lo {
		mid := lo + ((hi - lo) >> 1)
		if lines[mid] == line { return mid }
		if lines[mid] < line {
			lo = mid + 1
		} else {
			hi = mid - 1
		}
	}
	return -1
}', config)! == []
}

fn test_wrong_binary_searches_are_found() {
	config := measures_config() or { return }
	// With `lo + 1 == hi` the middle is `lo` again.
	assert open_goals('fn stuck(lines []int, line int) int {
	mut lo := 0
	mut hi := lines.len
	for lo < hi {
		mid := lo + (hi - lo) / 2
		if lines[mid] <= line {
			lo = mid
		} else {
			hi = mid
		}
	}
	return lo
}', config)! == ['${closer_goal}lo < hi']
	// The last element is at `lines.len - 1`.
	assert open_goals('fn outside(lines []int, line int) int {
	mut lo := 0
	mut hi := lines.len
	for lo <= hi {
		mid := lo + (hi - lo) / 2
		if lines[mid] < line {
			lo = mid + 1
		} else {
			hi = mid - 1
		}
	}
	return lo
}', config)!.any(it.contains('in bounds: lines[mid]'))
	// Nothing is known about the order or the sign of the ends.
	assert open_goals('fn unordered(lines []int, line int, from int, to int) int {
	mut lo := from
	mut hi := to
	for lo < hi {
		mid := lo + (hi - lo) / 2
		if lines[mid] <= line {
			lo = mid + 1
		} else {
			hi = mid
		}
	}
	return lo
}', config)!.any(it.contains('in bounds: lines[mid]'))
	assert open_goals('fn all(lines []int, line int) int {
	mut lo := 0
	mut hi := lines.len
	for lo < hi {
		mid := lo + (hi - lo) / 2
		if lines[mid] <= line {
			lo = mid + 1
		} else {
			hi = mid
		}
	}
	assert lo < lines.len
	return lo
}', config)! == ['assertion: assert lo < lines.len']
}

fn test_steps_over_one_and_offsets() {
	config := measures_config() or { return }
	// For `args.len == max_i64`, `i + 1` would overflow after the last iteration.
	assert open_goals('fn pairs(args []string) int
requires args.len < 2000000000
{
	mut i := 0
	mut n := 0
	for i + 1 < args.len {
		if args[i] == args[i + 1] { n = 1 }
		i += 2
	}
	assert i <= args.len
	return n
}', config)! == []
	assert open_goals('fn pairs(args []string) int
requires args.len < 2000000000
{
	mut i := 0
	for i + 1 < args.len {
		if args[i] == args[i + 1] { return i }
		i += 2
	}
	assert i < args.len
	return i
}', config)! == ['assertion: assert i < args.len']
	assert open_goals('fn past(args []string) int
requires args.len < 2000000000
{
	mut i := 0
	for i + 1 < args.len {
		if args[i] == args[i + 2] { return i }
		i += 2
	}
	return 0
}', config)!.any(it.contains('in bounds: args[i + 2]'))
}

fn test_a_counter_of_a_nested_loop_gets_no_bound() {
	program := generate_partial('measures.v', 'fn nested(n int, m int) int {
	mut i := 0
	for i < n {
		for _ in 0 .. m { i++ }
		i++
	}
	return i
}', 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.obligations.len > 0
	assert !program.obligations.any(it.description.starts_with('no iteration takes'))
}

fn test_loops_that_may_not_end_are_found() {
	config := measures_config() or { return }
	assert open_goals('fn sometimes(a []int) int {
	mut i := 0
	for i + 1 < a.len {
		if a[i] == 3 { continue }
		i++
	}
	return i
}', config)! == ['${closer_goal}i + 1 < a.len']
	// Both sides move by the same distance.
	assert open_goals('fn chase(n u8) int {
	mut i := 0
	mut end := int(n)
	for i < end {
		if i > 1000 { break }
		i++
		end++
	}
	return i
}', config)!.any(it == '${closer_goal}i < end' || it.contains('loop exits within'))
}

fn test_halving_ends() {
	config := measures_config() or { return }
	// The number of iterations is not known, so `n` can have any value in the loop.
	assert open_goals('fn halvings(a u32) u32 {
	mut q := a
	mut n := u32(0)
	for q > 0 {
		q = q >> 1
		n++
	}
	return n
}', config)! == ['addition does not overflow: n++']
}

// The verifier trusts the theorem about the middle of a range. Here the solver proves it for
// the machine numbers that V uses.
fn test_the_middle_of_a_range() {
	config := measures_config() or { return }
	for width in [32, 64] {
		two := '(_ bv2 ${width})'
		for summed in [true, false] {
			middle := if summed {
				'(bvsdiv (bvadd lo hi) ${two})'
			} else {
				'(bvadd lo (bvsdiv (bvsub hi lo) ${two}))'
			}
			shifted := if summed {
				'(bvashr (bvadd lo hi) (_ bv1 ${width}))'
			} else {
				'(bvadd lo (bvashr (bvsub hi lo) (_ bv1 ${width})))'
			}
			for term in [middle, shifted] {
				goal := Obligation{
					description: 'middle'
					smtlib:      '(set-logic QF_BV)
(declare-fun lo () (_ BitVec ${width}))
(declare-fun hi () (_ BitVec ${width}))
(assert ${midpoint_applies('lo', 'hi', width, summed)})
(assert (not ${midpoint_fact('lo', 'hi', term)}))
(check-sat)
'
				}
				result := check(goal, SolverConfig{ ...config, resource_limit: 20_000_000 })!
				assert result.status == .proved, '${width} ${term}: ${result}'
			}
		}
	}
	// Without the condition the theorem is false: the sum can wrap around.
	wrong := Obligation{
		description: 'middle'
		smtlib:      '(set-logic QF_BV)
(declare-fun lo () (_ BitVec 64))
(declare-fun hi () (_ BitVec 64))
(assert ${midpoint_applies('lo', 'hi', 64, false)})
(assert (not ${midpoint_fact('lo', 'hi', '(bvsdiv (bvadd lo hi) (_ bv2 64))')}))
(check-sat)
'
	}
	assert check(wrong, config)!.status == .disproved
}
