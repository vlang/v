module money

import math.decimal

fn test_basic_sum() {
	a := from_string('19.99', usd)!
	b := from_string('1.50', usd)!
	total := a + b
	assert total.str_code() == 'USD 21.49'
}

fn test_minor_units() {
	m := from_minor_units(1999, usd)!
	assert m.minor_units()! == 1999
	assert m.str() == '$19.99'
}

fn test_allocate() {
	m := from_string('10.00', usd)!
	parts := m.allocate(3)!
	assert parts.len == 3
	mut sum := zero(usd)
	for p in parts {
		sum = sum + p
	}
	assert sum == m
}

fn test_mul() {
	m := from_string('10.00', usd)!
	taxed := m.mul(decimal.from_string('1.21')!)
	assert taxed.str_code() == 'USD 12.10'
}

fn allocated_minor_units(units i64, parts int) ![]i64 {
	m := from_minor_units(units, usd)!
	allocated := m.allocate(parts)!
	mut vals := []i64{cap: parts}
	for p in allocated {
		vals << p.minor_units()!
	}
	return vals
}

fn assert_allocation(units i64, parts int, expected []i64) ! {
	vals := allocated_minor_units(units, parts)!
	assert vals == expected, 'allocate(${units}, ${parts}) = ${vals}, expected ${expected}'
	mut sum := i64(0)
	for v in vals {
		sum += v
	}
	assert sum == units, 'allocate(${units}, ${parts}) sum = ${sum}, expected ${units}'
}

fn test_allocate_preserves_total_negative() ! {
	assert_allocation(-1, 2, [i64(-1), i64(0)])!
	assert_allocation(-2, 3, [i64(-1), i64(-1), i64(0)])!
	assert_allocation(-1001, 3, [i64(-334), i64(-334), i64(-333)])!
	assert_allocation(-3, 3, [i64(-1), i64(-1), i64(-1)])!
}

fn test_allocate_preserves_total_positive() ! {
	assert_allocation(1, 2, [i64(1), i64(0)])!
	assert_allocation(1001, 3, [i64(334), i64(334), i64(333)])!
	assert_allocation(10, 3, [i64(4), i64(3), i64(3)])!
	assert_allocation(0, 3, [i64(0), i64(0), i64(0)])!
}

fn test_allocate_sum_invariant() ! {
	for units in i64(-50) .. i64(51) {
		for parts in 1 .. 8 {
			vals := allocated_minor_units(units, parts)!
			mut sum := i64(0)
			for v in vals {
				sum += v
			}
			assert sum == units, 'allocate(${units}, ${parts}) sum = ${sum}, expected ${units}'
		}
	}
}
