module main

import moneylib

type Money = int

fn (a Money) + (b Money) Money {
	return Money(int(a) + int(b) + 10)
}

fn (a Money) - (b Money) Money {
	return Money(int(a) - int(b) - 21)
}

fn test_operator_result_keeps_alias_in_generic_fn() {
	assert int(moneylib.combine(Money(1), Money(2))) == -9
}
