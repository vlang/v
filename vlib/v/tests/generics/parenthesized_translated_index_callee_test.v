@[translated]
module main

import v.tests.generics.paren_callee_tables

enum TranslatedOp {
	INC
	DEC
}

struct TranslatedSelection {
	N int
}

const SECOND = 1
const N = 1
const INDEXES = [0, 1]
const translated_table = [translated_inc, translated_dec]
const translated_fixed_table = [translated_inc, translated_dec]!
const translated_ops = {
	TranslatedOp.INC: translated_inc
	TranslatedOp.DEC: translated_dec
}

fn translated_inc(x int) int {
	return x + 1
}

fn translated_dec(x int) int {
	return x - 1
}

fn test_parenthesized_callee_indexed_by_translated_names() {
	selection := TranslatedSelection{
		N: 1
	}
	assert (translated_table[N])(5) == 4
	assert (translated_table[SECOND])(5) == 4
	assert (translated_fixed_table[N])(5) == 4
	assert (translated_table[selection.N])(5) == 4
	assert (translated_table[int(TranslatedOp.DEC)])(5) == 4
	assert (translated_ops[TranslatedOp.DEC])(5) == 4
	assert (translated_table[INDEXES[1]])(5) == 4
	assert (paren_callee_tables.ops[N])(5) == 4
	assert (paren_callee_tables.ops[INDEXES[1]])(5) == 4
}
