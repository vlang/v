import v.tests.c_enums.enumhelpercontext as imported
import v.tests.c_enums.enumhelperconsumer
import v.tests.c_enums.enumhelperdecoy as own
import v.tests.c_enums.enumhelperselected { selected_offset }

#include <stdio.h>
#include "@VMODROOT/vlib/v/tests/c_enums/lowercase_c_enum.h"

// The loop keeps these helpers out of reach of the checker's straight-line enum folding,
// so only compile-time evaluation can compute them inside a C-symbolic initializer.
@[comptime]
fn triangular(n int) int {
	mut total := 0
	for i in 1 .. n + 1 {
		total += i
	}
	return total
}

enum LoopHelper {
	base     = 2
	symbolic = C.enum_first_opt + triangular(4)
	member   = C.enum_first_opt + triangular(int(LoopHelper.base))
	branch   = if C.enum_first_opt > 0 { triangular(6) } else { triangular(5) }
	explicit = C.enum_first_opt + $comptime(triangular(7))
	next
}

enum FromC {
	first = C.enum_first_opt
	next
}

const c_backed = C.SEEK_END
const symbolic_const = C.SEEK_END + triangular(5)
// Initializers that read a value computed by C stay runtime computations.
// Explicit requests inside them still run during compilation.
const from_c_const = c_backed + triangular(3)
const from_c_member = triangular(int(FromC.next)) + $comptime(triangular(2))

fn test_comptime_calls_evaluate_beside_c_values() {
	assert int(LoopHelper.base) == 2
	assert int(LoopHelper.symbolic) == 13
	assert int(LoopHelper.member) == 6
	assert int(LoopHelper.branch) == 21
	assert int(LoopHelper.explicit) == 31
	assert int(LoopHelper.next) == 32
	assert symbolic_const == C.SEEK_END + 15
	assert from_c_const == C.SEEK_END + 6
	assert from_c_member == 13
}

// These caller bindings must not affect helper declarations in other files.
const delta = 100
const base = 1000
const argument = 4

type Local = u16

@[comptime]
fn offset(value int) int {
	return value + 1000
}

enum KnownImportedCall {
	qualified    = imported.offset(argument)
	selected     = int(selected_offset(u8(255) + argument))
	parameter    = int(imported.widths(u8(255) + argument))
	returned     = int(imported.return_width(250))
	casted       = imported.cast_width(259)
	other_module = own.offset(argument)
	local        = offset(argument)
}

enum SymbolicImportedCall {
	qualified    = C.enum_first_opt + imported.offset(argument)
	selected     = C.enum_first_opt + int(selected_offset(u8(255) + argument))
	parameter    = C.enum_first_opt + int(imported.widths(u8(255) + argument))
	returned     = C.enum_first_opt + int(imported.return_width(250))
	casted       = C.enum_first_opt + imported.cast_width(259)
	other_module = C.enum_first_opt + own.offset(argument)
	local        = C.enum_first_opt + offset(argument)
}

enum Values {
	local = own.offset(argument)
}

enum MainMemberCall {
	base  = 5
	value = C.enum_first_opt + imported.offset(int(MainMemberCall.base))
}

enum BackedValues as u16 {
	base     = 1000
	symbolic = u16(C.enum_first_opt + imported.offset(int(BackedValues.base)))
}

@[flag]
enum MainMemberFlag {
	base     = 0
	selected = imported.offset(int(MainMemberCall.base))
}

fn test_imported_enum_helpers_keep_their_declaration_context() {
	assert delta == 100
	assert base == 1000
	assert Local(259) == 259
	assert own.Word(259) == 259
	mut known := []int{}
	$for member in KnownImportedCall.values {
		known << int(member.value)
	}
	assert known == [11, 14, 10, 1, 3, 104, 1004]
	assert int(SymbolicImportedCall.qualified) == 14
	assert int(SymbolicImportedCall.selected) == 17
	assert int(SymbolicImportedCall.parameter) == 13
	assert int(SymbolicImportedCall.returned) == 4
	assert int(SymbolicImportedCall.casted) == 6
	assert int(SymbolicImportedCall.other_module) == 107
	assert int(SymbolicImportedCall.local) == 1007
	assert int(enumhelperconsumer.Values.known) == 12
	assert int(enumhelperconsumer.Values.symbolic) == 15
	assert int(enumhelperconsumer.Values.symbolic_member) == 14
	assert int(enumhelperconsumer.CopiedValues.value) == 14
	assert int(enumhelperconsumer.TransitiveValues.value) == 14
	assert int(enumhelperconsumer.BackedValues.symbolic) == 14
	assert int(enumhelperconsumer.BackedValues.next) == 15
	assert int(enumhelperconsumer.BackedValues.copied) == 14
	assert int(enumhelperconsumer.FlagValues.selected) == 1 << 11
	assert enumhelperconsumer.FlagValues.selected.str() == 'FlagValues{.selected}'
	assert int(enumhelperconsumer.BackedFlagValues.selected) == 1 << 11
	assert enumhelperconsumer.BackedFlagValues.selected.str() == 'BackedFlagValues{.selected}'
	assert int(MainMemberCall.value) == 15
	assert u16(BackedValues.base) == 1000
	assert u16(BackedValues.symbolic) == 1010
	assert int(MainMemberFlag.selected) == 1 << 12
	assert MainMemberFlag.selected.str() == 'MainMemberFlag{.selected}'
	mut same_named := []int{}
	$for member in Values.values {
		same_named << int(member.value)
	}
	assert same_named == [104]
}
