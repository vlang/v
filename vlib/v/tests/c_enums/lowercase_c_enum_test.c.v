import v.tests.c_enums.forwardsource
import v.tests.c_enums.importedflags

#include "@VMODROOT/vlib/v/tests/c_enums/lowercase_c_enum.h"

enum LowercaseCEnum {
	first  = C.enum_first_opt
	second = C.enum_second_opt
	third  = C.enum_third_opt + 1
}

fn test_lowercase_c_enum_values() {
	assert int(LowercaseCEnum.first) == 3
	assert int(LowercaseCEnum.second) == 4
	assert int(LowercaseCEnum.third) == 6
	assert LowercaseCEnum.second.str() == 'second'
}

enum CopiedCEnum {
	first = int(LowercaseCEnum.first)
	next
	reset = 10
	after_reset
}

enum TransitiveCEnum {
	first = int(CopiedCEnum.next)
	next
}

@[_allow_multiple_values]
enum SameEnumCopy {
	first  = C.enum_first_opt
	copied = int(SameEnumCopy.first)
	next
}

fn test_same_enum_c_copy_remains_symbolic() {
	assert int(SameEnumCopy.copied) == 3
	assert int(SameEnumCopy.next) == 4
	mut values := []int{}
	$for member in SameEnumCopy.values {
		values << int(member.value)
	}
	assert values == [3, 3, 4]
	copied := SameEnumCopy.from_string('copied') or { panic('missing enum member') }
	assert int(copied) == 3
}

enum UnknownReset {
	first = C.enum_first_opt
	next
	zero  = 0
	after_zero
}

fn test_c_derived_implicit_successor_can_reset_to_zero() {
	assert int(UnknownReset.next) == 4
	assert int(UnknownReset.zero) == 0
	assert int(UnknownReset.after_zero) == 1
	mut values := []int{}
	$for member in UnknownReset.values {
		values << int(member.value)
	}
	assert values == [3, 4, 0, 1]
}

fn test_c_derived_enum_selector_remains_symbolic() {
	assert int(CopiedCEnum.first) == 3
	assert int(CopiedCEnum.next) == 4
	assert int(CopiedCEnum.reset) == 10
	assert int(CopiedCEnum.after_reset) == 11
	assert int(TransitiveCEnum.first) == 4
	assert int(TransitiveCEnum.next) == 5
}

fn test_c_derived_enum_reflection_preserves_values() {
	mut values := []int{}
	mut metadata := []EnumData{}
	$for member in LowercaseCEnum.values {
		values << int(member.value)
		metadata << member
	}
	assert values == [3, 4, 6]
	assert metadata.map(it.value) == [i64(3), 4, 6]
	mut copied_values := []int{}
	$for member in CopiedCEnum.values {
		copied_values << int(member.value)
	}
	assert copied_values == [3, 4, 10, 11]
}

fn test_c_derived_enum_from_string_preserves_values() {
	value := LowercaseCEnum.from_string('second') or { panic('missing enum member') }
	assert int(value) == 4
	copied := CopiedCEnum.from_string('next') or { panic('missing enum member') }
	assert int(copied) == 4
}

enum KnownFlagPosition {
	third = 3
}

@[flag]
enum VEnumPositionFlag {
	item = int(KnownFlagPosition.third)
	next
}

@[flag]
enum VEnumPositionFlag64 as u64 {
	item = int(KnownFlagPosition.third)
	next
}

fn test_v_enum_selector_as_flag_position() {
	assert int(VEnumPositionFlag.item) == 8
	assert int(VEnumPositionFlag.next) == 16
	assert u64(VEnumPositionFlag64.item) == 8
	assert u64(VEnumPositionFlag64.next) == 16
}

enum BackedFlagPosition as u8 {
	third = 3
}

@[flag]
enum BackedPositionFlag {
	item = int(BackedFlagPosition.third)
	next
}

@[flag]
enum BackedPositionFlag64 as u64 {
	item = int(BackedFlagPosition.third)
	next
}

fn test_backed_enum_selector_as_flag_position() {
	assert int(BackedPositionFlag.item) == 8
	assert int(BackedPositionFlag.next) == 16
	assert u64(BackedPositionFlag64.item) == 8
	assert u64(BackedPositionFlag64.next) == 16
}

fn test_selectively_imported_enum_as_flag_position() {
	assert int(importedflags.Flags.item) == 8
	assert int(importedflags.Flags.next) == 16
}

enum ImportedCopy {
	first = int(forwardsource.Source.next)
}

enum ForwardTransitive {
	first = int(ForwardCopy.next)
	next
}

enum ForwardCopy {
	first = int(ForwardSource.first)
	next
}

enum ForwardTransitiveBacked as u64 {
	first = u64(ForwardBackedCopy.next)
	next
}

enum ForwardBackedCopy as u64 {
	first = u64(ForwardBackedSource.first)
	next
}

enum ForwardBackedSource as u64 {
	first = C.enum_first_opt
	next
}

enum NarrowCopy {
	first = int(NarrowSource.first)
}

enum NarrowSource as u8 {
	first = C.enum_first_opt + 254
}

enum ForwardSource {
	first = C.enum_first_opt
	next
}

fn test_forward_c_derived_enum_copies() {
	assert int(ForwardCopy.first) == 3
	assert int(ForwardCopy.next) == 4
	assert int(ForwardTransitive.first) == 4
	assert int(ForwardTransitive.next) == 5
	assert u64(ForwardBackedCopy.first) == 3
	assert u64(ForwardBackedCopy.next) == 4
	assert u64(ForwardTransitiveBacked.first) == 4
	assert u64(ForwardTransitiveBacked.next) == 5
	assert int(NarrowCopy.first) == 1
	assert int(ImportedCopy.first) == 7
}

@[comptime]
fn symbolic_enum_offset(value int) int {
	return value + 1
}

enum KnownCallEnum {
	value = symbolic_enum_offset(symbolic_enum_offset(1))
}

enum CopiedSymbolicCallEnum {
	value = int(SymbolicCallEnum.nested)
	next
}

enum TransitiveSymbolicCallEnum {
	value       = int(CopiedSymbolicCallEnum.next)
	conditional = int(SymbolicCallEnum.conditional)
}

enum SymbolicCallEnum {
	known       = 4
	plain       = C.enum_first_opt + symbolic_enum_offset(1)
	nested      = C.enum_first_opt + symbolic_enum_offset(symbolic_enum_offset(2))
	casted      = C.enum_first_opt + int(u8(symbolic_enum_offset(258)))
	prefix      = C.enum_first_opt - (-symbolic_enum_offset(5))
	member      = C.enum_first_opt + symbolic_enum_offset(int(SymbolicCallEnum.known))
	conditional = if C.enum_first_opt > symbolic_enum_offset(1) {
		symbolic_enum_offset(10)
	} else {
		12
	}
	else_if     = if C.enum_first_opt < 0 {
		13
	} else if C.enum_second_opt > 0 {
		symbolic_enum_offset(13)
	} else {
		15
	}
	unselected  = if C.enum_first_opt > 0 {
		16
	} else {
		symbolic_enum_offset(19)
	}
	narrowed    = if C.enum_first_opt > 0 {
		int(u8(symbolic_enum_offset(258)))
	} else {
		int(u8(symbolic_enum_offset(259)))
	}
	size        = int(sizeof(int)) + C.enum_first_opt
	character   = `a` + C.enum_first_opt
}

fn test_known_comptime_calls_fold_inside_symbolic_enum_initializers() {
	assert int(KnownCallEnum.value) == 3
	assert int(SymbolicCallEnum.plain) == 5
	assert int(SymbolicCallEnum.nested) == 7
	assert int(SymbolicCallEnum.casted) == 6
	assert int(SymbolicCallEnum.prefix) == 9
	assert int(SymbolicCallEnum.member) == 8
	assert int(SymbolicCallEnum.conditional) == 11
	assert int(SymbolicCallEnum.else_if) == 14
	assert int(SymbolicCallEnum.unselected) == 16
	assert int(SymbolicCallEnum.narrowed) == 3
	assert int(SymbolicCallEnum.size) == int(sizeof(int)) + 3
	assert int(SymbolicCallEnum.character) == 100
	assert int(CopiedSymbolicCallEnum.value) == 7
	assert int(CopiedSymbolicCallEnum.next) == 8
	assert int(TransitiveSymbolicCallEnum.value) == 8
	assert int(TransitiveSymbolicCallEnum.conditional) == 11
}
