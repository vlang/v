module main

import os

const sum_ownership_compiler = os.join_path(os.real_path(os.vtmp_dir()), 'sum_ownership_compiler_${os.getpid()}') + $if windows { '.exe' } $else { '' }

fn testsuite_begin() {
	os.find_abs_path_of_executable('clang') or { return }
	// Both fixtures need the same driver with assertions enabled.
	vlib := os.join_path(@VEXEROOT, 'vlib')
	build := os.exec([@VEXE, '-gc', 'none', '-prealloc', '-d', 'ownership', '-path', vlib, '-o',
		sum_ownership_compiler, os.join_path(vlib, 'v', 'v.v')])
	assert build.exit_code == 0, build.output
}

fn testsuite_end() {
	os.rm(sum_ownership_compiler) or {}
}

fn test_sumtype_pointer_owners_move_once_and_borrows_remain_copyable() {
	cc := os.find_abs_path_of_executable('clang') or { return }
	dir := os.join_path(os.vtmp_dir(), 'sumtype_pointer_ownership_${os.getpid()}')
	os.mkdir_all(os.join_path(dir, 'or_owners'))!
	os.mkdir_all(os.join_path(dir, 'ordinary_owners'))!
	defer { os.rmdir_all(dir) or {} }
	compiler := sum_ownership_compiler
	header := os.join_path(dir, 'drops.h')
	os.write_file(header, '#ifndef V_TEST_SUMTYPE_POINTER_DROPS_H
#define V_TEST_SUMTYPE_POINTER_DROPS_H
#include <assert.h>
static int drop_counts[16];
static void* dropped_addresses[16];
static void sum_record_drop(int code, void* address) {
 assert(code > 0 && code < 16);
 assert(drop_counts[code] == 0);
 drop_counts[code]++;
 dropped_addresses[code] = address;
}
static int sum_drop_count(int code) { return drop_counts[code]; }
static void* sum_last_drop(int code) { return dropped_addresses[code]; }
#endif
')!
	source := os.join_path(dir, 'main.c.v')
	os.write_file(source, '#include "${header}"
import os
import or_owners
import ordinary_owners
import strconv
fn C.sum_record_drop(code int, address voidptr)
fn C.sum_drop_count(code int) int
fn C.sum_last_drop(code int) voidptr
interface Drop { mut: drop() }
struct Item implements Drop { code int }
fn (item &Item) free() { C.sum_record_drop(item.code, voidptr(item)) }
fn (mut item Item) drop() { C.sum_record_drop(item.code, voidptr(&item)) }
type Choice = int | &Item
type ItemPointer = &Item
type AliasPointer = ItemPointer
type AliasChoice = int | AliasPointer
type ValueChoice = int | Item
type ScalarChoice = bool | int
struct Empty {}
type EmptyChoice = Empty | int
struct Holder { item &Item }
struct SumHolder { value Choice }
fn borrowed(item &Item) &Item { return item }
fn borrowed_sum(item &Item) Choice { return Choice(item) }
fn fresh(code int) Choice { return Choice(&Item{code: code}) }
fn mixed(owned bool, item &Item) Choice {
 if owned { return Choice(&Item{code: 4}) }
 return Choice(item)
}
fn mixed_code(owned bool, item &Item, code int) Choice {
 if owned { return Choice(&Item{code: code}) }
 return Choice(item)
}
fn original_reassignment_after_move() {
 mut original := Choice(&Item{code: 1})
 address := voidptr(original as &Item)
 copy := original
 original = Choice(0)
 assert original is int
 assert voidptr(copy as &Item) == address
 assert C.sum_drop_count(1) == 0
}
fn copy_reassignment_after_move() {
 original := fresh(2)
 address := voidptr(original as &Item)
 mut copy := original
 copy = Choice(0)
 assert copy is int
 assert C.sum_drop_count(2) == 1
 assert C.sum_last_drop(2) == address
}
fn borrowed_copies(item &Item, holder &Holder) {
 value := Choice(item)
 copy := value
 another := value
 assert voidptr(value as &Item) == voidptr(item)
 assert voidptr(copy as &Item) == voidptr(item)
 assert voidptr(another as &Item) == voidptr(item)
 projected := Choice(holder.item)
 projected_copy := projected
 assert voidptr(projected as &Item) == voidptr(projected_copy as &Item)
 returned := Choice(borrowed(item))
 returned_copy := returned
 assert voidptr(returned as &Item) == voidptr(returned_copy as &Item)
 borrowed_result := borrowed_sum(item)
 result_copy := borrowed_result
 another_result := borrowed_result
 assert voidptr(borrowed_result as &Item) == voidptr(item)
 assert voidptr(result_copy as &Item) == voidptr(item)
 assert voidptr(another_result as &Item) == voidptr(item)
 wrapped_result := Choice(borrowed_sum(item))
 wrapped_copy := Choice(wrapped_result)
 another_wrapped := wrapped_result
 assert voidptr(wrapped_result as &Item) == voidptr(item)
 assert voidptr(wrapped_copy as &Item) == voidptr(item)
 assert voidptr(another_wrapped as &Item) == voidptr(item)
 mut replacement := returned
 replacement = Choice(0)
 assert replacement is int
 assert (value as &Item).code == 3
 assert C.sum_drop_count(3) == 0
}
fn conditional(owned bool, item &Item) {
 value := if owned { Choice(&Item{code: 5}) } else { Choice(item) }
 assert (value as &Item).code == if owned { 5 } else { 3 }
}
fn mixed_storage_scope(item &Item) {
 source := SumHolder{value: Choice(mixed_code(true, item, 14))}
 field_alias := Choice(source.value)
 assert (field_alias as &Item).code == 14
 assert C.sum_drop_count(14) == 0
 values := [Choice(mixed_code(true, item, 15))]
 index_alias := Choice(values[0])
 assert (index_alias as &Item).code == 15
 assert C.sum_drop_count(15) == 0
}
fn borrowed_scope() {
 local := Item{code: 3}
 holder := Holder{item: &local}
 borrowed_copies(&local, &holder)
 from_call := mixed(false, &local)
 assert voidptr(from_call as &Item) == voidptr(&local)
 borrowed_alias := from_call
 assert voidptr(borrowed_alias as &Item) == voidptr(&local)
 wrapped_borrow := Choice(Choice(mixed(false, &local)))
 wrapped_alias := Choice(wrapped_borrow)
 assert voidptr(wrapped_alias as &Item) == voidptr(&local)
 conditional(false, &local)
 assert C.sum_drop_count(3) == 0
 from_owned_call := mixed(true, &local)
 assert (from_owned_call as &Item).code == 4
 owned_alias := from_owned_call
 assert (owned_alias as &Item).code == 4
 conditional_local := if local.code == 3 { Choice(&Item{code: 8}) } else { Choice(&local) }
 conditional_alias := conditional_local
 assert (conditional_alias as &Item).code == 8
 borrowed_local := if local.code == 0 { Choice(&Item{code: 9}) } else { Choice(&local) }
 local_alias := borrowed_local
 assert voidptr(local_alias as &Item) == voidptr(&local)
 wrapped_owned := Choice(mixed_code(true, &local, 10))
 wrapped_owned_alias := Choice(wrapped_owned)
 assert (wrapped_owned_alias as &Item).code == 10
 wrapped_conditional := Choice(if local.code == 3 { mixed_code(true, &local, 11) } else { Choice(&local) })
 conditional_copy := Choice(wrapped_conditional)
 assert (conditional_copy as &Item).code == 11
 pure_fresh := Choice(Choice(fresh(12)))
 fresh_alias := Choice(pure_fresh)
 assert (fresh_alias as &Item).code == 12
 wrapped_match := Choice(match local.code { 3 { mixed_code(true, &local, 13) } else { Choice(&local) } })
 match_copy := wrapped_match
 assert (match_copy as &Item).code == 13
 mixed_storage_scope(&local)
 assert C.sum_drop_count(14) == 1
 assert C.sum_drop_count(15) == 1
 conditional(true, &local)
 assert C.sum_drop_count(5) == 1
}
fn aliased_scope() {
 value := AliasChoice(AliasPointer(ItemPointer(&Item{code: 6})))
 assert (value as AliasPointer).code == 6
}
fn owned_value_scope() {
 original := Item{code: 7}
 value := ValueChoice(original)
 assert (value as Item).code == 7
}
fn scalar_copies() {
 value := ScalarChoice(9)
 copy := value
 another := value
 assert (value as int) == 9
 assert (copy as int) == 9
 assert (another as int) == 9
 empty := EmptyChoice(Empty{})
 empty_copy := empty
 another_empty := empty
 assert empty is Empty
 assert empty_copy is Empty
 assert another_empty is Empty
}
fn verify_owners() {
 parsed := strconv.atoi("12") or { panic(err) }
 floating := strconv.atof64("1.5") or { panic(err) }
 assert parsed == 12
 assert floating == 1.5
 scalar_copies()
 original_reassignment_after_move()
 assert C.sum_drop_count(1) == 1
 copy_reassignment_after_move()
 assert C.sum_drop_count(2) == 1
 borrowed_scope()
 assert C.sum_drop_count(3) == 1
 assert C.sum_drop_count(4) == 1
 assert C.sum_drop_count(5) == 1
 aliased_scope()
 assert C.sum_drop_count(6) == 1
 owned_value_scope()
 assert C.sum_drop_count(7) == 1
 assert C.sum_drop_count(8) == 1
 assert C.sum_drop_count(9) == 0
 assert C.sum_drop_count(10) == 1
 assert C.sum_drop_count(11) == 1
 assert C.sum_drop_count(12) == 1
 assert C.sum_drop_count(13) == 1
 assert C.sum_drop_count(14) == 1
 assert C.sum_drop_count(15) == 1
}
fn main() {
 match os.args[1] {
  "owners" { verify_owners() }
  "fallible" { or_owners.verify_fallible() }
  "ordinary" { ordinary_owners.verify_ordinary() }
  else { panic("unknown pointer ownership probe") }
 }
}
')!
	// A method named drop is ordinary user code unless the type implements Drop.
	// Keep it unreachable so a spurious destructor also exposes missing C retention.
	ordinary_source := os.join_path(dir, 'ordinary_owners', 'ordinary_owners.c.v')
	os.write_file(ordinary_source, 'module ordinary_owners
#include "${header}"
fn C.sum_record_drop(code int, address voidptr)
fn C.sum_drop_count(code int) int
struct Item { code int }
fn (mut item Item) drop() { C.sum_record_drop(item.code, voidptr(&item)) }
type Choice = int | &Item
fn ordinary_scope() {
 mut value := Choice(&Item{code: 8})
 value = Choice(0)
 assert value is int
 assert C.sum_drop_count(8) == 0
 mut original := Choice(&Item{code: 9})
 copy := original
 original = Choice(0)
 assert original is int
 assert (copy as &Item).code == 9
 assert C.sum_drop_count(9) == 0
 plain := Item{code: 10}
 plain_copy := plain
 assert plain.code == 10
 assert plain_copy.code == 10
}
pub fn verify_ordinary() {
 ordinary_scope()
 assert C.sum_drop_count(8) == 0
 assert C.sum_drop_count(9) == 0
 assert C.sum_drop_count(10) == 0
}
')!
	os.write_file(os.join_path(dir, 'or_owners', 'or_owners.c.v'), 'module or_owners
#include "${header}"
fn C.sum_record_drop(code int, address voidptr)
fn C.sum_drop_count(code int) int
interface Drop { mut: drop() }
struct Item implements Drop { code int }
fn (item &Item) free() { C.sum_record_drop(item.code, voidptr(item)) }
fn (mut item Item) drop() { C.sum_record_drop(item.code, voidptr(&item)) }
type Choice = int | &Item
fn result_value(mode int, item &Item, code int) !Choice {
 if mode == 0 { return error("fallback") }
 if mode == 1 { return Choice(&Item{code: code}) }
 return Choice(item)
}
fn option_value(mode int, item &Item, code int) ?Choice {
 if mode == 0 { return none }
 if mode == 1 { return Choice(&Item{code: code}) }
 return Choice(item)
}
fn borrowed_result(item &Item) !Choice { return Choice(item) }
fn borrowed_option(item &Item) ?Choice { return Choice(item) }
fn maybe_fresh(owned bool, code int) !Choice {
 if owned { return Choice(&Item{code: code}) }
 return error("absent")
}
fn flow_pair(first Choice, second Choice) Choice { assert first is int; return second }
fn flow_absent_bool() !bool { return error("absent") }
fn cleared_alias_scope() {
 mut local := Item{code: 9}
 value := maybe_fresh(false, 12) or {
  mut inner := Choice(0)
  for i in 0 .. 2 {
   iteration := Choice(&local)
   assert voidptr(iteration as &Item) == voidptr(&local)
   inner = iteration
   assert i < 2
  }
  inner = Choice(0)
  inner
 }
 alias := Choice(value)
 local = Item{code: 10}
 assert alias is int
 assert C.sum_drop_count(9) == 1
}
fn cleared_exits_scope() {
 mut local := Item{code: 12}
 broken := maybe_fresh(false, 14) or {
  mut inner := Choice(0)
  for i in 0 .. 2 {
   if local.code == 12 { inner = Choice(&local); break }
   inner = Choice(0)
   assert i < 2
  }
  inner = Choice(0)
  inner
 }
 continued := maybe_fresh(false, 14) or {
  mut inner := Choice(0)
  for i in 0 .. 2 {
   if local.code == 12 { continue }
   inner = Choice(&local)
   inner = Choice(0)
   assert i < 2
  }
  inner
 }
 wrapped_broken := maybe_fresh(false, 14) or {
  mut inner := Choice(0)
  for i in 0 .. 2 {
   temporary := Choice(maybe_fresh(false, 14) or { inner = Choice(&local); break })
   assert temporary is int
   inner = Choice(0)
   assert i < 2
  }
  inner = Choice(0)
  inner
 }
 called_continued := maybe_fresh(false, 14) or {
  mut inner := Choice(0)
  for i in 0 .. 2 {
   temporary := flow_pair(maybe_fresh(false, 14) or { inner = Choice(&local); continue }, maybe_fresh(false, 14) or { inner = Choice(0); Choice(0) })
   assert temporary is int
   inner = Choice(0)
   assert i < 2
  }
  inner = Choice(0)
  inner
 }
 condition_cleared := maybe_fresh(false, 14) or {
  mut inner := Choice(0)
  for outer_i in 0 .. 2 {
   for (flow_absent_bool() or { inner = Choice(&local); break }) {
    inner = Choice(0)
   }
   inner = Choice(0)
   assert outer_i < 2
  }
  inner
 }
 broken_alias := Choice(broken)
 continued_alias := Choice(continued)
 wrapped_broken_alias := Choice(wrapped_broken)
 called_continued_alias := Choice(called_continued)
 condition_cleared_alias := Choice(condition_cleared)
 local = Item{code: 13}
 assert broken_alias is int
 assert continued_alias is int
 assert wrapped_broken_alias is int
 assert called_continued_alias is int
 assert condition_cleared_alias is int
 assert C.sum_drop_count(12) == 1
}
fn result_success(item &Item) ! {
 value := result_value(1, item, 1)!
 alias := Choice(value)
 assert (alias as &Item).code == 1
 assert C.sum_drop_count(1) == 0
}
fn option_success(item &Item) ? {
 value := option_value(1, item, 2)?
 alias := Choice(value)
 assert (alias as &Item).code == 2
 assert C.sum_drop_count(2) == 0
}
fn result_fallback(item &Item) {
 value := Choice(result_value(0, item, 3) or { Choice(&Item{code: 3}) })
 alias := value
 assert (alias as &Item).code == 3
 assert C.sum_drop_count(3) == 0
}
fn option_fallback(item &Item) {
 fallback := Choice(&Item{code: 4})
 value := option_value(0, item, 4) or { fallback }
 alias := Choice(value)
 assert (alias as &Item).code == 4
 assert C.sum_drop_count(4) == 0
}
fn forward_scope(item &Item) {
 result := forward_result(item) or { panic(err) }
 assert (result as &Item).code == 5
 option := forward_option(item) or { panic("none") }
 assert (option as &Item).code == 6
 fallback := forward_fallback(item) or { panic(err) }
 assert (fallback as &Item).code == 11
 assert C.sum_drop_count(5) == 0
 assert C.sum_drop_count(6) == 0
 assert C.sum_drop_count(11) == 0
}
fn forward_fallback(item &Item) !Choice {
 owned := Choice(&Item{code: 11})
 return Choice(result_value(0, item, 12) or { owned })
}
fn forward_result(item &Item) !Choice {
 value := result_value(1, item, 5)!
 return value
}
fn forward_option(item &Item) ?Choice {
 value := option_value(1, item, 6)?
 return value
}
fn borrowed_controls(item &Item) ! {
 mixed := result_value(2, item, 8)!
 mixed_alias := Choice(mixed)
 assert voidptr(mixed_alias as &Item) == voidptr(item)
 result := borrowed_result(item)!
 result_copy := result
 another_result := Choice(result)
 assert voidptr(result as &Item) == voidptr(item)
 assert voidptr(result_copy as &Item) == voidptr(item)
 assert voidptr(another_result as &Item) == voidptr(item)
 option := borrowed_option(item) or { Choice(item) }
 option_copy := Choice(option)
 another_option := option
 assert voidptr(option as &Item) == voidptr(item)
 assert voidptr(option_copy as &Item) == voidptr(item)
 assert voidptr(another_option as &Item) == voidptr(item)
 assert C.sum_drop_count(7) == 0
 assert C.sum_drop_count(8) == 0
}
pub fn verify_fallible() {
 local := Item{code: 7}
 result_success(&local) or { panic(err) }
 assert C.sum_drop_count(1) == 1
 option_success(&local) or { panic("none") }
 assert C.sum_drop_count(2) == 1
 result_fallback(&local)
 assert C.sum_drop_count(3) == 1
 option_fallback(&local)
 assert C.sum_drop_count(4) == 1
 forward_scope(&local)
 assert C.sum_drop_count(5) == 1
 assert C.sum_drop_count(6) == 1
 borrowed_controls(&local) or { panic(err) }
 assert C.sum_drop_count(7) == 0
 assert C.sum_drop_count(8) == 0
 cleared_alias_scope()
 assert C.sum_drop_count(9) == 1
 assert C.sum_drop_count(10) == 1
 assert C.sum_drop_count(11) == 1
 cleared_exits_scope()
 assert C.sum_drop_count(12) == 1
 assert C.sum_drop_count(13) == 1
}
')!
	binary := os.join_path(dir, 'owners')
	program := binary + $if windows { '.exe' } $else { '' }
	c_file := '${binary}.c'
	// Omit diagnostic runtime code so native and C-only builds are comparable.
	mut build_args := [compiler, '-nocache', '-no-closures', '-gc', 'none', '-cc', cc, '-b', 'c',
		'-d', 'no_backtrace', '-d', 'no_segfault_handler']
	$if linux && glibc ? {
		build_args << '-glibc'
	} $else $if linux && musl ? {
		build_args << '-musl'
	}
	previous_jobs := os.getenv('VJOBS')
	defer {
		if previous_jobs.len > 0 {
			os.setenv('VJOBS', previous_jobs, true)
		} else {
			os.unsetenv('VJOBS')
		}
	}
	for mode in ['-autofree', '-ownership'] {
		for prealloc in [false, true] {
			mut command := [...build_args, mode]
			if prealloc { command << '-prealloc' }
			mut checked_c := ''
			for jobs in ['1', '3'] {
				os.setenv('VJOBS', jobs, true)
				label := '${mode}, jobs=${jobs}, prealloc=${prealloc}'
				matches := if checked_c != '' {
					generated := os.exec([...command, '-o', c_file, source])
					assert generated.exit_code == 0, '${label}: ${generated.output}'
					os.read_file(c_file)! == checked_c
				} else {
					false
				}
				if !matches {
					built := os.exec([...command, '-o', program, source])
					assert built.exit_code == 0, '${label}: ${built.output}'
					checked_c = os.read_file(c_file)!
				}
				// Each probe starts in its own process with fresh drop counters.
				for probe in ['owners', 'fallible', 'ordinary'] {
					result := os.exec([program, probe])
					assert result.exit_code == 0, '${probe}, ${label}: ${result.output}'
				}
			}
		}
	}
}

fn test_returned_pointer_sum_acquires_promoted_local_once() {
	cc := os.find_abs_path_of_executable('clang') or { return }
	dir := os.join_path(os.vtmp_dir(), 'sum_local_transfer_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	compiler := sum_ownership_compiler
	header := os.join_path(dir, 'drops.h')
	os.write_file(header, 'static int transfer_drops[35];
static void transfer_record(int code) { transfer_drops[code]++; }
static int transfer_count(int code) { return transfer_drops[code]; }
static int transfer_visits;
static int transfer_index(void) { transfer_visits++; return 0; }
static int transfer_visit_count(void) { return transfer_visits; }
')!
	path := os.join_path(dir, 'main.c.v')
	os.write_file(path, '#include "${header}"
fn C.transfer_record(code int)
fn C.transfer_count(code int) int
fn C.transfer_index() int
fn C.transfer_visit_count() int
@[aligned: 64]
struct Item implements Drop { code int }
fn (item &Item) free() { C.transfer_record(item.code) }
fn (mut item Item) drop() { C.transfer_record(item.code) }
type Choice = int | &Item
struct Holder { item &Item }
struct SumHolder { mut: value Choice }
struct MixedSumHolder { borrowed Choice; owned Choice }
fn borrow(item &Item) &Item { return item }
fn result_borrow(item &Item) !Choice { return Choice(item) }
fn option_borrow(item &Item) ?Choice { return Choice(item) }
fn or_local_return_cleanup() {
 result := result_local_factory()
 option := option_local_factory()
 assert (result as &Item).code == 33
 assert (option as &Item).code == 34
 assert C.transfer_count(33) == 0
 assert C.transfer_count(34) == 0
}
fn result_local_factory() Choice {
 local := Item{code: 33}
 value := result_borrow(&local) or { Choice(0) }
 assert voidptr(value as &Item) == voidptr(&local)
 return value
}
fn option_local_factory() Choice {
 local := Item{code: 34}
 value := option_borrow(&local) or { Choice(0) }
 assert voidptr(value as &Item) == voidptr(&local)
 return value
}
@[noinline]
fn ordinary_factory() Choice {
 local := Item{code: 1}
 first := Choice(&local)
 second := Choice(&local)
 alias := first
 assert voidptr(second as &Item) == voidptr(alias as &Item)
 assert voidptr(alias as &Item) == voidptr(&local)
 return alias
}
@[manualfree; noinline]
fn manual_factory() Choice {
 local := Item{code: 2}
 first := Choice(&local)
 alias := first
 assert voidptr(alias as &Item) == voidptr(&local)
 return alias
}
@[noinline]
fn direct_factory() Choice {
 local := Item{code: 3}
 return Choice(&local)
}
@[noinline]
fn borrowed_call_local_factory() Choice {
 local := Item{code: 13}
 return Choice(borrow(&local))
}
@[noinline]
fn nested_factory(flag bool) Choice {
 mut owner := Choice(0)
 mut result := Choice(0)
 if flag {
  local := Item{code: 5}
  owner = Choice(&local)
  result = Choice(&local)
  assert voidptr(result as &Item) == voidptr(&local)
  assert voidptr(owner as &Item) == voidptr(result as &Item)
 }
 assert C.transfer_count(5) == 0
 return result
}
@[noinline]
fn nested_alias_factory() Choice {
 mut result := Choice(0)
 if true {
  local := Item{code: 6}
  wrapped := Choice(&local)
  copied := wrapped
  result = copied
  assert voidptr(result as &Item) == voidptr(&local)
 }
 assert C.transfer_count(6) == 0
 return result
}
@[noinline]
fn conditional_factory(flag bool) Choice {
 local := Item{code: 7}
 return if flag { Choice(&local) } else { Choice(0) }
}
@[noinline]
fn match_factory(flag bool) Choice {
 local := Item{code: 8}
 return match flag {
  true { Choice(&local) }
  false { Choice(0) }
 }
}
@[noinline]
fn nested_owner_copy_factory() Choice {
 mut owner := Choice(0)
 if true {
  local := Item{code: 9}
  owner = Choice(&local)
 }
 copied := owner
 alias := copied
 return alias
}
@[noinline]
fn loop_factory() Choice {
 mut owner := Choice(0)
 for code in 10 .. 13 {
  assert C.transfer_count(14) == code - 10
  temporary := Item{code: 14}
  assert temporary.code == 14
  local := Item{code: code}
  wrapped := Choice(&local)
  owner = wrapped
  assert C.transfer_count(code) == 0
 }
 assert C.transfer_count(14) == 3
 assert C.transfer_count(10) == 1
 assert C.transfer_count(11) == 1
 assert C.transfer_count(12) == 0
 return owner
}
@[noinline]
fn loop_scope_cleanup() {
 mut owner := Choice(0)
 for _ in 0 .. 2 {
  local := Item{code: 15}
  owner = Choice(&local)
 }
 assert C.transfer_count(15) == 1
 assert (owner as &Item).code == 15
}
@[noinline]
fn projection_scope_cleanup() {
 mut holder := SumHolder{value: Choice(&Item{code: 16})}
 for i in 0 .. 2 {
  holder.value = Choice(&Item{code: 17})
  assert C.transfer_count(16) == 1
  assert C.transfer_count(17) == i
 }
 pointer := holder.value as &Item
 holder.value = Choice(pointer)
 holder.value = holder.value
 assert pointer.code == 17
 assert C.transfer_count(17) == 1
 local := Item{code: 18}
 holder.value = Choice(&local)
 assert voidptr(holder.value as &Item) == voidptr(&local)
 assert C.transfer_count(17) == 2
 assert C.transfer_count(18) == 0
 mut values := [Choice(&Item{code: 19})]
 values[C.transfer_index()] = Choice(&Item{code: 20})
 assert C.transfer_visit_count() == 1
 assert C.transfer_count(19) == 1
 element := values[0] as &Item
 values[0] = Choice(element)
 values[0] = values[0]
 assert element.code == 20
 assert C.transfer_count(20) == 0
 mut holders := [SumHolder{value: Choice(0)}]
 holders[C.transfer_index()].value = Choice(&Item{code: 21})
 assert C.transfer_visit_count() == 2
 assert C.transfer_count(21) == 0
 mut source := SumHolder{value: Choice(&Item{code: 24})}
 mut destination := SumHolder{value: Choice(&Item{code: 25})}
 same := source.value as &Item
 source.value = Choice(same)
 source.value = source.value
 destination.value = source.value
 assert C.transfer_count(25) == 1
 assert C.transfer_count(24) == 0
 assert (destination.value as &Item).code == 24
}
@[noinline]
fn forward_loop_cleanup() {
 first := forward_range_loop_factory()
 first_alias := first
 assert (first_alias as &Item).code == 22
 assert C.transfer_count(22) == 0
 second := forward_c_loop_factory()
 second_alias := second
 assert (second_alias as &Item).code == 23
 assert C.transfer_count(23) == 0
}
@[noinline]
fn forward_projection_cleanup() {
 field := forward_field_factory()
 assert (field as &Item).code == 29
 assert C.transfer_count(29) == 0
 assert C.transfer_count(31) == 1
 indexed := forward_index_factory()
 assert (indexed as &Item).code == 30
 assert C.transfer_count(30) == 0
 assert C.transfer_count(32) == 1
}
@[noinline]
fn forward_field_factory() Choice {
 holder := MixedSumHolder{borrowed: Choice(&Item{code: 31}), owned: Choice(&Item{code: 29})}
 return holder.owned
}
@[noinline]
fn forward_index_factory() Choice {
 values := [Choice(&Item{code: 30}), Choice(&Item{code: 32})]
 return values[0]
}
@[noinline]
fn aggregate_borrow_cleanup() {
 local := Item{code: 27}
 mut same_scope := SumHolder{value: Choice(0)}
 same_scope = SumHolder{value: Choice(&local)}
 assert voidptr(same_scope.value as &Item) == voidptr(&local)
 mixed := MixedSumHolder{borrowed: Choice(&local), owned: Choice(&Item{code: 26})}
 alias := mixed
 moved := alias
 assert voidptr(moved.borrowed as &Item) == voidptr(&local)
 assert (moved.owned as &Item).code == 26
 values := [SumHolder{value: Choice(&local)}]
 array_alias := values
 assert voidptr(array_alias[0].value as &Item) == voidptr(&local)
 flag := local.code == 27
 conditional := if flag { SumHolder{value: Choice(&local)} } else { SumHolder{value: Choice(0)} }
 assert voidptr(conditional.value as &Item) == voidptr(&local)
 fresh := if flag { SumHolder{value: Choice(&Item{code: 28})} } else { SumHolder{value: Choice(0)} }
 assert (fresh.value as &Item).code == 28
 assert C.transfer_count(26) == 0
 assert C.transfer_count(27) == 0
}
@[noinline]
fn forward_range_loop_factory() Choice {
 mut owner := Choice(0)
 for _ in 0 .. 1 {
  local := Item{code: 22}
  wrapped := Choice(&local)
  owner = wrapped
 }
 return owner
}
@[noinline]
fn forward_c_loop_factory() Choice {
 mut owner := Choice(0)
 for i := 0; i < 1; i++ {
  local := Item{code: 23}
  wrapped := Choice(&local)
  owner = wrapped
 }
 return owner
}
@[noinline]
fn churn_stack() u64 {
 mut words := [512]u64{}
 for i in 0 .. words.len { words[i] = u64(i + 1) * 97 }
 mut value := u64(0)
 for word in words { value ^= word }
 return value
}
@[noinline]
fn exercise_factories() {
 ordinary := ordinary_factory()
 manual := manual_factory()
 direct := direct_factory()
 assert C.transfer_count(1) == 0
 assert C.transfer_count(2) == 0
 assert C.transfer_count(3) == 0
 assert (ordinary as &Item).code == 1
 assert (manual as &Item).code == 2
 assert (direct as &Item).code == 3
 assert uint(voidptr(ordinary as &Item)) % 64 == 0
 nested := nested_factory(true)
 absent := nested_factory(false)
 assert absent is int
 assert churn_stack() != 0
 assert (nested as &Item).code == 5
 assert uint(voidptr(nested as &Item)) % 64 == 0
 assert C.transfer_count(5) == 0
 nested_alias := nested_alias_factory()
 assert (nested_alias as &Item).code == 6
 conditional := conditional_factory(true)
 assert (conditional as &Item).code == 7
 assert C.transfer_count(7) == 0
 matched := match_factory(true)
 assert (matched as &Item).code == 8
 assert C.transfer_count(8) == 0
 copied_owner := nested_owner_copy_factory()
 assert (copied_owner as &Item).code == 9
 looped := loop_factory()
 assert (looped as &Item).code == 12
 through_call := borrowed_call_local_factory()
 assert (through_call as &Item).code == 13
 assert C.transfer_count(13) == 0
}
@[noinline]
fn borrow_variants(item &Item, holder &Holder) {
 first := Choice(item)
 second := first
 call := Choice(borrow(item))
 selected := Choice(holder.item)
 assert voidptr(first as &Item) == voidptr(second as &Item)
 assert voidptr(call as &Item) == voidptr(selected as &Item)
 assert C.transfer_count(4) == 0
}
@[noinline]
fn exercise_borrowed() {
 local := Item{code: 4}
 first := Choice(&local)
 second := first
 holder := Holder{item: &local}
 borrow_variants(&local, &holder)
 assert voidptr(first as &Item) == voidptr(second as &Item)
 assert C.transfer_count(4) == 0
}
fn main() {
 exercise_factories()
 assert C.transfer_count(1) == 1
 assert C.transfer_count(2) == 1
 assert C.transfer_count(3) == 1
 assert C.transfer_count(5) == 1
 assert C.transfer_count(6) == 1
 assert C.transfer_count(7) == 1
 assert C.transfer_count(8) == 1
 assert C.transfer_count(9) == 1
 assert C.transfer_count(12) == 1
 assert C.transfer_count(13) == 1
 absent := conditional_factory(false)
 assert absent is int
 assert C.transfer_count(7) == 2
 unmatched := match_factory(false)
 assert unmatched is int
 assert C.transfer_count(8) == 2
 exercise_borrowed()
 assert C.transfer_count(4) == 1
 loop_scope_cleanup()
 assert C.transfer_count(15) == 2
 projection_scope_cleanup()
 assert C.transfer_count(16) == 1
 assert C.transfer_count(17) == 2
 assert C.transfer_count(18) == 1
 assert C.transfer_count(19) == 1
 assert C.transfer_count(20) == 1
 assert C.transfer_count(21) == 1
 forward_loop_cleanup()
 assert C.transfer_count(22) == 1
 assert C.transfer_count(23) == 1
 assert C.transfer_count(24) == 1
 assert C.transfer_count(25) == 1
 aggregate_borrow_cleanup()
 assert C.transfer_count(26) == 1
 assert C.transfer_count(27) == 1
 assert C.transfer_count(28) == 1
 forward_projection_cleanup()
 assert C.transfer_count(29) == 1
 assert C.transfer_count(30) == 1
 assert C.transfer_count(31) == 1
 assert C.transfer_count(32) == 1
 or_local_return_cleanup()
 assert C.transfer_count(33) == 1
 assert C.transfer_count(34) == 1
}')!
	previous_jobs := os.getenv('VJOBS')
	defer {
		if previous_jobs.len > 0 {
			os.setenv('VJOBS', previous_jobs, true)
		} else {
			os.unsetenv('VJOBS')
		}
	}
	program := os.join_path(dir, 'program')
	c_file := '${program}.c'
	// Keep the runtime focused on ownership. Backtrace and signal handling
	// otherwise produce different support code in native and C-only builds.
	mut build_args := [compiler, '-nocache', '-no-closures', '-gc', 'none', '-cc', cc, '-b', 'c',
		'-d', 'no_backtrace', '-d', 'no_segfault_handler']
	$if linux && glibc ? {
		build_args << '-glibc'
	} $else $if linux && musl ? {
		build_args << '-musl'
	}
	for mode in ['-autofree', '-ownership'] {
		for prealloc in [false, true] {
			mut command := [...build_args, mode]
			if prealloc { command << '-prealloc' }
			mut checked_c := ''
			for jobs in ['1', '3'] {
				os.setenv('VJOBS', jobs, true)
				label := '${mode}, jobs=${jobs}, prealloc=${prealloc}'
				if checked_c != '' {
					generated := os.exec([...command, '-o', c_file, path])
					assert generated.exit_code == 0, '${label}: ${generated.output}'
					if os.read_file(c_file)! == checked_c {
						continue
					}
				}
				result := os.exec([...command, '-o', program, 'run', path])
				assert result.exit_code == 0, '${label}: ${result.output}'
				checked_c = os.read_file(c_file)!
			}
		}
	}
	// Rejected programs are checked as modules of one program per mode.
	mut rejected_sources := ['struct Item { code int }
type Choice = int | &Item
fn factory(flag bool, item &Item) Choice {
 mut result := Choice(0)
 if true {
  local := Item{code: 1}
  wrapped := if flag { Choice(&local) } else { Choice(item) }
  result = wrapped
 }
 return result
}
fn main() { item := Item{code: 8}; value := factory(true, &item); assert value is &Item }']
	mut rejections := [ProgramRejection{0, 'ambiguous local pointer source outside its scope'}]
	unsupported := {
		'struct Item { code int }
type Choice = int | &Item
fn consume(flag bool, item &Item) {
 mut result := Choice(0)
 if true {
  local := Item{code: 1}
  wrapped := if flag { Choice(&local) } else { Choice(item) }
  result = wrapped
 }
 assert result is int || result is &Item
}
fn main() { item := Item{code: 8}; consume(true, &item) }':                                                                                                        'ambiguous local pointer source outside its scope'
		'struct Item { code int }
type Choice = int | &Item
fn borrow(item &Item) &Item { return item }
fn factory() Choice {
 mut result := Choice(0)
 if true {
  local := Item{code: 1}
  result = Choice(borrow(&local))
 }
 return result
}
fn main() { value := factory(); assert value is &Item }':                                                                                                                                                     'ambiguous local pointer source outside its scope'
		'struct Item { code int }
type Choice = int | &Item
fn factory(flag bool) Choice {
 return if flag {
  local := Item{code: 1}
  Choice(&local)
 } else { Choice(0) }
}
fn main() { value := factory(true); assert value is &Item }':                                                                                                                                                                                                                   'local declared inside an if or match expression'
		'struct Item { code int }
type Choice = int | &Item
fn factory(flag bool, item &Item) Choice {
 return Choice(if flag { local := Item{code: 5}; &local } else { item })
}
fn main() { item := Item{code: 8}; value := factory(true, &item); assert value is &Item }':                                                                                                                                                                                  'local declared inside an if or match expression'
		'struct Item { code int }
type Choice = int | &Item
fn absent() !Choice { return error("absent") }
fn factory() Choice {
 return absent() or { local := Item{code: 1}; Choice(&local) }
}
fn main() { value := factory(); assert value is &Item }':                                                                                                                                                                                                    '`or` block'
		'struct Item implements Drop { code int }
fn (item &Item) free() {}
fn (mut item Item) drop() {}
type Choice = int | &Item
fn factory() Choice {
 mut owner := Choice(0)
 mut loan := Choice(0)
 for _ in 0 .. 1 {
  local := Item{code: 1}
  owner = Choice(&local)
  loan = Choice(&local)
 }
 assert loan is &Item
 return owner
}
fn main() { value := factory(); assert value is &Item }':                                                        'borrowed by `loan`'
		'struct Item implements Drop { code int }
fn (item &Item) free() {}
fn (mut item Item) drop() {}
type Choice = int | &Item
fn factory() Choice {
 mut owner := Choice(0)
 mut loan := Choice(0)
 if true {
  local := Item{code: 1}
  owner = Choice(&local)
  loan = Choice(&local)
 }
 for _ in 0 .. 1 {
  loan := Choice(0)
  assert loan is int
 }
 assert loan is &Item
 return owner
}
fn main() { value := factory(); assert value is &Item }': 'borrowed by `loan`'
		'struct Item { code int }
type Choice = int | &Item
struct Inner { mut: value Choice }
struct Holder { mut: inner Inner }
fn main() {
 mut holder := Holder{inner: Inner{value: Choice(0)}}
 if true {
  local := Item{code: 1}
  wrapped := Choice(&local)
  holder.inner.value = wrapped
 }
 assert holder.inner.value is &Item
}':                                                                                                                  'shorter lifetime in aggregate storage'
		'struct Item { code int }
type Choice = int | &Item
fn main() {
 mut values := [Choice(0)]
 if true {
  local := Item{code: 1}
  values[0] = Choice(&local)
 }
 assert values[0] is &Item
}':                                                                                                                                                                                                                                                          'shorter lifetime in aggregate storage'
		'struct Item { code int }
type Choice = int | &Item
struct Holder { mut: value Choice }
fn factory() Choice {
 local := Item{code: 1}
 mut holder := Holder{value: Choice(0)}
 holder.value = Choice(&local)
 holder.value = holder.value
 alias := holder.value
 return alias
}
fn main() { value := factory(); assert value is &Item }':                                                                                                             'cannot return a sum field or element borrowing local storage'
		'struct Item { code int }
type Choice = int | &Item
fn factory() Choice {
 local := Item{code: 1}
 mut values := [Choice(0)]
 values[0] = Choice(&local)
 return values[0]
}
fn main() { value := factory(); assert value is &Item }':                                                                                                                                                                                                                 'cannot return a sum field or element borrowing local storage'
		'struct Item { code int }
type Choice = int | &Item
struct Holder { mut: value Choice }
fn consume(flag bool, item &Item) {
 mut holder := Holder{value: Choice(0)}
 holder.value = if flag {
  local := Item{code: 1}
  Choice(&local)
 } else { Choice(item) }
 assert holder.value is &Item
}
fn main() { item := Item{code: 8}; consume(true, &item) }':                                                                                           'shorter lifetime in aggregate storage'
	}
	aggregate_returns := ['return Holder{value: Choice(&local)}',
		'holder := Holder{value: Choice(&local)}; return holder']
	for returned in aggregate_returns {
		source := 'struct Item { code int }
type Choice = int | &Item
struct Holder { value Choice }
fn factory() Holder {
 local := Item{code: 1}
 ${returned}
}
fn main() { value := factory(); assert value.value is &Item }'
		rejected_sources << source
		rejections << ProgramRejection{0, 'cannot return a sum field or element borrowing local storage'}
	}
	aggregate_stores := [
		'struct Item { code int }
type Choice = int | &Item
struct Holder { mut: value Choice }
fn main() {
 mut outer := Holder{value: Choice(0)}
 if true {
  local := Item{code: 1}
  outer = Holder{value: Choice(&local)}
 }
 assert (outer.value as &Item).code == 1
}',
		'struct Item { code int }
type Choice = int | &Item
struct Holder { value Choice }
struct Nested { mut: inner Holder }
fn main() {
 mut outer := Nested{inner: Holder{value: Choice(0)}}
 if true {
  local := Item{code: 1}
  outer.inner = Holder{value: Choice(&local)}
 }
 assert outer.inner.value is &Item
}',
		'struct Item { code int }
type Choice = int | &Item
struct Holder { value Choice }
fn main() {
 mut outer := [Holder{value: Choice(0)}]
 if true {
  local := Item{code: 1}
  outer[0] = Holder{value: Choice(&local)}
 }
 assert outer[0].value is &Item
}',
		'struct Item { code int }
type Choice = int | &Item
fn main() {
 mut outer := [Choice(0)]
 if true {
  local := Item{code: 1}
  outer = [Choice(&local)]
 }
 assert outer[0] is &Item
}',
		'struct Item { code int }
type Choice = int | &Item
struct Holder { value Choice }
fn main() {
 mut outer := Holder{value: Choice(0)}
 if true {
  local := Item{code: 1}
  holder := Holder{value: Choice(&local)}
  alias := holder
  outer = alias
 }
 assert outer.value is &Item
}',
		'struct Item { code int }
type Choice = int | &Item
struct Holder { value Choice }
struct Nested { inner Holder }
fn main() {
 mut outer := Nested{inner: Holder{value: Choice(0)}}
 if true {
  local := Item{code: 1}
  holder := Holder{value: Choice(&local)}
  nested := Nested{inner: holder}
  alias := nested
  outer = alias
 }
 assert outer.inner.value is &Item
}',
		'struct Item { code int }
type Choice = int | &Item
struct Holder { value Choice }
fn consume(flag bool) {
 mut outer := Holder{value: Choice(0)}
 outer = if flag {
  local := Item{code: 1}
  holder := Holder{value: Choice(&local)}
  holder
 } else { Holder{value: Choice(0)} }
 assert outer.value is &Item
}
fn main() { consume(true) }',
	]
	for source in aggregate_stores {
		rejected_sources << source
		rejections << ProgramRejection{0, 'shorter lifetime in aggregate storage'}
	}
	mixed_loan := 'struct Item implements Drop { code int }
fn (mut item Item) drop() {}
type Choice = int | &Item
fn maybe(owned bool, item &Item) Choice {
 if owned { return Choice(&Item{code: 2}) }
 return Choice(item)
}
fn main() {
 mut local := Item{code: 1}
 value := maybe(false, &local)
 alias := value
 local = Item{code: 3}
 assert alias is &Item
}'
	mut mixed_sources := []string{}
	for initializer in [
		'maybe(false, &local)',
		'Choice(maybe(false, &local))',
		'Choice(Choice(maybe(false, &local)))',
		'Choice(if local.code == 1 { maybe(false, &local) } else { Choice(&local) })',
		'Choice(match local.code { 1 { maybe(false, &local) } else { Choice(&local) } })',
	] {
		mixed_sources << mixed_loan.replace(' value := maybe(false, &local)', ' value := ${initializer}')
	}
	mixed_sources << mixed_loan.replace(' alias := value', ' alias := Choice(value)')
	for wrapper in ['!', '?'] {
		base := mixed_loan.replace(') Choice {', ') ${wrapper}Choice {').replace('fn main() {', 'fn consume() ${wrapper} {')
		for initializer in [
			'maybe(false, &local) or { Choice(&Item{code: 4}) }',
			'Choice(maybe(false, &local) or { Choice(&Item{code: 4}) })',
			'maybe(false, &local)${wrapper}',
			'Choice(maybe(false, &local)${wrapper})',
		] {
			mixed_sources << base.replace(' value := maybe(false, &local)', ' value := ${initializer}') + '\nfn main() { consume() or {} }\n'
		}
	}
	flow_base := mixed_loan.replace(') Choice {', ') !Choice {').replace(' return Choice(item)', ' return error("absent")') + '
fn flow_passthrough(value Choice) Choice { return value }
fn flow_pair(first Choice, second Choice) Choice { assert first is int; return second }
fn flow_bool(value Choice) bool { return value is int }
fn flow_result(value Choice) !Choice { return value }
fn flow_absent_int() !int { return error("absent") }
fn flow_absent_bool() !bool { return error("absent") }
fn flow_absent_values() ![]int { return error("absent") }
struct ScalarBox { value int }
struct FlowState { mut: ready bool }
fn flow_next(mut state FlowState) !bool { if state.ready { return error("absent") }; state.ready = true; return true }
'
	mut flow_sources := []string{}
	for flow in [
		'mut inner := Choice(0); if local.code == 1 { inner = Choice(&local) }; inner',
		'mut inner := Choice(0); match local.code { 1 { inner = Choice(&local) } else {} }; inner',
		'mut inner := Choice(0); for i in 0 .. 1 { inner = Choice(&local); assert i == 0 }; inner',
		'mut inner := Choice(0); for i := 0; i < 1; i++ { inner = Choice(&local) }; inner',
		'mut inner := Choice(0); if local.code == 1 { if local.code > 0 { inner = Choice(&local) } }; inner',
		'mut inner := Choice(0); mut next := Choice(0); for i in 0 .. 2 { inner = next; next = Choice(&local); assert i < 2 }; inner',
		'mut inner := Choice(0); for i in 0 .. 2 { if local.code == 1 { inner = Choice(&local); break }; inner = Choice(0); assert i < 2 }; inner',
		'mut inner := Choice(0); for i in 0 .. 2 { if local.code == 1 { inner = Choice(&local); continue }; inner = Choice(0); assert i < 2 }; inner',
		'mut inner := Choice(0); for i in 0 .. 2 { match local.code { 1 { inner = Choice(&local); break } else {} }; inner = Choice(0); assert i < 2 }; inner',
		'mut inner := Choice(0); outer: for i in 0 .. 2 { for j in 0 .. 2 { if local.code == 1 { inner = Choice(&local); break outer }; inner = Choice(0); assert j < 2 }; inner = Choice(0); assert i < 2 }; inner',
		'mut inner := Choice(0); outer: for i in 0 .. 2 { for j in 0 .. 1 { if local.code == 1 { inner = Choice(&local); continue outer }; inner = Choice(0); assert j == 0 }; inner = Choice(0); assert i < 2 }; inner',
		'mut inner := Choice(0); for i := 0; i < 2; i++ { if local.code == 1 { inner = Choice(&local); continue }; inner = Choice(0) }; inner',
	] {
		source := flow_base.replace(' value := maybe(false, &local)', ' value := maybe(false, &local) or { ${flow} }')
		flow_sources << source
		mixed_sources << source
	}
	for control in ['break', 'continue'] {
		for evaluation in [
			'Choice(maybe(false, &local) or { inner = Choice(&local); ${control} })',
			'flow_passthrough(maybe(false, &local) or { inner = Choice(&local); ${control} })',
			'flow_pair(maybe(false, &local) or { inner = Choice(&local); ${control} }, maybe(false, &local) or { inner = Choice(0); Choice(0) })',
		] {
			flow := 'mut inner := Choice(0); for i in 0 .. 2 { temporary := ${evaluation}; assert temporary is int; inner = Choice(0); assert i < 2 }; inner'
			source := flow_base.replace(' value := maybe(false, &local)', ' value := maybe(false, &local) or { ${flow} }')
			flow_sources << source
			mixed_sources << source
		}
	}
	for flow in [
		'mut inner := Choice(0); for i in 0 .. 2 { temporary := flow_passthrough(Choice(maybe(false, &local) or { inner = Choice(&local); break })); assert temporary is int; inner = Choice(0); assert i < 2 }; inner',
		'mut inner := Choice(0); for i in 0 .. 2 { if flow_bool(maybe(false, &local) or { inner = Choice(&local); break }) { inner = Choice(0) } else { inner = Choice(0) }; assert i < 2 }; inner',
		'mut inner := Choice(0); for i in 0 .. 2 { temporary := flow_result(maybe(false, &local) or { inner = Choice(&local); continue }) or { inner = Choice(0); Choice(0) }; assert temporary is int; inner = Choice(0); assert i < 2 }; inner',
		'mut inner := Choice(0); for i in 0 .. 2 { temporary := 1 + (flow_absent_int() or { inner = Choice(&local); break }); assert temporary > 0; inner = Choice(0); assert i < 2 }; inner',
		'mut inner := Choice(0); for i in 0 .. 2 { gate := local.code == 1; if gate && (flow_absent_bool() or { inner = Choice(&local); break }) {}; inner = Choice(0); assert i < 2 }; inner',
		'mut inner := Choice(&local); gate := local.code != 1; if gate && (if local.code == 1 { inner = Choice(0); true } else { inner = Choice(0); false }) {}; inner',
		'mut inner := Choice(&local); gate := local.code == 1; if gate || (if local.code == 1 { inner = Choice(0); true } else { inner = Choice(0); false }) {}; inner',
		'mut inner := Choice(0); for outer_i in 0 .. 2 { for item in (flow_absent_values() or { inner = Choice(&local); break }) { assert item >= 0 }; inner = Choice(0); assert outer_i < 2 }; inner',
		'mut inner := Choice(0); for outer_i in 0 .. 2 { for item in (flow_absent_values() or { inner = Choice(&local); continue }) { assert item >= 0 }; inner = Choice(0); assert outer_i < 2 }; inner',
		'mut inner := Choice(0); for i in 0 .. 2 { temporary := [flow_absent_int() or { inner = Choice(&local); break }]; assert temporary.len == 1; inner = Choice(0); assert i < 2 }; inner',
		'mut inner := Choice(0); for i in 0 .. 2 { temporary := ScalarBox{value: (flow_absent_int() or { inner = Choice(&local); break })}; assert temporary.value == 0; inner = Choice(0); assert i < 2 }; inner',
		'mut inner := Choice(0); for i in 0 .. 2 { temporary := {"key": (flow_absent_int() or { inner = Choice(&local); break })}; assert temporary.len == 1; inner = Choice(0); assert i < 2 }; inner',
		'mut inner := Choice(0); for i in 0 .. 2 { temporary := "value:\${flow_absent_int() or { inner = Choice(&local); break }}"; assert temporary.len > 0; inner = Choice(0); assert i < 2 }; inner',
		'mut inner := Choice(0); { outer: for outer_i in 0 .. 2 { for (flow_absent_bool() or { inner = Choice(&local); break outer }) { inner = Choice(0) }; inner = Choice(0); assert outer_i < 2 } }; inner',
		'mut inner := Choice(0); { outer: for outer_i in 0 .. 2 { mut state := FlowState{}; mut next := Choice(0); for (flow_next(mut state) or { inner = next; break outer }) { next = Choice(&local) }; inner = Choice(0); assert outer_i < 2 } }; inner',
	] {
		source := flow_base.replace(' value := maybe(false, &local)', ' value := maybe(false, &local) or { ${flow} }')
		flow_sources << source
		mixed_sources << source
	}
	flow_controls := flow_sources.map(it.replace(' local = Item{code: 3}\n', ''))
	distinct_loan := 'struct Item implements Drop { code int }
fn (mut item Item) drop() {}
type Choice = int | &Item
fn maybe(owned bool, item &Item) !Choice { if owned { return Choice(&Item{code: 4}) }; return Choice(item) }
fn main() {
 mut left := Item{code: 1}
 mut right := Item{code: 2}
 value := maybe(false, &left) or { FALLBACK }
 alias := Choice(value)
 MUTATE
 assert alias is &Item
}'
	mut distinct_sources := []string{}
	for fallback in ['Choice(&right)', 'inner := Choice(&right); inner'] {
		for root in ['left', 'right'] {
			distinct_sources << distinct_loan.replace('FALLBACK', fallback).replace('MUTATE', '${root} = Item{code: 3}')
		}
	}
	loan_sources := [...mixed_sources, ...distinct_sources]
	loan_rejections := [
		...[]ProgramRejection{len: mixed_sources.len, init: ProgramRejection{12, 'borrowed by `alias`'}},
		...[]ProgramRejection{len: distinct_sources.len, init: ProgramRejection{10, 'borrowed by `alias`'}},
	]
	for source, expected in unsupported {
		rejected_sources << source
		rejections << ProgramRejection{0, expected}
	}
	moved_source := 'struct Item implements Drop { code int }
fn (mut item Item) drop() {}
type Choice = int | &Item
struct Holder { mut: value Choice }
fn main() {
 mut source := Holder{value: Choice(&Item{code: 1})}
 mut destination := Holder{value: Choice(0)}
 pointer := source.value as &Item
 source.value = Choice(pointer)
 destination.value = source.value
 assert (destination.value as &Item).code == 1
 assert (source.value as &Item).code == 1
}'
	mixed_moves := mixed_sources.map(it.replace('mut local :=', 'local :=').replace(' local = Item{code: 3}\n', '').replace(' assert alias is &Item', ' assert alias is &Item\n assert (value as &Item).code == 1'))
	mixed_move_rejections := []ProgramRejection{len: mixed_moves.len, init: ProgramRejection{13, 'use of moved value: `value`'}}
	storage_move := 'struct Item implements Drop { code int }
fn (mut item Item) drop() {}
type Choice = int | &Item
struct Holder { value Choice }
fn maybe(owned bool, item &Item) Choice {
 if owned { return Choice(&Item{code: 2}) }
 return Choice(item)
}
fn main() {
 local := Item{code: 1}
 source := SOURCE_INIT
 alias := Choice(SOURCE_SLOT)
 assert (alias as &Item).code == 2
 assert (SOURCE_SLOT as &Item).code == 2
}'
	mut move_sources := [moved_source]
	mut move_controls := [moved_source.replace(' assert (source.value as &Item).code == 1\n', '')]
	mut move_rejections := [ProgramRejection{12, 'use of moved value: `source.value`'}]
	for slot, initializer in {
		'source.value': 'Holder{value: Choice(maybe(true, &local))}'
		'source[0]':    '[Choice(maybe(true, &local))]'
	} {
		source := storage_move.replace('SOURCE_INIT', initializer).replace('SOURCE_SLOT', slot)
		move_sources << source
		move_controls << source.replace(' assert (${slot} as &Item).code == 2\n', '')
		move_rejections << ProgramRejection{14, 'use of moved value: `${slot}`'}
	}
	for prealloc in [false, true] {
		// The reassigned-field case originally ran only without -prealloc.
		first := if prealloc { 1 } else { 0 }
		for mode in ['-autofree', '-ownership'] {
			// Both kinds of accepted ownership cases run with the same flags.
			mut accepted := flow_controls.clone()
			if mode == '-ownership' {
				accepted << move_controls[first..]
			}
			controls := write_module_programs(os.join_path(dir, 'controls_${mode}_${prealloc}'),
				accepted)!
			mut command := [compiler, '-no-closures', '-gc', 'none', mode]
			if prealloc { command << '-prealloc' }
			control := os.exec([...command, 'run', controls])
			assert control.exit_code == 0, '${mode}, prealloc=${prealloc}: ${control.output}'
			// Keep each rejected program in its own module and check its diagnostic by file.
			mut sources := loan_sources.clone()
			mut expected := loan_rejections.clone()
			if !prealloc {
				sources << rejected_sources
				expected << rejections
			}
			if mode == '-ownership' {
				sources << mixed_moves
				expected << mixed_move_rejections
				sources << move_sources[first..]
				expected << move_rejections[first..]
			}
			checks := write_module_programs(os.join_path(dir, 'checks_${mode}_${prealloc}'), sources)!
			mut args := [compiler, '-no-closures', '-gc', 'none', '-message-limit', '100000', mode]
			if prealloc { args << '-prealloc' }
			assert_programs_rejected(os.exec([...args, '-check', checks]), expected)
		}
	}
}

// write_module_programs writes every program as module `case_<index>` under `root`, its `main`
// renamed to `exercise`, and a main.v that calls the cases in order. It returns main.v.
fn write_module_programs(root string, sources []string) !string {
	os.rmdir_all(root) or {}
	mut imports := []string{cap: sources.len}
	mut calls := []string{cap: sources.len}
	for i, source in sources {
		name := 'case_${i}'
		assert source.contains('\nfn main() {'), source
		os.mkdir_all(os.join_path(root, name))!
		os.write_file(os.join_path(root, name, '${name}.v'), 'module ${name}\n' +
			source.replace_once('\nfn main() {', '\npub fn exercise() {'))!
		imports << 'import ${name}'
		calls << '\t${name}.exercise()'
	}
	main_path := os.join_path(root, 'main.v')
	os.write_file(main_path, '${imports.join('\n')}\n\nfn main() {\n${calls.join('\n')}\n}\n')!
	return main_path
}

struct ProgramRejection {
	line     int // 1-based line of the program; 0 accepts any line
	expected string
}

// assert_programs_rejected checks that a build of write_module_programs reports each program's
// rejection in that program's file.
fn assert_programs_rejected(result os.Result, rejections []ProgramRejection) {
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines().filter(it.contains(': error: '))
	for i, rejection in rejections {
		// The module clause moves every program line down by one.
		location := if rejection.line > 0 {
			'case_${i}.v:${rejection.line + 1}:'
		} else {
			'case_${i}.v:'
		}
		assert diagnostics.any(it.contains(location) && it.contains(rejection.expected)), 'case ${i}: expected `${rejection.expected}` at ${location}\n${result.output}'
	}
}
