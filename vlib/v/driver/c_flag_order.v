module driver

import os

// A macro definition (`-Dname`, `-Uname`) among the flags of a C compilation.
struct CMacroFlag {
	name     string
	position int
	text     string
}

// Flags whose operand is the next one, other than those of c_flag_consumes_next_operand.
const c_flags_with_other_operands = ['-Xclang', '-Xpreprocessor', '-Xassembler', '-mllvm', '-x',
	'--param', '-T', '-u', '-z', '-b', '-specs', '--config']

fn compare_c_macro_flags(a &CMacroFlag, b &CMacroFlag) int {
	if a.name == b.name {
		// The definitions of one macro keep their order.
		return a.position - b.position
	}
	return if a.name < b.name { -1 } else { 1 }
}

// canonical_c_object_flags returns `flags`, with which the C of a V module is compiled, in an
// order that does not depend on the one in which the program imports its modules: each adds the
// flags of its `#flag` directives. Programs that import the same modules in another order then
// share the objects of all modules. Macro definitions come first, by name. Directories of headers
// within `vroot` that are next to each other are sorted, unless two of them have an entry of one
// name: their order tells which of two headers is included then. All other flags stay in place,
// and so do the directories of other installations, which can have headers of any name.
fn canonical_c_object_flags(flags []string, vroot string) []string {
	if flags.any(it.starts_with('-Wp,') || it.starts_with('@')) {
		// Such a flag can define macros too, or stand for any other flags.
		return flags.clone()
	}
	root := os.real_path(vroot) + os.path_separator
	mut macros := []CMacroFlag{}
	mut dirs := []string{}
	mut slots := []int{} // of `dirs` in `rest`
	mut rest := []string{cap: flags.len}
	mut i := 0
	for i < flags.len {
		flag := flags[i]
		has_operand := i + 1 < flags.len
			&& (c_flag_consumes_next_operand(flag) || flag in c_flags_with_other_operands)
		text := if has_operand && flag in ['-D', '-U', '-I'] { flag + flags[i + 1] } else { flag }
		i += if has_operand { 2 } else { 1 }
		if text.len > 2 && (text.starts_with('-D') || text.starts_with('-U')) {
			macros << CMacroFlag{
				name:     text[2..].all_before('=').all_before('(')
				position: macros.len
				text:     text
			}
		} else if text.len > 2 && text.starts_with('-I') {
			dir := text[2..]
			if !dir.starts_with(root) {
				rest << text
			} else if dir !in dirs {
				dirs << dir
				slots << rest.len
				rest << text
			}
		} else {
			rest << flag
			if has_operand {
				rest << flags[i - 1]
			}
		}
	}
	mut moved := []string{}
	mut sorted_groups := [][]string{}
	mut start := 0
	for start < slots.len {
		mut end := start + 1
		for end < slots.len && slots[end] == slots[end - 1] + 1 {
			end++
		}
		group := dirs[start..end].clone()
		mut sorted := group.clone()
		sorted.sort()
		if sorted != group {
			moved << group
		}
		sorted_groups << sorted
		start = end
	}
	if moved.len > 0 && c_include_dirs_share_names(moved) {
		return flags.clone()
	}
	mut slot := 0
	for group in sorted_groups {
		for dir in group {
			rest[slots[slot]] = '-I' + dir
			slot++
		}
	}
	macros.sort_with_compare(compare_c_macro_flags)
	mut result := []string{cap: macros.len + rest.len}
	for macro in macros {
		result << macro.text
	}
	result << rest
	return result
}

// c_include_dirs_share_names reports whether two of the folders `dirs` have an entry of one name,
// also on a file system that ignores the case of names.
fn c_include_dirs_share_names(dirs []string) bool {
	mut seen := map[string]bool{}
	for dir in dirs {
		for entry in os.ls(dir) or { continue } {
			name := entry.to_lower()
			if seen[name] {
				return true
			}
			seen[name] = true
		}
	}
	return false
}
