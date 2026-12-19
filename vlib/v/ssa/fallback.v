module ssa

// Fallback records one optimizer pass declining to optimize something. The
// entries are notes only: they never change what a pass does. They are
// collected on the module and printed by the driver behind -stats or -v.
pub struct Fallback {
pub:
	pass    string
	reason  string
	fn_name string
	file    string
	line    int
}

// str returns the printable form of a fallback entry, for example
// `mem2reg f (a.v:12): alloca backed by pointer/array/struct`.
pub fn (f Fallback) str() string {
	mut s := '${f.pass} ${f.fn_name}'.trim_space()
	if f.file != '' || f.line > 0 {
		s += ' (${f.file}:${f.line})'
	}
	return '${s}: ${f.reason}'
}

// FallbackLog collects the fallbacks of one optimization run.
pub struct FallbackLog {
pub mut:
	entries []Fallback
}

// record appends one fallback note. pass names the optimizer pass, reason the
// short explanation of why it bailed out, and fn_name the SSA function it was
// working on. file and line are optional source location hints (0/'' when the
// SSA instruction carries no usable position).
pub fn (mut l FallbackLog) record(pass string, reason string, fn_name string, file string, line int) {
	l.entries << Fallback{
		pass:    pass
		reason:  reason
		fn_name: fn_name
		file:    file
		line:    line
	}
}

// summary counts the recorded fallbacks per pass.
pub fn (l &FallbackLog) summary() map[string]int {
	mut counts := map[string]int{}
	for entry in l.entries {
		counts[entry.pass]++
	}
	return counts
}
