module transform

// ownership_checker_compiled reports whether this compiler was built with the
// ownership checker (`-d ownership`). Without it every `tc.ownership_*` query is
// a stub that answers "no", so a lowering step whose only consumer is such a
// query can be skipped before it resolves the types the query would ignore.
@[inline]
fn ownership_checker_compiled() bool {
	$if ownership ? {
		return true
	}
	return false
}
