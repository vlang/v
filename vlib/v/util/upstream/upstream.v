module upstream

// target_is_older reports whether moving a checkout to `target` would take it
// backwards. An ancestor target is by definition behind HEAD, and an older
// commit time catches a rewritten branch that is no longer an ancestor. An
// unknown time (0) is never treated as a downgrade on its own.
pub fn target_is_older(current_ts i64, target_ts i64, target_is_ancestor bool) bool {
	return target_is_ancestor || (target_ts > 0 && current_ts > 0 && target_ts < current_ts)
}
