module math

// arange returns values in [start, stop) with step `step`.
pub fn arange(start f64, stop f64, step f64) []f64 {
	if step == 0 {
		return []f64{}
	}
	mut out := []f64{}
	if step > 0 {
		if start >= stop {
			return out
		}
		mut v := start
		for v < stop {
			out << v
			next := v + step
			// A step smaller than the f64 spacing at `v` rounds back to `v`,
			// so `v < stop` would stay true forever. Stop instead of running
			// until OOM on a finite range.
			if next == v {
				break
			}
			v = next
		}
	} else {
		if start <= stop {
			return out
		}
		mut v := start
		for v > stop {
			out << v
			next := v + step
			if next == v {
				break
			}
			v = next
		}
	}
	return out
}
