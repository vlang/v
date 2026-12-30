module optimize

import os
import strconv
import v.gen.c.naming
import v.ssa

// PgoData carries profile counts parsed from a `-profile` report.
// Names are the V `module__fn` spellings the report writes; `calls` and
// `self_ns` are keyed by those names.
pub struct PgoData {
pub mut:
	calls     map[string]u64
	self_ns   map[string]f64
	max_calls u64
}

// parse_pgo_report parses a `-profile` report file. Rows are the V profile
// columns: calls, total ms, self ms, avg ns, then the function name. Blank,
// comment, and malformed rows are skipped; a missing file is an error.
pub fn parse_pgo_report(path string) !PgoData {
	text := os.read_file(path)!
	mut data := PgoData{
		calls:   {}
		self_ns: {}
	}
	for line in text.split_into_lines() {
		fields := line.split(' ').filter(it != '')
		if fields.len < 5 {
			continue
		}
		calls := strconv.parse_uint(fields[0], 10, 64) or { continue }
		self_ms := fields[2].f64()
		name := fields[4]
		if name.len == 0 {
			continue
		}
		data.calls[name] = calls
		data.self_ns[name] = self_ms * 1_000_000.0
		if calls > data.max_calls {
			data.max_calls = calls
		}
	}
	return data
}

// pgo_is_hot reports whether a function is among the hottest few call sites.
// It requires the data to have a meaningful maximum so that cold programs
// with tiny call counts stay on the ordinary budget.
fn pgo_is_hot(data &PgoData, name string, kind ssa.ProfileKind) bool {
	if data.max_calls < 100 {
		return false
	}
	// Match profile_v1_fn_name without guessing a module from a suffix.
	calls := data.calls[name] or {
		if name.contains('__') {
			return false
		}
		cname := match name {
			'free', 'panic' { 'v_' + name }
			else { naming.c_name(name) }
		}
		report_name := match kind {
			.main { 'main__' + cname }
			.builtin { 'builtin__' + cname }
			.imported { cname }
			.exact { return false }
		}
		data.calls[report_name]
	}
	return calls >= data.max_calls / 4
}
