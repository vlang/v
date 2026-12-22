// Read the five columns emitted by the C backend without running the profiled program.
module main

import math
import os
import strconv

const usage = $embed_file('../../vlib/v/help/other/profile.txt').to_string()

struct Sample {
	calls    i64
	total_us f64
	self_us  f64
	avg_ns   i64
}

struct Row {
	name   string
	before Sample
	after  Sample
	volume f64
	cost   f64
	rank   f64
}

struct View {
mut:
	sort_by string = 'self'
	filter  string
	limit   int = 20
}

// Keep the report's microsecond resolution through subtraction and ranking.
// In milliseconds, 0.4 - 0.3 and 0.2 - 0.1 need not compare equal.
fn microseconds(field string) !f64 {
	if !field.ends_with('ms') {
		return error('expected milliseconds')
	}
	value := field.trim_string_right('ms')
	whole, fraction := value.split_once('.') or { return error('expected decimal milliseconds') }
	if !whole.is_int() || fraction.len != 3 || !fraction.bytes().all(it.is_digit()) {
		return error('invalid milliseconds')
	}
	return f64(strconv.atoi64(whole + fraction)!)
}

fn parse_sample(fields []string) !Sample {
	if fields.len != 5 || !fields[0].is_int() || !fields[3].ends_with('ns')
		|| !fields[3].trim_string_right('ns').is_int() {
		return error('expected calls, total ms, self ms, average ns and function name')
	}
	calls := strconv.atoi64(fields[0])!
	if calls <= 0 {
		return error('expected a positive call count')
	}
	return Sample{
		calls:    calls
		total_us: microseconds(fields[1])!
		self_us:  microseconds(fields[2])!
		avg_ns:   strconv.atoi64(fields[3].trim_string_right('ns'))!
	}
}

fn read_report(path string) !map[string]Sample {
	lines := os.read_lines(path)!
	mut report := map[string]Sample{}
	for i, line in lines {
		fields := line.split_by_space()
		if fields.len == 0 {
			continue
		}
		sample := parse_sample(fields) or { return error('${path}:${i + 1}: ${err}') }
		name := fields[4]
		if name.bytes().any(it < 32 || it == 127) {
			return error('${path}:${i + 1}: invalid function name')
		}
		if name in report {
			return error('${path}:${i + 1}: duplicate function name: ${name}')
		}
		report[name] = sample
	}
	if report.len == 0 {
		return error('${path}: empty profile')
	}
	return report
}

fn compare_samples(name string, before Sample, after Sample) Row {
	mut volume := 0.0
	mut cost := 0.0
	if before.calls > 0 && after.calls > 0 {
		// The reported average is inclusive. Compute both exclusive rates from
		// self time instead. Midpoints make swapping the two runs negate both terms.
		a := before.self_us / f64(before.calls)
		b := after.self_us / f64(after.calls)
		volume = f64(after.calls - before.calls) * (a + b) / 2
		cost = (b - a) * (f64(after.calls) + f64(before.calls)) / 2
	}
	return Row{
		name:   name
		before: before
		after:  after
		volume: volume
		cost:   cost
	}
}

fn load_rows(path string, base string) ![]Row {
	current := read_report(path)!
	previous := if base != '' { read_report(base)! } else { map[string]Sample{} }
	mut rows := []Row{}
	for name, sample in current {
		rows << compare_samples(name, previous[name], sample)
	}
	for name, sample in previous {
		if name !in current {
			rows << compare_samples(name, sample, Sample{})
		}
	}
	return rows
}

fn (mut view View) set(key string, value string, diff bool) ! {
	match key {
		'sort' {
			keys := if diff {
				['self', 'calls', 'volume', 'cost']
			} else {
				['self', 'calls', 'total', 'avg']
			}
			if value !in keys {
				return error('sort by ${keys.join(', ')}')
			}
			view.sort_by = value
		}
		'filter' { view.filter = value }
		'limit' {
			if !value.is_int() || value.starts_with('-') {
				return error('limit must be a nonnegative integer')
			}
			view.limit = strconv.atoi(value)!
		}
		else { return error('unknown option: ${key}') }
	}
}

fn (view View) show(rows []Row, diff bool) {
	mut matches := []Row{}
	for row in rows {
		if !row.name.contains(view.filter) {
			continue
		}
		value := match view.sort_by {
			'calls' { f64(row.after.calls - row.before.calls) }
			'total' { row.after.total_us }
			'avg' { f64(row.after.avg_ns) }
			'volume' { row.volume }
			'cost' { row.cost }
			else { row.after.self_us - row.before.self_us }
		}
		matches << Row{
			...row
			rank: if view.sort_by in ['cost', 'volume'] && (row.before.calls == 0 || row.after.calls == 0) {
				-1.0 // Missing rates sort after measured zeroes.
			} else if diff {
				math.abs(value)
			} else {
				value
			}
		}
	}
	matches.sort_with_compare(fn (a &Row, b &Row) int {
		if a.rank != b.rank {
			return if a.rank > b.rank { -1 } else { 1 }
		}
		return compare_strings(a.name, b.name)
	})
	if diff {
		println('    dCalls     Base ms     Self ms    dSelf ms   Volume ms     Cost ms  Function')
	} else {
		println('       Calls     Total ms      Self ms       Avg ns  Function')
	}
	for i, row in matches {
		if view.limit > 0 && i >= view.limit {
			break
		}
		a := row.before
		b := row.after
		if !diff {
			println('${b.calls:12} ${b.total_us / 1000:12.3f} ${b.self_us / 1000:12.3f} ${b.avg_ns:12}  ${row.name}')
			continue
		}
		mut split := '${row.volume / 1000:11.3f} ${row.cost / 1000:11.3f}'
		if a.calls == 0 || b.calls == 0 {
			status := if a.calls == 0 { 'new' } else { 'gone' }
			split = '${status:11} ${'-':11}'
		}
		println('${b.calls - a.calls:10} ${a.self_us / 1000:11.3f} ${b.self_us / 1000:11.3f} ${(b.self_us - a.self_us) / 1000:11.3f} ${split}  ${row.name}')
	}
}

fn (mut view View) shell(rows []Row, diff bool) {
	terminal := os.is_atty(0) > 0
	if terminal {
		println('Commands: sort KEY, filter [TEXT], limit N, help, quit')
	}
	prompt := if terminal { 'profile> ' } else { '' }
	for {
		input := os.input_opt(prompt) or { break }
		line := input.trim_space()
		match line {
			'quit' { break }
			'help' { print(usage) }
			'' { continue }
			else {
				parts := line.split_n(' ', 2)
				view.set(parts[0], (parts[1] or { '' }).trim_space(), diff) or {
					eprintln(err)
					continue
				}
				view.show(rows, diff)
			}
		}
	}
}

fn run(args []string) ! {
	mut view := View{}
	mut path := ''
	mut base := ''
	mut interactive := false
	mut sort := 'self'
	for i := 0; i < args.len; i++ {
		arg := args[i]
		match arg {
			'-h', '--help' {
				print(usage)
				return
			}
			'-i', '--interactive' { interactive = true }
			'--sort', '--filter', '--limit', '--base' {
				i++
				value := args[i] or { return error('missing value for ${arg}') }
				if value == '' && arg != '--filter' {
					return error('missing value for ${arg}')
				}
				match arg {
					'--base' { base = value }
					'--sort' { sort = value }
					else { view.set(arg[2..], value, false)! }
				}
			}
			else {
				if arg.starts_with('-') || path != '' {
					return error('unexpected argument: ${arg}')
				}
				path = arg
			}
		}
	}
	if path == '' {
		return error('expected a report path; see v help profile')
	}
	diff := base != ''
	view.set('sort', sort, diff)!
	rows := load_rows(path, base)!
	view.show(rows, diff)
	if interactive {
		view.shell(rows, diff)
	}
}

fn main() {
	run(os.args[1..]) or {
		eprintln('v profile: ${err}')
		exit(1)
	}
}
