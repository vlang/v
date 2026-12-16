// vnativebench metrics collects platform counters and turns the output of the
// measurement tools into a common Measurement type.
module vnativebench

import os
import strconv

// MetricKind names the metric a Measurement carries.
pub enum MetricKind {
	time
	instructions
	cache_misses
	branch_misses
	ipc
	code_size
	regalloc
}

// Measurement is one metric value, the unit it is expressed in, where it came
// from, and whether a simulator produced it instead of real hardware counters.
pub struct Measurement {
pub:
	kind      MetricKind
	value     f64
	unit      string
	source    string
	simulated bool
}

// ToolAvailability records which external measurement tools were found on PATH.
pub struct ToolAvailability {
pub:
	valgrind bool
	perf     bool
	size     bool
	objdump  bool
	bloaty   bool
	llvm_mca bool
}

// detect_tool_availability looks up every supported tool on PATH. A missing
// tool is simply `false`; it never panics.
pub fn detect_tool_availability() ToolAvailability {
	return ToolAvailability{
		valgrind: executable_exists('valgrind')
		perf:     executable_exists('perf')
		size:     executable_exists('size')
		objdump:  executable_exists('objdump')
		bloaty:   executable_exists('bloaty')
		llvm_mca: executable_exists('llvm-mca')
	}
}

fn executable_exists(name string) bool {
	os.find_abs_path_of_executable(name) or { return false }
	return true
}

// parse_size_output parses GNU/LLVM `size` output (`text data bss dec hex
// filename` rows) into one code_size Measurement per row, using the text bytes
// and a `size:<filename>` source. Apple size reports __TEXT without a filename.
pub fn parse_size_output(text string) []Measurement {
	mut out := []Measurement{}
	mut apple := false
	for line in text.split_into_lines() {
		tokens := line.fields()
		if tokens.len > 0 && tokens[0] == '__TEXT' {
			apple = true
			continue
		}
		if tokens.len < 6 {
			continue
		}
		if value := parse_metric_number(tokens[0]) {
			filename := if apple { '__TEXT' } else { tokens[5..].join(' ') }
			out << code_size_measurement(value, 'size:${filename}')
		}
	}
	return out
}

// parse_objdump_sections parses `objdump -h` output. Only executable code
// sections are kept (.text, .text.*, .init, .fini, __text), each with an
// `objdump:<section>` source, followed by one `objdump:total` Measurement.
pub fn parse_objdump_sections(text string) []Measurement {
	mut out := []Measurement{}
	mut total := f64(0)
	for line in text.split_into_lines() {
		tokens := line.fields()
		if tokens.len < 3 || !is_all_digits(tokens[0]) || !is_code_section(tokens[1]) {
			continue
		}
		if size := parse_hex_number(tokens[2]) {
			total += size
			out << code_size_measurement(size, 'objdump:${tokens[1]}')
		}
	}
	if out.len > 0 {
		out << code_size_measurement(total, 'objdump:total')
	}
	return out
}

// parse_perf_stat_csv parses `perf stat -x,` lines. The event name is located
// wherever it appears in the comma separated fields, so both `value,,event,...`
// and `value,event,...` layouts are accepted. It maps cycles, instructions,
// cache-misses and branch-misses, and derives ipc from instructions/cycles
// when both are positive (`perf:derived`).
pub fn parse_perf_stat_csv(text string) []Measurement {
	mut out := []Measurement{}
	mut cycles := f64(0)
	mut instructions := f64(0)
	for line in text.split_into_lines() {
		tokens := line.split(',')
		if tokens.len < 2 {
			continue
		}
		if value := parse_metric_number(tokens[0]) {
			mut event := ''
			for token in tokens {
				event = perf_event_name(token.trim_space())
				if event != '' {
					break
				}
			}
			if event == '' {
				continue
			}
			out << Measurement{
				kind:      perf_metric_kind(event)
				value:     value
				unit:      perf_unit(event)
				source:    'perf:${event}'
				simulated: false
			}
			if event == 'cycles' {
				cycles = value
			}
			if event == 'instructions' {
				instructions = value
			}
		}
	}
	if cycles > 0 && instructions > 0 {
		out << Measurement{
			kind:      MetricKind.ipc
			value:     instructions / cycles
			unit:      'ipc'
			source:    'perf:derived'
			simulated: false
		}
	}
	return out
}

// parse_cachegrind_summary parses the cachegrind summary block, with or without
// the `==pid==` prefix. It emits instructions (I refs), cache_misses for D1
// misses and a separate cache_misses for LL misses, and branch_misses
// (Mispredicts). Every value is simulated and sourced from `cachegrind`.
pub fn parse_cachegrind_summary(text string) []Measurement {
	mut out := []Measurement{}
	mut values := map[string]f64{}
	for line in text.split_into_lines() {
		summary := strip_valgrind_prefix(line)
		colon := summary.index(':') or { continue }
		label := normalize_label(summary[..colon])
		// Cachegrind appends read/write or conditional/indirect subtotals in parentheses.
		value := parse_metric_number(summary[colon + 1..].all_before('(')) or { continue }
		values[label] = value
	}
	if 'I refs' in values {
		out << simulated_measurement(MetricKind.instructions, values['I refs'], 'cachegrind')
	}
	if 'D1 misses' in values {
		out << simulated_measurement(MetricKind.cache_misses, values['D1 misses'], 'cachegrind')
	}
	if 'LL misses' in values {
		out << simulated_measurement(MetricKind.cache_misses, values['LL misses'], 'cachegrind')
	}
	if 'Mispredicts' in values {
		out << simulated_measurement(MetricKind.branch_misses, values['Mispredicts'], 'cachegrind')
	}
	return out
}

// parse_callgrind_summary parses the `PROGRAM TOTALS` line of
// callgrind_annotate output into an instructions Measurement, simulated and
// sourced from `callgrind`.
pub fn parse_callgrind_summary(text string) []Measurement {
	for line in text.split_into_lines() {
		if !line.contains('PROGRAM TOTALS') {
			continue
		}
		for token in line.fields() {
			if value := parse_metric_number(token) {
				return [simulated_measurement(MetricKind.instructions, value, 'callgrind')]
			}
		}
	}
	return []Measurement{}
}

fn code_size_measurement(value f64, source string) Measurement {
	return Measurement{
		kind:      MetricKind.code_size
		value:     value
		unit:      'bytes'
		source:    source
		simulated: false
	}
}

fn simulated_measurement(kind MetricKind, value f64, source string) Measurement {
	return Measurement{
		kind:      kind
		value:     value
		unit:      'count'
		source:    source
		simulated: true
	}
}

// parse_metric_number parses a decimal number, tolerating thousands separators
// (commas), spaces and underscores. Anything else yields none.
fn parse_metric_number(s string) ?f64 {
	cleaned := s.trim_space().replace(',', '').replace(' ', '').replace('_', '')
	if cleaned == '' {
		return none
	}
	value := strconv.atof64(cleaned) or { return none }
	return value
}

// parse_hex_number parses a hexadecimal byte count into f64. Accumulating in
// f64 cannot overflow, so garbage input can never panic.
fn parse_hex_number(s string) ?f64 {
	mut hex := s.trim_space()
	if hex.starts_with('0x') || hex.starts_with('0X') {
		hex = hex[2..]
	}
	if hex == '' {
		return none
	}
	mut value := f64(0)
	for c in hex {
		mut digit := 0
		if c >= `0` && c <= `9` {
			digit = int(c - `0`)
		} else if c >= `a` && c <= `f` {
			digit = int(c - `a`) + 10
		} else if c >= `A` && c <= `F` {
			digit = int(c - `A`) + 10
		} else {
			return none
		}
		value = value * 16 + f64(digit)
	}
	return value
}

fn is_all_digits(s string) bool {
	if s == '' {
		return false
	}
	for c in s {
		if c < `0` || c > `9` {
			return false
		}
	}
	return true
}

fn is_code_section(name string) bool {
	return name == '.text' || name.starts_with('.text.') || name == '.init' || name == '.fini'
		|| name == '__text'
}

fn perf_event_name(token string) string {
	for name in ['cycles', 'instructions', 'cache-misses', 'branch-misses'] {
		if token == name || token.starts_with(name + ':') {
			return name
		}
	}
	return ''
}

fn perf_metric_kind(event string) MetricKind {
	if event == 'cycles' {
		return MetricKind.time
	}
	if event == 'instructions' {
		return MetricKind.instructions
	}
	if event == 'cache-misses' {
		return MetricKind.cache_misses
	}
	return MetricKind.branch_misses
}

fn perf_unit(event string) string {
	if event == 'cycles' {
		return 'cycles'
	}
	return 'count'
}

fn strip_valgrind_prefix(line string) string {
	s := line.trim_space()
	if s.starts_with('==') {
		rest := s[2..]
		if i := rest.index('==') {
			return rest[i + 2..].trim_space()
		}
	}
	return s
}

fn normalize_label(s string) string {
	return s.fields().join(' ')
}
