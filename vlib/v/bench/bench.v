module bench

import os
import runtime
import strings
import sync
import time

// Ordinary builds leave 64 MiB below the externally visible 10 GiB ceiling.
// Compiler-tree and self-host builds retain the larger 256 MiB sampling cushion.
const default_memory_limit_kb = i64(10176) * 1024
const self_host_memory_limit_kb = i64(9984) * 1024
const compiler_tree_memory_limit_kb = i64(9984) * 1024
const memory_monitor_interval = 10 * time.millisecond

// Step represents step data used by bench.
pub struct Step {
pub:
	name                   string
	time_us                i64
	ram_kb                 i64
	stage_peak_ram_kb      i64
	peak_ram_kb            i64
	allocation_count       u64
	allocated_bytes        u64
	measured_inside_parent bool
}

// PerfAlarm describes a compiler performance anomaly detected from stage timings or cache metrics.
pub struct PerfAlarm {
pub:
	code    string
	message string
}

// CacheRatio summarizes hit/miss efficiency for one compiler cache.
pub struct CacheRatio {
pub:
	name          string
	hits          i64
	misses        i64
	hit_ratio_pct f64
}

// StepPart describes one measured part of a pipeline step.
pub struct StepPart {
pub:
	name     string
	time_us  i64
	parallel bool
}

// Metric represents one structural compiler counter reported with a build.
pub struct Metric {
pub:
	name  string
	value i64
	unit  string
}

struct LimitMemory {
	kb     i64
	metric string
}

@[heap]
struct StageMemoryMonitor {
	mutex &sync.Mutex     = sync.new_mutex()
	wake  &sync.Semaphore = sync.new_semaphore()
mut:
	rss_peak_kb i64
	exiting     bool
}

struct StageMemoryMonitorExitEntry {
	state  &StageMemoryMonitor = unsafe { nil }
	worker thread
mut:
	active bool
}

struct StageMemoryMonitorExitRegistry {
mut:
	entries             []StageMemoryMonitorExitEntry
	callback_registered bool
}

// Bench represents bench data used by bench.
pub struct Bench {
mut:
	steps                   []Step
	metrics                 []Metric
	total_sw                time.StopWatch
	step_sw                 time.StopWatch
	last_allocation_count   u64
	last_allocated_bytes    u64
	memory_limit_kb         i64
	quiet                   bool
	stage_memory            &StageMemoryMonitor = unsafe { nil }
	memory_monitor_interval i64
	memory_monitor_thread   thread
	memory_monitor_started  bool
	show_instructions       bool
	last_instructions       u64
	timings_json            bool
}

// new creates a new value for bench.
pub fn new() Bench {
	allocations := current_allocation_stats()
	ram_kb := current_rss_kb()
	return Bench{
		total_sw:                time.new_stopwatch()
		step_sw:                 time.new_stopwatch()
		last_allocation_count:   allocations.allocation_count
		last_allocated_bytes:    allocations.allocated_bytes
		memory_limit_kb:         default_memory_limit_kb
		stage_memory:            &StageMemoryMonitor{
			mutex:       sync.new_mutex()
			wake:        sync.new_semaphore()
			rss_peak_kb: ram_kb
		}
		memory_monitor_interval: memory_monitor_interval
	}
}

// changes the compiler memory safety limit.
pub fn (mut b Bench) set_memory_limit(new_limit i64) {
	b.memory_limit_kb = new_limit
}

// disable_memory_limit disables the compiler memory safety limit.
pub fn (mut b Bench) disable_memory_limit() {
	b.set_memory_limit(0)
}

// use_self_host_memory_limit sets the safety limit for compiler self-host builds.
pub fn (mut b Bench) use_self_host_memory_limit() {
	b.set_memory_limit(self_host_memory_limit_kb)
}

// use_compiler_tree_memory_limit sets the safety limit for tests that compile
// the complete V3 compiler module without disabling the OOM guard.
pub fn (mut b Bench) use_compiler_tree_memory_limit() {
	b.set_memory_limit(compiler_tree_memory_limit_kb)
}

// set_quiet suppresses benchmark output while retaining timing and memory checks.
pub fn (mut b Bench) set_quiet() {
	b.quiet = true
}

// enable_instruction_counts adds the retired CPU instructions of every step
// (summed over all threads) to the report, where the platform exposes them.
pub fn (mut b Bench) enable_instruction_counts() {
	b.show_instructions = true
	b.last_instructions = current_instruction_count() or { 0 }
}

// enable_timings_json configures the benchmark to emit a structured JSON telemetry
// line instead of the human-readable ASCII summary table.
pub fn (mut b Bench) enable_timings_json() {
	b.timings_json = true
	b.quiet = true
}

// start_memory_monitor starts the compiler memory safety watchdog.
pub fn (mut b Bench) start_memory_monitor() {
	if b.memory_limit_kb > 0 || !b.quiet {
		b.memory_monitor_thread = spawn monitor_stage_memory(b.stage_memory, b.memory_limit_kb,
			b.memory_monitor_interval)
		b.memory_monitor_started = true
		register_stage_memory_monitor_exit(b.stage_memory, b.memory_monitor_thread) or {
			stop_stage_memory_monitor_thread(b.stage_memory, b.memory_monitor_thread)
			b.memory_monitor_started = false
			panic(err)
		}
	}
}

@[unsafe]
fn stage_memory_monitor_exit_registry() &StageMemoryMonitorExitRegistry {
	mut static registry := unsafe { &StageMemoryMonitorExitRegistry(nil) }
	if registry == unsafe { nil } {
		registry = &StageMemoryMonitorExitRegistry{}
	}
	return registry
}

fn register_stage_memory_monitor_exit(state &StageMemoryMonitor, worker thread) ! {
	mut registry := unsafe { stage_memory_monitor_exit_registry() }
	if !registry.callback_registered {
		at_exit(stop_stage_memory_monitors_at_exit)!
		registry.callback_registered = true
	}
	registry.entries << StageMemoryMonitorExitEntry{
		state:  state
		worker: worker
		active: true
	}
}

fn stop_stage_memory_monitors_at_exit() {
	mut registry := unsafe { stage_memory_monitor_exit_registry() }
	for i in 0 .. registry.entries.len {
		if !registry.entries[i].active {
			continue
		}
		registry.entries[i].active = false
		mut monitor := unsafe { &StageMemoryMonitor(voidptr(registry.entries[i].state)) }
		// The watchdog itself can terminate the process after reporting the memory
		// limit. It cannot join its own thread, and it will not touch this state again.
		if monitor.exiting {
			continue
		}
		stop_stage_memory_monitor_thread(registry.entries[i].state, registry.entries[i].worker)
	}
}

fn deactivate_stage_memory_monitor_exit(state &StageMemoryMonitor) {
	mut registry := unsafe { stage_memory_monitor_exit_registry() }
	for i in 0 .. registry.entries.len {
		if registry.entries[i].active && registry.entries[i].state == state {
			registry.entries[i].active = false
			return
		}
	}
}

fn stop_stage_memory_monitor_thread(state &StageMemoryMonitor, worker thread) {
	mut monitor := unsafe { &StageMemoryMonitor(voidptr(state)) }
	mut wake := unsafe { &sync.Semaphore(voidptr(monitor.wake)) }
	wake.post()
	worker.wait()
}

fn monitor_stage_memory(state &StageMemoryMonitor, limit_kb i64, interval i64) {
	mut wake := unsafe { &sync.Semaphore(voidptr(state.wake)) }
	for {
		if wake.timed_wait(interval) {
			return
		}
		mut monitor := unsafe { &StageMemoryMonitor(voidptr(state)) }
		monitor.mutex.lock()
		// Serialize the measurement itself with stage resets so a sample read
		// before a boundary cannot be published into the following stage.
		ram_kb := current_rss_kb()
		if ram_kb > monitor.rss_peak_kb {
			monitor.rss_peak_kb = ram_kb
		}
		monitor.mutex.unlock()
		if limit_kb > 0 {
			memory := current_limit_memory()
			message := memory_limit_error(memory.kb, limit_kb, 'during compilation', memory.metric)
			if message.len > 0 {
				monitor.mutex.lock()
				monitor.exiting = true
				monitor.mutex.unlock()
				eprintln(message)
				exit_memory_limit()
			}
		}
	}
}

// stop_memory_monitor stops and joins the sampler before its benchmark state is released.
pub fn (mut b Bench) stop_memory_monitor() {
	if !b.memory_monitor_started {
		return
	}
	deactivate_stage_memory_monitor_exit(b.stage_memory)
	stop_stage_memory_monitor_thread(b.stage_memory, b.memory_monitor_thread)
	b.memory_monitor_started = false
}

fn monitor_memory_limit(limit_kb i64) {
	for {
		time.sleep(memory_monitor_interval)
		memory := current_limit_memory()
		message := memory_limit_error(memory.kb, limit_kb, 'during compilation', memory.metric)
		if message.len > 0 {
			eprintln(message)
			exit_memory_limit()
		}
	}
}

fn (mut b Bench) finish_stage_memory(current_ram_kb i64) i64 {
	if isnil(b.stage_memory) {
		return current_ram_kb
	}
	mut monitor := unsafe { &StageMemoryMonitor(voidptr(b.stage_memory)) }
	monitor.mutex.lock()
	stage_peak_kb := if monitor.rss_peak_kb > current_ram_kb {
		monitor.rss_peak_kb
	} else {
		current_ram_kb
	}
	monitor.rss_peak_kb = current_ram_kb
	monitor.mutex.unlock()
	return stage_peak_kb
}

// step records a serial pipeline step.
pub fn (mut b Bench) step(name string) {
	b.step_parallel(name, false)
}

// current_step_time_us returns the elapsed wall time in the current pipeline step.
pub fn (b &Bench) current_step_time_us() i64 {
	return b.step_sw.elapsed().microseconds()
}

// step_measured records a pipeline step whose duration was accumulated
// externally, inside the wall time of the surrounding steps (used for work
// interleaved with another stage, e.g. the ownership checker inside check).
// It does not restart the step stopwatch, so the enclosing stages still
// account for their full wall time.
pub fn (mut b Bench) step_measured(name string, elapsed_us i64) {
	allocations := current_allocation_stats()
	b.report_step(name, false, elapsed_us, 0, 0, allocations.enabled, false, true, '')
}

// step_parallel records a pipeline step, appending "(parallel)" to its name
// when the step actually ran across threads.
pub fn (mut b Bench) step_parallel(name string, parallel bool) {
	elapsed_us := b.step_sw.elapsed().microseconds()
	allocations := current_allocation_stats()
	instructions := b.step_instructions()
	b.report_step(name, parallel, elapsed_us,
		allocations.allocation_count - b.last_allocation_count,
		allocations.allocated_bytes - b.last_allocated_bytes, allocations.enabled, true, false,
		instructions)
	b.finish_step_report()
}

// step_parts records measured parts that together make up the current pipeline step.
pub fn (mut b Bench) step_parts(parts []StepPart) {
	if parts.len == 0 {
		return
	}
	allocations := current_allocation_stats()
	// Instructions are counted per process, so they cannot be split between the
	// parts; the whole group's count is shown on its last part.
	instructions := b.step_instructions()
	total_allocation_count := allocations.allocation_count - b.last_allocation_count
	total_allocated_bytes := allocations.allocated_bytes - b.last_allocated_bytes
	mut total_us := i64(0)
	for part in parts {
		total_us += part.time_us
	}
	mut reported_allocation_count := u64(0)
	mut reported_allocated_bytes := u64(0)
	// These timings are split retrospectively, so discard the sampled peak at
	// the real enclosing-stage boundary instead of assigning it to one part.
	_ = b.finish_stage_memory(current_rss_kb())
	for idx, part in parts {
		is_last := idx == parts.len - 1
		allocation_count := if is_last || total_us <= 0 {
			total_allocation_count - reported_allocation_count
		} else {
			u64(i64(total_allocation_count) * part.time_us / total_us)
		}
		allocated_bytes := if is_last || total_us <= 0 {
			total_allocated_bytes - reported_allocated_bytes
		} else {
			u64(i64(total_allocated_bytes) * part.time_us / total_us)
		}
		part_instructions := if is_last && instructions.len > 0 {
			'${instructions} (${parts.len} parts)'
		} else {
			''
		}
		b.report_step(part.name, part.parallel, part.time_us, allocation_count, allocated_bytes,
			allocations.enabled, false, false, part_instructions)
		reported_allocation_count += allocation_count
		reported_allocated_bytes += allocated_bytes
	}
	b.finish_step_report()
}

fn (mut b Bench) report_step(name string, parallel bool, elapsed_us i64, allocation_count u64, allocated_bytes u64, allocations_enabled bool, has_stage_peak bool, measured_inside_parent bool, instructions string) {
	label := if parallel { '${name} (parallel)' } else { name }
	ram_kb := current_rss_kb()
	stage_peak_ram_kb := if has_stage_peak { b.finish_stage_memory(ram_kb) } else { i64(0) }
	peak_ram_kb := peak_rss_kb()
	memory := current_limit_memory()
	if b.memory_limit_kb > 0 {
		message := memory_limit_error(memory.kb, b.memory_limit_kb, 'after ${label}', memory.metric)
		if message.len > 0 {
			eprintln(message)
			exit_memory_limit()
		}
	}
	ram_mb := f64(ram_kb) / 1024.0
	peak_ram_mb := f64(peak_ram_kb) / 1024.0
	footprint_suffix := physical_footprint_suffix(memory)
	stage_peak_suffix := if has_stage_peak {
		stage_peak_ram_mb := f64(stage_peak_ram_kb) / 1024.0
		'   ${stage_peak_ram_mb:6.0f} MB stage peak'
	} else {
		''
	}
	ms := f64(elapsed_us) / 1000.0
	allocation_suffix := if allocations_enabled {
		allocated_mb := f64(allocated_bytes) / (1024.0 * 1024.0)
		'   ${allocation_count} allocs   ${allocated_mb:8.2f} MB allocated'
	} else {
		''
	}
	if !b.quiet {
		println('  ${label:-20s} ${ms:8.2f} ms   ${ram_mb:6.0f} MB RSS${footprint_suffix}${stage_peak_suffix}   ${peak_ram_mb:6.0f} MB peak${allocation_suffix}${instruction_suffix(instructions)}')
	}
	b.steps << Step{
		name:                   label
		time_us:                elapsed_us
		ram_kb:                 ram_kb
		stage_peak_ram_kb:      stage_peak_ram_kb
		peak_ram_kb:            peak_ram_kb
		allocation_count:       allocation_count
		allocated_bytes:        allocated_bytes
		measured_inside_parent: measured_inside_parent
	}
}

fn (mut b Bench) finish_step_report() {
	// Exclude the benchmark line's own formatting allocations from the next phase.
	after_report := current_allocation_stats()
	b.last_allocation_count = after_report.allocation_count
	b.last_allocated_bytes = after_report.allocated_bytes
	if b.show_instructions {
		b.last_instructions = current_instruction_count() or { 0 }
	}
	b.step_sw.restart()
}

// step_instructions returns the formatted instruction count of the current
// step, or an empty string when instruction counts are off or unavailable.
fn (b &Bench) step_instructions() string {
	if !b.show_instructions {
		return ''
	}
	count := current_instruction_count() or { return '' }
	return format_instructions(count - b.last_instructions)
}

fn format_instructions(count u64) string {
	return '${f64(count) / 1e9:8.3f} G instructions'
}

fn instruction_suffix(instructions string) string {
	if instructions.len == 0 {
		return ''
	}
	return '   ${instructions}'
}

fn physical_footprint_suffix(memory LimitMemory) string {
	if memory.metric != 'physical footprint' {
		return ''
	}
	footprint_mb := f64(memory.kb) / 1024.0
	return '   ${footprint_mb:6.0f} MB physical footprint'
}

fn memory_limit_error(memory_kb i64, limit_kb i64, context string, metric string) string {
	if limit_kb <= 0 || memory_kb < limit_kb {
		return ''
	}
	memory_mb := memory_kb / 1024
	limit_mb := limit_kb / 1024
	limit_label := if limit_mb % 1024 == 0 {
		'${limit_mb / 1024} GiB'
	} else {
		'${limit_mb} MiB'
	}
	return 'error: v3 compiler memory usage reached ${memory_mb} MiB ${metric} ${context} ' +
		'(limit: ${limit_label}); use `-no-memory-limit` to disable this limit or `-memory-limit` to set your own limit'
}

// metric records a structural compiler counter for the final benchmark report.
pub fn (mut b Bench) metric(name string, value i64, unit string) {
	b.metrics << Metric{
		name:  name
		value: value
		unit:  unit
	}
}

// metric_items prints a structural counter and a one-line list of its items immediately.
pub fn (b &Bench) metric_items(name string, value i64, unit string, items_label string, items []string) {
	if b.quiet {
		return
	}
	metric := Metric{
		name:  name
		value: value
		unit:  unit
	}
	print_metric(metric)
	short_items := items.map(shorten_home_path(it))
	println('      ${items_label}: ${short_items.join(' ')}')
}

fn print_metric(metric Metric) {
	suffix := if metric.unit.len > 0 { ' ${metric.unit}' } else { '' }
	println('    ${metric.name:-28s} ${metric.value}${suffix}')
}

// accounted_time_us returns the sum of non-overlapping pipeline step durations.
pub fn (b &Bench) accounted_time_us() i64 {
	mut total := i64(0)
	for step in b.steps {
		if !step.measured_inside_parent {
			total += step.time_us
		}
	}
	return total
}

// unaccounted_time_us returns wall time not attributed to any disjoint pipeline step.
pub fn (b &Bench) unaccounted_time_us(wall_us i64) i64 {
	accounted := b.accounted_time_us()
	return if wall_us > accounted { wall_us - accounted } else { 0 }
}

// metric_value looks up the latest recorded value for `name`.
pub fn (b &Bench) metric_value(name string) ?i64 {
	for i := b.metrics.len - 1; i >= 0; i-- {
		if b.metrics[i].name == name {
			return b.metrics[i].value
		}
	}
	return none
}

// cache_ratios computes hit/miss ratios for compiler caches that saw activity.
pub fn (b &Bench) cache_ratios() []CacheRatio {
	mut ratios := []CacheRatio{}
	type_hits := b.metric_value('type parse cache hits') or { 0 }
	type_misses := b.metric_value('type parse cache misses') or { 0 }
	if type_hits + type_misses > 0 {
		ratios << CacheRatio{
			name:          'type_parse_cache'
			hits:          type_hits
			misses:        type_misses
			hit_ratio_pct: f64(type_hits) * 100.0 / f64(type_hits + type_misses)
		}
	}
	c_type_hits := b.metric_value('C type cache hits') or { 0 }
	c_type_misses := b.metric_value('C type cache misses') or { 0 }
	if c_type_hits + c_type_misses > 0 {
		ratios << CacheRatio{
			name:          'c_type_cache'
			hits:          c_type_hits
			misses:        c_type_misses
			hit_ratio_pct: f64(c_type_hits) * 100.0 / f64(c_type_hits + c_type_misses)
		}
	}
	c_obj_hits := (b.metric_value('C object content-key hits') or { 0 }) +
		(b.metric_value('C object manifest hits') or { 0 })
	c_obj_misses := b.metric_value('C object cache misses') or { 0 }
	if c_obj_hits + c_obj_misses > 0 {
		ratios << CacheRatio{
			name:          'c_object_cache'
			hits:          c_obj_hits
			misses:        c_obj_misses
			hit_ratio_pct: f64(c_obj_hits) * 100.0 / f64(c_obj_hits + c_obj_misses)
		}
	}
	return ratios
}

const perf_stage_unexplained_min_ms = i64(1000)
const perf_c_obj_bypass_min_requests = i64(20)

// perf_alarms evaluates Blood-inspired compiler performance alarms over timings and cache metrics.
pub fn (b &Bench) perf_alarms(wall_us i64) []PerfAlarm {
	mut alarms := []PerfAlarm{}
	wall_ms := if wall_us > 0 { wall_us / 1000 } else { 0 }
	unexplained_ms := b.unaccounted_time_us(wall_us) / 1000
	if unexplained_ms > perf_stage_unexplained_min_ms && unexplained_ms > wall_ms / 4 {
		alarms << PerfAlarm{
			code:    'stage_unexplained'
			message: 'unexplained wall time ${unexplained_ms}ms exceeds 25% of ${wall_ms}ms total'
		}
	}
	c_obj_reqs := b.metric_value('C object cache requests') or { 0 }
	c_obj_direct := b.metric_value('C object cache direct') or { 0 }
	c_obj_ck_hits := b.metric_value('C object content-key hits') or { 0 }
	c_obj_man_hits := b.metric_value('C object manifest hits') or { 0 }
	if c_obj_reqs >= perf_c_obj_bypass_min_requests && c_obj_ck_hits == 0 && c_obj_man_hits == 0
		&& c_obj_direct < c_obj_reqs {
		alarms << PerfAlarm{
			code:    'c_obj_cache_bypass'
			message: '${c_obj_reqs} C object cache requests with 0 hits (${c_obj_direct} direct)'
		}
	}
	type_hits := b.metric_value('type parse cache hits') or { 0 }
	type_misses := b.metric_value('type parse cache misses') or { 0 }
	type_total := type_hits + type_misses
	if type_total >= 100 && type_hits * 4 < type_total {
		alarms << PerfAlarm{
			code:    'low_type_cache_hit_ratio'
			message: 'type parse cache hit ratio below 25% (${type_hits}/${type_total})'
		}
	}
	return alarms
}

// perf_warn_line_at formats a single stderr warning line when alarms fire, or '' if clean.
pub fn (b &Bench) perf_warn_line_at(wall_us i64) string {
	alarms := b.perf_alarms(wall_us)
	if alarms.len == 0 {
		return ''
	}
	mut codes := []string{cap: alarms.len}
	for alarm in alarms {
		codes << alarm.code
	}
	wall_ms := if wall_us > 0 { wall_us / 1000 } else { 0 }
	return 'perf warning (${wall_ms}ms): ${codes.join(', ')}'
}

fn bench_json_escape(s string) string {
	mut out := strings.new_builder(s.len + 4)
	for i in 0 .. s.len {
		ch := s[i]
		match ch {
			`"` {
				out.write_string('\\"')
			}
			`\\` {
				out.write_string('\\\\')
			}
			`\n` {
				out.write_string('\\n')
			}
			`\r` {
				out.write_string('\\r')
			}
			`\t` {
				out.write_string('\\t')
			}
			else {
				if ch < 0x20 {
					out.write_string('\\u00')
					out.write_u8('0123456789abcdef'[int(ch >> 4)])
					out.write_u8('0123456789abcdef'[int(ch & 0xf)])
				} else {
					out.write_u8(ch)
				}
			}
		}
	}
	return out.str()
}

// telemetry_json renders a structured single-line JSON summary of the current benchmark state.
pub fn (b &Bench) telemetry_json() string {
	return b.telemetry_json_at(b.total_sw.elapsed().microseconds())
}

// telemetry_json_at renders a structured single-line JSON telemetry summary for `wall_us`.
pub fn (b &Bench) telemetry_json_at(wall_us i64) string {
	accounted_us := b.accounted_time_us()
	unaccounted_us := b.unaccounted_time_us(wall_us)
	ratios := b.cache_ratios()
	alarms := b.perf_alarms(wall_us)
	mut out := strings.new_builder(512)
	out.write_string('{"schema":1,"wall_ms":')
	out.write_string('${f64(wall_us) / 1000.0:.2f}')
	out.write_string(',"accounted_ms":')
	out.write_string('${f64(accounted_us) / 1000.0:.2f}')
	out.write_string(',"unaccounted_ms":')
	out.write_string('${f64(unaccounted_us) / 1000.0:.2f}')
	out.write_string(',"steps":[')
	for i, step in b.steps {
		if i > 0 {
			out.write_u8(`,`)
		}
		out.write_string('{"name":"')
		out.write_string(bench_json_escape(step.name))
		out.write_string('","ms":')
		out.write_string('${f64(step.time_us) / 1000.0:.2f}')
		out.write_string(',"ram_kb":${step.ram_kb},"stage_peak_ram_kb":${step.stage_peak_ram_kb},"peak_ram_kb":${step.peak_ram_kb},"measured_inside_parent":${step.measured_inside_parent}}')
	}
	out.write_string('],"metrics":[')
	for i, metric in b.metrics {
		if i > 0 {
			out.write_u8(`,`)
		}
		out.write_string('{"name":"')
		out.write_string(bench_json_escape(metric.name))
		out.write_string('","value":${metric.value},"unit":"')
		out.write_string(bench_json_escape(metric.unit))
		out.write_string('"}')
	}
	out.write_string('],"cache_ratios":[')
	for i, ratio in ratios {
		if i > 0 {
			out.write_u8(`,`)
		}
		out.write_string('{"name":"')
		out.write_string(bench_json_escape(ratio.name))
		out.write_string('","hits":${ratio.hits},"misses":${ratio.misses},"hit_ratio_pct":')
		out.write_string('${ratio.hit_ratio_pct:.2f}')
		out.write_u8(`}`)
	}
	out.write_string('],"alarms":[')
	for i, alarm in alarms {
		if i > 0 {
			out.write_u8(`,`)
		}
		out.write_string('{"code":"')
		out.write_string(bench_json_escape(alarm.code))
		out.write_string('","message":"')
		out.write_string(bench_json_escape(alarm.message))
		out.write_string('"}')
	}
	out.write_string(']}')
	return out.str()
}

fn perf_warn_env_enabled(raw string) bool {
	return raw.trim_space().to_lower() in ['1', 'true', 'on', 'yes']
}

fn append_telemetry_line(path string, line string) {
	parent := os.dir(path)
	if parent.len > 0 && parent != '.' {
		os.mkdir_all(parent) or { return }
	}
	mut f := os.open_append(path) or { return }
	defer {
		f.close()
	}
	f.writeln(line) or {}
}

fn (b &Bench) emit_telemetry_at(wall_us i64) {
	sink := os.getenv('V_TELEMETRY_JSON').trim_space()
	warn_enabled := perf_warn_env_enabled(os.getenv('V_PERF_WARN'))
	if !b.timings_json && sink.len == 0 && !warn_enabled {
		return
	}
	if b.timings_json || sink.len > 0 {
		json_line := b.telemetry_json_at(wall_us)
		if b.timings_json {
			println(json_line)
		}
		if sink.len > 0 {
			append_telemetry_line(sink, json_line)
		}
	}
	if warn_enabled {
		warn := b.perf_warn_line_at(wall_us)
		if warn.len > 0 {
			eprintln(warn)
		}
	}
}

// print_report updates print report state for Bench.
pub fn (b &Bench) print_report() {
	wall_us := b.total_sw.elapsed().microseconds()
	b.emit_telemetry_at(wall_us)
	if b.quiet {
		return
	}
	total_ms := f64(wall_us) / 1000.0
	mut total_instructions := ''
	if b.show_instructions {
		// The process total includes startup and everything between the steps,
		// so it matches what an external counter such as `/usr/bin/time -l` reports.
		total_instructions = if count := current_instruction_count() {
			'   ${format_instructions(count)} (process)'
		} else {
			'   instruction counts are unavailable on this platform'
		}
	}
	println('  ${'total':-20s} ${total_ms:8.2f} ms${total_instructions}')
	if b.metrics.len > 0 {
		println('  metrics:')
		for metric in b.metrics {
			print_metric(metric)
		}
	}
	println('')
}

fn shorten_home_path(path string) string {
	home := os.home_dir()
	if home.len == 0 || !path.starts_with(home) {
		return path
	}
	if path.len == home.len {
		return '~'
	}
	if path[home.len] !in [`/`, `\\`] {
		return path
	}
	return '~${path[home.len..]}'
}

// current_rss_kb returns current rss kb data for bench.
fn current_rss_kb() i64 {
	bytes := runtime.used_memory() or { return 0 }
	return i64(bytes / 1024)
}

struct AllocationStats {
	enabled          bool
	allocation_count u64
	allocated_bytes  u64
}

fn current_allocation_stats() AllocationStats {
	$if prealloc {
		stats := prealloc_stats_snapshot()
		return AllocationStats{
			enabled:          stats.enabled
			allocation_count: stats.allocation_count
			allocated_bytes:  stats.allocated_bytes
		}
	} $else {
		return AllocationStats{}
	}
}
