module bench

import os
import time

const memory_monitor_test_child = 'V3_MEMORY_MONITOR_TEST_CHILD'
const memory_limit_exit_child = 'V3_MEMORY_LIMIT_EXIT_CHILD'
const memory_limit_exit_cleanup_marker = 'memory limit exit ran process cleanup'

fn memory_limit_exit_cleanup() {
	eprintln(memory_limit_exit_cleanup_marker)
}

// Dispatch child processes before any test can start another child.
fn testsuite_begin() {
	if os.getenv(memory_monitor_test_child) == '1' {
		monitor_memory_limit(1)
		assert false
		return
	}
	mode := os.getenv(memory_limit_exit_child)
	if mode != '' {
		at_exit(memory_limit_exit_cleanup) or { panic(err) }
		if mode == 'stage' {
			mut b := new()
			b.set_memory_limit(1)
			b.start_memory_monitor()
			time.sleep(10 * time.second)
		} else if mode == 'step' {
			mut b := new()
			b.set_memory_limit(1)
			b.step('test')
		} else {
			monitor_memory_limit(1)
		}
		assert false, 'memory limit did not terminate the process'
	}
}

fn test_memory_limit_error_starts_at_limit() {
	assert memory_limit_error(default_memory_limit_kb - 1, default_memory_limit_kb, 'after parse',
		'RSS') == ''

	message := memory_limit_error(default_memory_limit_kb, default_memory_limit_kb, 'after parse',
		'RSS')
	assert message.contains('10176 MiB RSS after parse')
	assert message.contains('limit: 10176 MiB')
	assert message.contains('`-no-memory-limit`')
}

fn test_disable_memory_limit() {
	mut b := new()
	assert memory_limit_error(default_memory_limit_kb, b.memory_limit_kb, 'after check', 'RSS') != ''
	b.disable_memory_limit()
	assert memory_limit_error(default_memory_limit_kb, b.memory_limit_kb, 'after check', 'RSS') == ''
}

fn test_self_host_memory_limit() {
	mut b := new()
	b.use_self_host_memory_limit()
	assert memory_limit_error(self_host_memory_limit_kb, b.memory_limit_kb, 'after transform',
		'RSS').contains('(limit: 9984 MiB)')
}

fn test_compiler_tree_memory_limit() {
	mut b := new()
	b.use_compiler_tree_memory_limit()
	assert memory_limit_error(compiler_tree_memory_limit_kb, b.memory_limit_kb, 'after transform',
		'RSS').contains('(limit: 9984 MiB)')
}

fn test_step_parts_record_individual_timings() {
	mut b := new()
	b.disable_memory_limit()
	b.step_parts([
		StepPart{
			name:     'parse .vh'
			time_us:  1250
			parallel: true
		},
		StepPart{
			name:    'parse .v'
			time_us: 2750
		},
	])
	assert b.steps.len == 2
	assert b.steps[0].name == 'parse .vh (parallel)'
	assert b.steps[0].time_us == 1250
	assert b.steps[0].stage_peak_ram_kb == 0
	assert b.steps[1].name == 'parse .v'
	assert b.steps[1].time_us == 2750
	assert b.steps[1].stage_peak_ram_kb == 0
	b.step_measured('ownership', 500)
	assert b.steps[2].stage_peak_ram_kb == 0
}

fn test_finish_stage_memory_reports_and_resets_sampled_peak() {
	mut b := new()
	current := current_rss_kb()
	mut monitor := unsafe { &StageMemoryMonitor(voidptr(b.stage_memory)) }
	monitor.mutex.lock()
	monitor.rss_peak_kb = current + 2048
	monitor.mutex.unlock()
	assert b.finish_stage_memory(current) == current + 2048
	monitor.mutex.lock()
	reset_peak := monitor.rss_peak_kb
	monitor.mutex.unlock()
	assert reset_peak == current
}

fn test_stage_memory_monitor_stops_before_state_release() {
	mut b := new()
	b.disable_memory_limit()
	b.memory_monitor_interval = time.minute
	b.start_memory_monitor()
	stopwatch := time.new_stopwatch()
	b.stop_memory_monitor()
	assert !b.memory_monitor_started
	assert stopwatch.elapsed() < time.second
}

fn test_stage_memory_monitor_exit_hook_stops_active_monitor() {
	mut b := new()
	b.disable_memory_limit()
	b.memory_monitor_interval = time.minute
	b.start_memory_monitor()
	stopwatch := time.new_stopwatch()
	stop_stage_memory_monitors_at_exit()
	b.memory_monitor_started = false
	assert stopwatch.elapsed() < time.second
}

fn test_limit_memory_metric_is_available() {
	memory := current_limit_memory()
	assert memory.kb > 0
	$if macos {
		assert memory.metric == 'physical footprint'
	} $else {
		assert memory.metric == 'RSS'
	}
}

fn test_physical_footprint_suffix_only_prints_physical_footprint() {
	assert physical_footprint_suffix(LimitMemory{
		kb:     2 * 1024
		metric: 'physical footprint'
	}).contains('2 MB physical footprint')
	assert physical_footprint_suffix(LimitMemory{
		kb:     2 * 1024
		metric: 'RSS'
	}) == ''
}

fn test_memory_monitor_exits_above_limit() {
	mut child := os.new_process(os.executable())
	mut environment := os.environ()
	environment[memory_monitor_test_child] = '1'
	child.set_environment(environment)
	child.set_redirect_stdio()
	child.wait()
	error_output := child.stderr_slurp()
	child.close()
	assert child.code == 1
	assert error_output.contains('during compilation'), error_output
	assert error_output.contains('limit: 0 GiB'), error_output
}

fn test_shorten_home_path() {
	home := os.home_dir()
	if home.len == 0 {
		return
	}
	assert shorten_home_path(home) == '~'
	assert shorten_home_path('${home}/code/project/main.v') == '~/code/project/main.v'
	assert shorten_home_path('${home}_other/code/project/main.v') == '${home}_other/code/project/main.v'
	assert shorten_home_path('/tmp/project/main.v') == '/tmp/project/main.v'
}

fn test_instruction_count_formatting() {
	assert format_instructions(1_234_567_890) == '   1.235 G instructions'
	assert instruction_suffix('') == ''
	assert instruction_suffix('1 G instructions') == '   1 G instructions'
}

fn test_instruction_counts_are_off_by_default() {
	b := new()
	assert !b.show_instructions
	assert b.step_instructions() == ''
}

fn test_enable_instruction_counts() {
	mut b := new()
	b.set_quiet()
	b.enable_instruction_counts()
	assert b.show_instructions
	if start := current_instruction_count() {
		assert start > 0
		assert b.last_instructions > 0
		assert b.last_instructions <= start
		assert b.step_instructions().ends_with(' G instructions')
		b.step('work')
		assert b.last_instructions >= start
	} else {
		// Virtualized macOS runners may not expose retired instruction counters.
		assert b.last_instructions == 0
		assert b.step_instructions() == ''
		b.step('work')
		assert b.last_instructions == 0
	}
}

fn test_memory_limit_exit_skips_concurrent_process_cleanup() {
	for child_mode in ['stage', 'step', 'legacy'] {
		mut child := os.new_process(os.executable())
		mut environment := os.environ()
		environment[memory_limit_exit_child] = child_mode
		child.set_environment(environment)
		child.set_redirect_stdio()
		child.wait()
		error_output := child.stderr_slurp()
		child.close()
		assert child.code == 1, '${child_mode}: ${error_output}'
		assert error_output.contains('compiler memory usage reached'), error_output
		assert !error_output.contains(memory_limit_exit_cleanup_marker), error_output
	}
}
