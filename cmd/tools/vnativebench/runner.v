module vnativebench

import os
import os.util
import time

// BackendSummary aggregates one backend across all workloads of a report.
pub struct BackendSummary {
pub:
	backend         string
	geomean_speedup f64
	ci_low          f64
	ci_high         f64
	workloads       int
}

// BackendRun is the result of one backend on one workload.
pub struct BackendRun {
pub:
	workload        string
	backend         string
	checksum        string
	samples         []f64
	measurements    []Measurement
	median          f64
	ci_low          f64
	ci_high         f64
	speedup         f64
	speedup_ci_low  f64
	speedup_ci_high f64
	skipped         bool
	skip_reason     string
}

// Report is the complete result of one vnativebench invocation.
pub struct Report {
pub:
	host         string
	platform     string
	cpu          string
	v_version    string
	started_unix i64
	backends     []string
	baseline     string
	runs         int
	warmup       int
	size         string
	metrics      []string
	workloads    []string
	results      []BackendRun
	summary      []BackendSummary
	notes        []string
}

struct Variant {
	backend Backend
	spec    string
mut:
	exe          string
	skipped      bool
	skip_reason  string
	checksum     string
	samples      []f64
	measurements []Measurement
	median       f64
	ci_low       f64
	ci_high      f64
}

// run executes the backend matrix over the workload suite and returns a report.
pub fn run(options Options) !Report {
	if options.runs <= 0 {
		return error('--runs must be positive')
	}
	if options.warmup < 0 {
		return error('--warmup must not be negative')
	}
	raw_specs := if options.backends.trim_space() != '' {
		options.backends.split(',')
	} else {
		default_backend_specs()
	}
	mut backends := []Backend{}
	for raw in raw_specs {
		spec := raw.trim_space()
		if spec == '' {
			continue
		}
		backends << parse_backend(spec)!
	}
	if backends.len == 0 {
		return error('no backends selected')
	}
	baseline_spec := if options.baseline != '' {
		options.baseline
	} else {
		backends[0].spec
	}
	baseline := parse_backend(baseline_spec)!
	mut baseline_present := false
	for backend in backends {
		if backend.spec == baseline.spec {
			baseline_present = true
		}
	}
	if !baseline_present {
		return error('baseline `${baseline.spec}` is not in --backends')
	}
	manifest_path := if options.manifest != '' {
		options.manifest
	} else {
		os.join_path(options.suite, 'manifest.json')
	}
	manifest := read_manifest(manifest_path)!
	mut selected := manifest.workloads.clone()
	if options.filters.len > 0 {
		mut filtered := []Workload{}
		for filter in options.filters {
			for workload in manifest.workloads {
				if workload.name == filter {
					filtered << workload
				}
			}
		}
		if filtered.len == 0 {
			return error('no workload matched ${options.filters}')
		}
		selected = filtered.clone()
	}
	metrics := options.metrics.split(',').map(it.trim_space()).filter(it != '')
	vbin := if options.v != '' { options.v } else { @VEXE }
	job_dir := os.join_path(os.vtmp_dir(), 'vnativebench_${os.getpid()}_${time.now().unix()}')
	os.mkdir_all(job_dir)!
	defer {
		if !options.keep {
			os.rmdir_all(job_dir) or {}
		}
	}
	tools := detect_tool_availability()
	mut notes := []string{}
	if 'regalloc' in metrics {
		notes << 'regalloc statistics are not yet emitted by the native backends; tracked separately'
	}
	mut results := []BackendRun{}
	mut workload_names := []string{}
	for workload in selected {
		workload_names << workload.name
		src := os.join_path(options.suite, workload.file)
		if !os.exists(src) {
			notes << 'missing workload source `${src}`'
			continue
		}
		arg := workload_arg(workload, options.size)
		mut variants := []Variant{}
		for backend in backends {
			supported, reason := backend_supported(backend.spec)
			if !supported {
				variants << Variant{
					backend:     backend
					spec:        backend.spec
					skipped:     true
					skip_reason: reason
				}
				continue
			}
			exe := os.join_path(job_dir,
				'${safe_name(workload.name)}_${safe_name(backend.name)}${exe_suffix()}')
			compile(vbin, backend, src, exe, options.timeout_ms) or {
				variants << Variant{
					backend:     backend
					spec:        backend.spec
					skipped:     true
					skip_reason: 'compile failed: ${err}'
				}
				continue
			}
			variants << Variant{
				backend: backend
				spec:    backend.spec
				exe:     exe
			}
		}
		for _ in 0 .. options.warmup {
			for i in 0 .. variants.len {
				if variants[i].skipped {
					continue
				}
				_ := run_once(variants[i].exe, arg, options.timeout_ms) or {
					variants[i].skipped = true
					variants[i].skip_reason = 'warmup failed: ${err}'
					''
				}
			}
		}
		for run_index in 0 .. options.runs {
			for offset in 0 .. variants.len {
				i := (run_index + offset) % variants.len
				if variants[i].skipped {
					continue
				}
				sw := time.new_stopwatch()
				out := run_once(variants[i].exe, arg, options.timeout_ms) or {
					variants[i].skipped = true
					variants[i].skip_reason = 'run failed: ${err}'
					''
				}
				elapsed := sw.elapsed().seconds()
				if variants[i].skipped {
					continue
				}
				checksum := checksum_of(out) or {
					variants[i].skipped = true
					variants[i].skip_reason = '${err}'
					''
				}
				if checksum == '' {
					continue
				}
				if variants[i].checksum == '' {
					variants[i].checksum = checksum
				} else if variants[i].checksum != checksum {
					return error('non-deterministic checksum for ${workload.name} on ${variants[i].spec}: `${variants[i].checksum}` vs `${checksum}`')
				}
				variants[i].samples << elapsed
				if options.verbose {
					eprintln('${workload.name} ${variants[i].spec} ${elapsed:.6f}s ${checksum}')
				}
			}
		}
		baseline_samples := comparison_baseline(variants, baseline.spec, options.runs, workload.name)!
		baseline_median := median(baseline_samples)
		for i in 0 .. variants.len {
			if variants[i].skipped || variants[i].samples.len == 0 {
				results << BackendRun{
					workload:    workload.name
					backend:     variants[i].spec
					skipped:     true
					skip_reason: if variants[i].skip_reason != '' {
						variants[i].skip_reason
					} else {
						'no samples collected'
					}
				}
				continue
			}
			med := median(variants[i].samples)
			ci_low, ci_high := bootstrap_ci_median(variants[i].samples, options.resamples,
				options.seed)
			mut speedups := []f64{}
			if baseline_samples.len == variants[i].samples.len {
				for j in 0 .. variants[i].samples.len {
					if variants[i].samples[j] > 0 {
						speedups << baseline_samples[j] / variants[i].samples[j]
					}
				}
			}
			speedup := if baseline_median > 0 && med > 0 { baseline_median / med } else { 0 }
			speedup_low, speedup_high := bootstrap_ci_median(speedups, options.resamples,
				options.seed)
			mut measurements := collect_measurements(variants[i].exe, arg, metrics,
				options.timeout_ms, job_dir, '${workload.name}_${variants[i].backend.name}', tools) or {
				notes << '${workload.name}/${variants[i].spec}: ${err}'
				[]Measurement{}
			}
			if 'time' in metrics {
				measurements << Measurement{
					kind:   .time
					value:  med
					unit:   's'
					source: 'stopwatch'
				}
			}
			results << BackendRun{
				workload:        workload.name
				backend:         variants[i].spec
				checksum:        variants[i].checksum
				samples:         variants[i].samples
				measurements:    measurements
				median:          med
				ci_low:          ci_low
				ci_high:         ci_high
				speedup:         speedup
				speedup_ci_low:  speedup_low
				speedup_ci_high: speedup_high
			}
		}
	}
	mut summary := []BackendSummary{}
	for backend in backends {
		mut ratios := []f64{}
		for result in results {
			if result.backend == backend.spec && !result.skipped && result.speedup > 0 {
				ratios << result.speedup
			}
		}
		if ratios.len > 0 {
			ci_low, ci_high := bootstrap_ci_geomean(ratios, options.resamples, options.seed)
			summary << BackendSummary{
				backend:         backend.spec
				geomean_speedup: geometric_mean(ratios)
				ci_low:          ci_low
				ci_high:         ci_high
				workloads:       ratios.len
			}
		}
	}
	return Report{
		host:         os.hostname() or { '' }
		platform:     platform_name()
		cpu:          cpu_model()
		v_version:    compiler_version(vbin)
		started_unix: time.now().unix()
		backends:     backends.map(it.spec)
		baseline:     baseline.spec
		runs:         options.runs
		warmup:       options.warmup
		size:         options.size
		metrics:      metrics
		workloads:    workload_names
		results:      results
		summary:      summary
		notes:        notes
	}
}

// Incomplete baselines must not contribute partial timings to a comparison.
fn comparison_baseline(variants []Variant, baseline string, runs int, workload string) ![]f64 {
	for reference in variants {
		if reference.spec != baseline || reference.skipped || reference.samples.len != runs {
			continue
		}
		for variant in variants {
			if !variant.skipped && variant.samples.len == runs && variant.checksum != reference.checksum {
				return error('checksum mismatch for ${workload} on ${variant.spec}: `${variant.checksum}` vs `${reference.checksum}` on ${baseline}')
			}
		}
		return reference.samples
	}
	return []f64{}
}

fn compile(vbin string, backend Backend, src string, exe string, timeout_ms int) ! {
	mut args := [vbin]
	args << backend.vflags
	args << ['-o', exe, src]
	res := util.exec_with_timeout(args, timeout_ms) or {
		return error('timed out after ${timeout_ms} ms')
	}
	if res.exit_code != 0 {
		return error('exit ${res.exit_code}:\n${res.output}')
	}
	if !os.exists(exe) {
		return error('no binary at `${exe}`')
	}
}

fn run_once(exe string, arg string, timeout_ms int) !string {
	res := util.exec_with_timeout([exe, arg], timeout_ms) or {
		return error('timed out after ${timeout_ms} ms')
	}
	if res.exit_code != 0 {
		return error('exit ${res.exit_code}: ${res.output.trim_space()}')
	}
	return res.output
}

fn checksum_of(output string) !string {
	for line in output.split_into_lines() {
		trimmed := line.trim_space()
		if trimmed.starts_with('checksum=') {
			value := trimmed['checksum='.len..]
			if value == '' {
				return error('empty workload checksum')
			}
			return value
		}
	}
	return error('no checksum= line in workload output')
}

fn collect_measurements(exe string, arg string, metrics []string, timeout_ms int, job_dir string, tag string, tools ToolAvailability) ![]Measurement {
	mut measurements := []Measurement{}
	if 'size' in metrics {
		if tools.size {
			res := util.exec_with_timeout(['size', exe], timeout_ms) or {
				return error('size timed out after ${timeout_ms} ms')
			}
			if res.exit_code == 0 {
				measurements << parse_size_output(res.output)
			}
		}
		if measurements.len == 0 && tools.objdump {
			res := util.exec_with_timeout(['objdump', '-h', exe], timeout_ms) or {
				return error('objdump timed out after ${timeout_ms} ms')
			}
			if res.exit_code == 0 {
				measurements << parse_objdump_sections(res.output)
			}
		}
		if measurements.len == 0 {
			measurements << Measurement{
				kind:   .code_size
				value:  f64(os.file_size(exe))
				unit:   'bytes'
				source: 'file'
			}
		}
	}
	needs_simulation := ('instructions' in metrics) || ('cache' in metrics) || ('branch' in metrics)
	use_cachegrind := needs_simulation && tools.valgrind
	if use_cachegrind {
		log_file := os.join_path(job_dir, '${tag}.cachegrind.log')
		out_file := os.join_path(job_dir, '${tag}.cachegrind.out')
		res := util.exec_with_timeout([
			'valgrind',
			'--tool=cachegrind',
			'--cache-sim=yes',
			'--branch-sim=yes',
			'--log-file=${log_file}',
			'--cachegrind-out-file=${out_file}',
			exe,
			arg,
		], timeout_ms) or { return error('cachegrind timed out') }
		if res.exit_code == 0 && os.exists(log_file) {
			log := os.read_file(log_file)!
			measurements << parse_cachegrind_summary(log)
		}
	}
	if tools.perf && ('ipc' in metrics || (needs_simulation && !use_cachegrind)) {
		perf_file := os.join_path(job_dir, '${tag}.perf.csv')
		res := util.exec_with_timeout([
			'perf',
			'stat',
			'-x,',
			'-o',
			perf_file,
			'-e',
			'cycles,instructions,cache-misses,branch-misses',
			exe,
			arg,
		], timeout_ms) or { return error('perf timed out') }
		if res.exit_code == 0 && os.exists(perf_file) {
			for counter in parse_perf_stat_csv(os.read_file(perf_file)!) {
				if counter.kind == .ipc || (!use_cachegrind && counter.kind != .time) {
					measurements << counter
				}
			}
		}
	}
	mut filtered := []Measurement{}
	for measurement in measurements {
		keep := match measurement.kind {
			.instructions { 'instructions' in metrics }
			.cache_misses { 'cache' in metrics }
			.branch_misses { 'branch' in metrics }
			.ipc { 'ipc' in metrics }
			.code_size { 'size' in metrics }
			.regalloc { 'regalloc' in metrics }
			.time { 'time' in metrics }
		}
		if keep {
			filtered << measurement
		}
	}
	return filtered
}

fn safe_name(name string) string {
	return name.replace_each([':', '_', '/', '_', '\\', '_', ' ', '_'])
}

fn exe_suffix() string {
	$if windows {
		return '.exe'
	}
	return ''
}

fn platform_name() string {
	$if windows {
		return 'windows'
	}
	$if macos {
		return 'macos'
	}
	$if linux {
		return 'linux'
	}
	return 'other'
}

fn cpu_model() string {
	$if windows {
		return os.getenv('PROCESSOR_IDENTIFIER')
	}
	$if linux {
		info := os.read_file('/proc/cpuinfo') or { '' }
		for line in info.split_into_lines() {
			if line.starts_with('model name') {
				return line.all_after(':').trim_space()
			}
		}
	}
	$if macos {
		res := util.exec_with_timeout(['sysctl', '-n', 'machdep.cpu.brand_string'], 5000) or {
			return ''
		}
		return res.output.trim_space()
	}
	return ''
}

fn compiler_version(vbin string) string {
	res := util.exec_with_timeout([vbin, 'version'], 5000) or { return '' }
	return res.output.trim_space()
}
