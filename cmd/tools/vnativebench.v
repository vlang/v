module main

import flag
import os
import vnativebench

fn main() {
	mut fp := flag.new_flag_parser(os.args)
	fp.application('vnativebench')
	fp.version('0.1.0')
	fp.description('Benchmarks V backends on the portable workload suite in bench/native.')
	fp.arguments_description('[workload ...]')
	fp.skip_executable()
	mut options := vnativebench.Options{
		suite:      'bench/native'
		runs:       5
		warmup:     1
		size:       'small'
		metrics:    'time,size'
		resamples:  1000
		timeout_ms: 120_000
		seed:       1
	}
	options.suite = fp.string('suite', `s`, options.suite, 'Workload suite directory.')
	options.manifest = fp.string('manifest', 0, options.manifest, 'Manifest file (default: <suite>/manifest.json).')
	options.backends = fp.string('backends', `b`, options.backends,
		'Comma separated backend specs, e.g. c:gcc:o2,amd64:prod.')
	options.baseline = fp.string('baseline', 0, options.baseline,
		'Backend spec used as the speedup baseline (default: first backend).')
	options.runs = fp.int('runs', `r`, options.runs, 'Measured runs per variant.')
	options.warmup = fp.int('warmup', `w`, options.warmup, 'Warmup runs per variant.')
	options.size = fp.string('size', 0, options.size,
		'Workload size: small, large or a literal integer.')
	options.metrics = fp.string('metrics', `m`, options.metrics,
		'Comma separated metrics: time,size,instructions,cache,branch,ipc,regalloc.')
	options.json = fp.string('json', 0, options.json, 'Write the JSON report to this file.')
	options.md = fp.string('md', 0, options.md, 'Write the Markdown report to this file.')
	options.v = fp.string('v', 0, options.v, 'V compiler to use (default: the compiler that built this tool).')
	options.seed = u64(fp.int('seed', 0, int(options.seed), 'Bootstrap seed.'))
	options.resamples = fp.int('resamples', 0, options.resamples, 'Bootstrap resamples.')
	options.timeout_ms = fp.int('timeout-ms', 0, options.timeout_ms,
		'Per-process timeout in milliseconds.')
	options.keep = fp.bool('keep', 0, options.keep, 'Keep the generated binaries and logs.')
	options.list = fp.bool('list', `l`, options.list, 'List the workloads and exit.')
	options.verbose = fp.bool('verbose', 0, options.verbose, 'Print each command and sample.')
	options.filters = fp.finalize() or {
		eprintln('')
		exit(1)
	}
	if options.list {
		manifest_path := if options.manifest != '' {
			options.manifest
		} else {
			os.join_path(options.suite, 'manifest.json')
		}
		manifest := vnativebench.read_manifest(manifest_path) or {
			eprintln('vnativebench: ${err}')
			exit(1)
		}
		for workload in manifest.workloads {
			println(workload.name)
		}
		return
	}
	report := vnativebench.run(options) or {
		eprintln('vnativebench: ${err}')
		exit(1)
	}
	markdown := report.to_markdown()
	if options.md != '' {
		os.write_file(options.md, markdown) or {
			eprintln('vnativebench: cannot write ${options.md}: ${err}')
			exit(1)
		}
	}
	if options.json != '' {
		os.write_file(options.json, report.json_text()) or {
			eprintln('vnativebench: cannot write ${options.json}: ${err}')
			exit(1)
		}
	}
	if options.md == '' && options.json == '' {
		println(markdown)
	}
}
