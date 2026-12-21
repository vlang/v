module vnativebench

import json2
import strings

// json_text serialises the report to a single JSON document. It is not named
// to_json on purpose: json2 treats that name as a custom encoding hook and
// would recurse into this function forever.
pub fn (report Report) json_text() string {
	return json2.encode(report)
}

// to_markdown renders the report as a Markdown document.
pub fn (report Report) to_markdown() string {
	mut sb := strings.new_builder(4096)
	sb.writeln('# vnativebench report')
	sb.writeln('')
	sb.writeln('| field | value |')
	sb.writeln('| --- | --- |')
	sb.writeln('| host | ${report.host} |')
	sb.writeln('| platform | ${report.platform} |')
	sb.writeln('| cpu | ${report.cpu} |')
	sb.writeln('| V | ${report.v_version} |')
	sb.writeln('| backends | ${report.backends.join(', ')} |')
	sb.writeln('| baseline | ${report.baseline} |')
	sb.writeln('| runs | ${report.runs} (warmup ${report.warmup}) |')
	sb.writeln('| size | ${report.size} |')
	sb.writeln('| metrics | ${report.metrics.join(', ')} |')
	sb.writeln('')
	for workload in report.workloads {
		sb.writeln('## ${workload}')
		sb.writeln('')
		sb.writeln('| backend | median (s) | 95% CI | speedup | 95% CI | checksum |')
		sb.writeln('| --- | ---: | ---: | ---: | ---: | --- |')
		for result in report.results {
			if result.workload != workload {
				continue
			}
			if result.skipped {
				sb.writeln('| ${result.backend} | skipped | - | - | - | ${escape_cell(result.skip_reason)} |')
				continue
			}
			sb.writeln('| ${result.backend} | ${result.median:.6f} | ${result.ci_low:.6f} - ${result.ci_high:.6f} | ${result.speedup:.3f}x | ${result.speedup_ci_low:.3f} - ${result.speedup_ci_high:.3f} | ${result.checksum} |')
		}
		sb.writeln('')
		mut has_measurements := false
		for result in report.results {
			if result.workload == workload && result.measurements.len > 0 {
				has_measurements = true
			}
		}
		if has_measurements {
			sb.writeln('| backend | metric | value | unit | source | simulated |')
			sb.writeln('| --- | --- | ---: | --- | --- | --- |')
			for result in report.results {
				if result.workload != workload {
					continue
				}
				for measurement in result.measurements {
					sb.writeln('| ${result.backend} | ${measurement.kind.str()} | ${measurement.value:.3f} | ${measurement.unit} | ${measurement.source} | ${measurement.simulated} |')
				}
			}
			sb.writeln('')
		}
	}
	if report.summary.len > 0 {
		sb.writeln('## Summary')
		sb.writeln('')
		sb.writeln('Geometric mean of per-workload speedups against `${report.baseline}`.')
		sb.writeln('')
		sb.writeln('| backend | geomean speedup | 95% CI | workloads |')
		sb.writeln('| --- | ---: | ---: | ---: |')
		for entry in report.summary {
			sb.writeln('| ${entry.backend} | ${entry.geomean_speedup:.3f}x | ${entry.ci_low:.3f} - ${entry.ci_high:.3f} | ${entry.workloads} |')
		}
		sb.writeln('')
	}
	if report.notes.len > 0 {
		sb.writeln('## Notes')
		sb.writeln('')
		for note in report.notes {
			sb.writeln('- ${note}')
		}
	}
	return sb.str()
}

fn escape_cell(text string) string {
	return text.replace_each(['|', '\\|', '\n', ' '])
}
