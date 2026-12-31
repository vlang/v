import os

const vexe = @VEXE

fn test_timings_json_and_telemetry_sink() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_timings_json_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(root, 'main.v')
	out_c := os.join_path(root, 'out.c')
	sink := os.join_path(root, 'telemetry.jsonl')
	os.write_file(src, 'fn main() {\n\tprintln("telemetry")\n}\n') or { panic(err) }

	res := os.exec([vexe, '-gc', 'none', '-nocache', '-timings-json', '-o', out_c, src])
	assert res.exit_code == 0, res.output
	line := res.output.trim_space()
	assert line.starts_with('{"schema":1,'), line
	assert !line.contains('=== V compiler benchmark ==='), line
	assert line.contains('"wall_ms":'), line
	assert line.contains('"accounted_ms":'), line
	assert line.contains('"unaccounted_ms":'), line
	assert line.contains('"steps":['), line
	assert line.contains('"cache_ratios":['), line
	assert line.contains('"alarms":['), line

	// Also verify V_TELEMETRY_JSON appends a valid JSONL record without changing stdout.
	mut proc := os.new_process(vexe)
	mut env := os.environ()
	env['V_TELEMETRY_JSON'] = sink
	proc.set_environment(env)
	proc.set_args(['-gc', 'none', '-nocache', '-o', out_c, src])
	proc.set_redirect_stdio()
	proc.wait()
	stdout_text := proc.stdout_slurp()
	stderr_text := proc.stderr_slurp()
	proc.close()
	assert proc.code == 0, stderr_text
	assert stdout_text.trim_space() == '', stdout_text
	sink_lines := os.read_lines(sink) or { panic(err) }
	assert sink_lines.len == 1, sink_lines.str()
	assert sink_lines[0].starts_with('{"schema":1,'), sink_lines[0]
}
