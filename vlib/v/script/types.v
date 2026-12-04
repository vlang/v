module script

import v.eval
import v.flat
import v.pref

// ExecMode controls whether the runner interprets, compiles, or decides automatically.
pub enum ExecMode {
	auto
	interpret
	compile
}

// SourceInput describes script source and arguments independent of process globals.
pub struct SourceInput {
pub:
	source         string
	logical_name   string
	canonical_path string
	base_dir       string
	is_vsh         bool
	is_inline      bool
	is_stdin       bool
	args           []string
}

// ProgramConfig configures target semantics, search paths, compiler paths, and mode.
pub struct ProgramConfig {
pub:
	target              pref.Target = pref.host_target()
	user_defines        []string
	module_search_paths []string
	vroot               string
	paired_v_exe        string
	mode                ExecMode = .auto
	allow_stdlib_image  bool     = true
}

// ScriptDiagnostic holds a parser or semantic error or warning.
pub struct ScriptDiagnostic {
pub:
	file     string
	line     int
	col      int
	severity string
	message  string
}

// FallbackReason records why a valid program routes to the paired V compiler.
pub struct FallbackReason {
pub:
	kind    string
	file    string
	line    int
	message string
}

// PhaseTimings captures per-stage microsecond timings for prepare().
pub struct PhaseTimings {
pub mut:
	parse_us        i64
	resolve_us      i64
	stdlib_image_us i64
	check_us        i64
	preflight_us    i64
	total_us        i64
}

// CheckedProgram is a type-checked, allowlist-admitted program ready for v.eval.
pub struct CheckedProgram {
pub:
	ast               &flat.FlatAst     = unsafe { nil }
	prefs             &pref.Preferences = unsafe { nil }
	user_files        []string
	warnings          []ScriptDiagnostic
	timings           PhaseTimings
	used_stdlib_image bool
}

// CompileRequired reports that input is outside the interpreter allowlist.
pub struct CompileRequired {
pub:
	reasons              []FallbackReason
	timings              PhaseTimings
	semantically_checked bool
}

// InvalidProgram reports parser or semantic errors found before execution.
pub struct InvalidProgram {
pub:
	diagnostics []ScriptDiagnostic
	timings     PhaseTimings
}

// PrepareResult is the decision boundary returned by prepare().
pub type PrepareResult = CheckedProgram | CompileRequired | InvalidProgram

// execute runs a prepared CheckedProgram under ctx and returns its ExecutionOutcome.
pub fn execute(program &CheckedProgram, ctx eval.ExecutionContext) eval.ExecutionOutcome {
	outcome, _, _ := execute_captured(program, ctx)
	return outcome
}

// execute_captured runs CheckedProgram and returns outcome, stdout, and stderr.
pub fn execute_captured(program &CheckedProgram, ctx eval.ExecutionContext) (eval.ExecutionOutcome, string, string) {
	if program.ast == unsafe { nil } || program.prefs == unsafe { nil } {
		return eval.ExecutionOutcome{
			kind:      .runtime_error
			exit_code: 1
			message:   'v.script: missing AST'
		}, '', ''
	}
	mut runner := eval.new(program.prefs)
	return runner.run_checked(program.ast, ctx), runner.stdout(), runner.stderr()
}
