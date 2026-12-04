module eval

import os
import v.flat

// OutcomeKind classifies how an evaluator invocation finished.
pub enum OutcomeKind {
	ok
	exited
	panic_
	runtime_error
}

// ExecutionOutcome holds the terminal classification, exit code, message, and values of a run.
pub struct ExecutionOutcome {
pub:
	kind      OutcomeKind
	exit_code int
	message   string
	values    []Value
}

// ExecutionContext configures per-run script arguments and stdout/stderr capture for run_checked.
pub struct ExecutionContext {
pub:
	args           []string
	capture_output bool
}

struct ExitSignalError {
	Error
	code int
}

fn (e ExitSignalError) msg() string {
	return 'v.eval: exit(${e.code})'
}

fn (e ExitSignalError) code() int {
	return e.code
}

struct PanicSignalError {
	Error
	message string
}

fn (e PanicSignalError) msg() string {
	return e.message
}

// set_script_args configures the argument vector returned by os.args on subsequent runs.
pub fn (mut e Eval) set_script_args(args []string) {
	e.script_args, e.script_args_set = args.clone(), true
}

// exit_status reports whether the last run terminated via builtin exit(code) and its exit code.
pub fn (e &Eval) exit_status() (bool, int) {
	return e.exit_requested, e.exit_code
}

// panic_status reports whether the last run terminated via builtin panic or failing assert and its message.
pub fn (e &Eval) panic_status() (bool, string) {
	return e.panic_requested, e.panic_message
}

// run_checked executes a under ctx (empty args supplies []string{} rather than host os.args),
// restores prior Eval configuration on return, and returns .exited for exit(0) unlike run_files.
pub fn (mut e Eval) run_checked(a &flat.FlatAst, ctx ExecutionContext) ExecutionOutcome {
	prev_capture, prev_args, prev_args_set := e.capture_output, e.script_args.clone(), e.script_args_set
	e.capture_output, e.script_args, e.script_args_set = ctx.capture_output, ctx.args.clone(), true
	defer { e.capture_output, e.script_args, e.script_args_set = prev_capture, prev_args, prev_args_set }
	values := e.run_files(a) or { return e.abort_outcome(err.msg()) }
	if e.exit_requested || e.panic_requested { return e.abort_outcome('') }
	return ExecutionOutcome{ kind: .ok, values: values }
}

fn (e &Eval) abort_outcome(fallback_msg string) ExecutionOutcome {
	if e.exit_requested { return ExecutionOutcome{ kind: .exited, exit_code: e.exit_code } }
	if e.panic_requested {
		return ExecutionOutcome{ kind: .panic_, exit_code: 1, message: e.panic_message }
	}
	return ExecutionOutcome{ kind: .runtime_error, exit_code: 1, message: fallback_msg }
}

fn script_panic(msg string) IError { return IError(PanicSignalError{ message: msg }) }

fn fail_exit_arity(got int) IError { return error('v.eval: exit expects 1 argument, got ${got}') }

fn (e &Eval) eval_os_args_value() Value {
	src := if e.script_args_set { e.script_args } else { os.args }
	return ArrayValue{ elem_type_name: flat.source_type_string, values: src.map(Value(it)) }
}
