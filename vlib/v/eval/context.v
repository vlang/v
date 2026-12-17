module eval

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

// RuntimePanic stops an interpreted program on panic or a failed assert.
struct RuntimePanic {
	Error
	message   string
	assertion bool
}

fn (err RuntimePanic) msg() string {
	if err.assertion {
		return 'v.eval: ${err.message}'
	}
	return err.message
}

fn runtime_panic(message string) IError {
	return IError(RuntimePanic{
		message: message
	})
}

fn runtime_assertion_failure(message string) IError {
	return IError(RuntimePanic{
		message:   message
		assertion: true
	})
}

// panic_status reports whether the last run stopped in panic or a failed assert, and its message.
pub fn (e &Eval) panic_status() (bool, string) {
	return e.runtime_panicked, e.runtime_panic_message
}

// run_checked executes a under ctx and classifies how it finished. The script arguments in ctx
// become os.args (an empty list stays empty instead of exposing the host arguments). The prior
// output capture and script arguments of the evaluator are restored on return.
pub fn (mut e Eval) run_checked(a &flat.FlatAst, ctx ExecutionContext) ExecutionOutcome {
	prev_capture, prev_args, prev_args_set := e.capture_output, e.script_args.clone(), e.script_args_set
	e.capture_output = ctx.capture_output
	e.set_script_args(ctx.args)
	defer {
		e.capture_output, e.script_args, e.script_args_set = prev_capture, prev_args, prev_args_set
	}
	values := e.run_files(a) or {
		if e.runtime_panicked {
			return ExecutionOutcome{
				kind:      .panic_
				exit_code: 1
				message:   e.runtime_panic_message
			}
		}
		return ExecutionOutcome{
			kind:      .runtime_error
			exit_code: 1
			message:   err.msg()
		}
	}
	if e.runtime_exited {
		return ExecutionOutcome{
			kind:      .exited
			exit_code: e.runtime_exit_code
		}
	}
	return ExecutionOutcome{
		kind:   .ok
		values: values
	}
}
