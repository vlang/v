module eval

import os
import v.flat

$if windows {
	#include <windows.h>
	fn C.PeekNamedPipe(hNamedPipe voidptr, lpBuffer voidptr, nBufferSize i32, lpBytesRead voidptr, lpTotalBytesAvail voidptr, lpBytesLeftThisMessage voidptr) bool
} $else {
	#include "@VEXEROOT/vlib/v/cmdexec/cmdexec_poll.h"
	#flag @VMODROOT/vlib/v/cmdexec/cmdexec_wait.o

	fn C.v_cmdexec_poll_revents(fd int, events i16) i16
	@[c_extern]
	fn C.v_cmdexec_child_has_exited(pid i32) i32
}

// These are the same nonblocking primitives used by the compiled command
// runner. Only evaluator-owned descriptors and child identities are accepted.
fn (mut e Eval) maybe_call_runtime_process_c_builtin(fn_name string, args []Value) !MaybeValue {
	if fn_name !in ['v_cmdexec_poll_revents', 'v_cmdexec_child_has_exited', 'PeekNamedPipe'] {
		return MaybeValue{}
	}
	if e.comptime_mode {
		return error('vmeta: host process operations are not available at compile time')
	}
	$if windows {
		if fn_name != 'PeekNamedPipe' {
			return error('v.eval: POSIX process polling is unavailable on Windows')
		}
		if args.len != 6 || args[0] !is ReferenceValue || args[4] !is ReferenceValue {
			return error('v.eval: PeekNamedPipe expects an owned pipe and output pointer')
		}
		for index in [1, 2, 3, 5] {
			if e.value_as_int(args[index])! != 0 {
				return error('v.eval: PeekNamedPipe only supports querying available bytes')
			}
		}
		handle := e.reference_read(args[0] as ReferenceValue)!
		if handle !is StructValue { return error('v.eval: invalid managed process pipe handle') }
		id := int(e.value_as_int(handle.fields['__eval_process_id'] or { Value(i64(0)) })!)
		kind := e.value_as_int(handle.fields['__eval_pipe_kind'] or { Value(i64(-1)) })!
		stored := e.runtime_os_processes[id] or { return error('v.eval: process pipe is not owned by this evaluator') }
		if isnil(stored.process.wdata) || stored.process.status == .closed {
			return runtime_os_value(Value(false))
		}
		data := unsafe { &os.WProcess(stored.process.wdata) }
		pipe := match kind {
			0 { data.child_stdin_write }
			1 { data.child_stdout_read }
			2 { data.child_stderr_read }
			else { return error('v.eval: invalid process pipe kind') }
		}
		mut available := u32(0)
		// windows.h declares the count as LPDWORD, not u32*; pass it like cmdexec does.
		ok := unsafe { C.PeekNamedPipe(pipe, nil, 0, nil, voidptr(&available), nil) }
		e.reference_write(args[4] as ReferenceValue, e.adapt_value_to_type_name(Value(i64(available)), flat.source_type_u32))!
		return runtime_os_value(Value(ok))
	} $else {
		if fn_name == 'PeekNamedPipe' {
			return error('v.eval: Windows process polling is unavailable on this platform')
		}
		if args.len == 0 { return error('v.eval: ${fn_name} expects an identity') }
		identity := int(e.value_as_int(args[0])!)
		if fn_name == 'v_cmdexec_child_has_exited' {
			if !e.runtime_os_owns_pid(identity) {
				return error('v.eval: process is not owned by this evaluator')
			}
			return runtime_os_value(Value(i64(C.v_cmdexec_child_has_exited(i32(identity)))))
		}
		if args.len != 2 { return error('v.eval: process polling expects a descriptor and events') }
		if !e.runtime_os_owns_fd(identity) {
			return error('v.eval: file descriptor is not opened by this evaluator')
		}
		return runtime_os_value(Value(i64(C.v_cmdexec_poll_revents(identity, i16(e.value_as_int(args[1])!)))))
	}
}
