import os
import os.testdata.waitpid_i32_decl

// An imported module may declare waitpid with C's own status type.
// os.debugger_present must still compile against that declaration: clang
// rejects an i64 status passed where the declaration says int pointer.
fn test_debugger_present_with_a_module_waitpid_declaration() {
	assert waitpid_i32_decl.no_child_to_reap()
	// The answer depends on the ptrace policy of the machine.
	os.debugger_present()
}
