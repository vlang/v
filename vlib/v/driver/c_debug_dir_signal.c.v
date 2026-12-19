@[has_globals]
module driver

import os
import sync.stdatomic
import time

fn C.raise(sig i32) i32

// Ctrl-C ends the compiler without running its exit handlers, so the exit hook of
// c_debug_dir_exit.v does not give a set-aside `-cg` directory back. These handlers see to
// it, for SIGINT, SIGTERM and SIGHUP, and the signal then ends the process as it would have.
//
// A handler gives nothing back itself. The build writes into the directory by path, and a
// handler does not know that the build has stopped writing: on Windows the C runtime calls it
// on a thread of its own, and on Unix a signal sent to the process is delivered to any thread
// that does not block it, which need not be the one that writes. A handler that gave the
// directory back would put the old sources where the build is still writing, and the build's
// next write of `src.c` would land in them. So the handler leaves its signal in the word of an
// armed build and returns, and the BUILD gives the directory back, at the next place where it
// can stop (v3_c_debug_dir_checkpoint), and ends by that signal. The thread that writes into
// the directory is the one that gives it back, so the two are never at the same time. The
// handler also puts back what was installed for the signal before: a second Ctrl-C does not
// wait for the build, it ends the process at once, with the directory still set aside, which
// the next `-cg` build of the output finds and keeps (see v3_set_aside_c_debug_dir).
//
// Whether the directory is to be given back depends on which executable is in place, and that
// changes at one moment: when the new executable is moved over the old one. A handler can run
// on another thread than the build, so the two agree through ONE word, changed by
// compare-and-swap only. Its low byte is the state:
//   armed        the old executable is in place: a signal is left in the word for the build,
//                which gives the directory back
//   rolling back the build is giving the directory back (a failure, a checkpoint, or the exit
//                hook); a signal waits until that is done
//   publishing   the build is putting its executable in place; a signal waits until it knows
//   setting aside the build is moving the directory in place aside and does not know yet
//                whether that worked; a signal waits until it does
//   idle         nothing is set aside for this process: a signal only ends it
// and the bits above it are the signal that waits, in every state but `idle`. A signal is
// noted and the state is left in ONE step: either the handler's swap puts its signal into the
// word before the build's swap takes the word out of that state, and the build finds it
// there, or the handler's swap fails, and it looks at the word again. A swap that fails is
// never a reason to act: whoever fails reads the word again and decides from what it is now.
//
// The directories are touched by the build only, and of the build's threads by the one that
// took the word out of `armed` (rolling back, or publishing): two rollbacks that overlapped
// undid each other. That thread is the one that set the directory aside, the one that writes
// into it: an exit on another thread (a panic there runs the exit hook on that thread) leaves
// the directory set aside (see cleanup_c_build_dir).
const c_debug_dir_idle = u64(0)
const c_debug_dir_armed = u64(1)
const c_debug_dir_publishing = u64(2)
const c_debug_dir_rolling_back = u64(3)
const c_debug_dir_setting_aside = u64(4)
const c_debug_dir_state_mask = u64(0xff)
const c_debug_dir_signal_shift = 8

// What a signal handler is to do, from the word it met.
enum CDebugDirSignalStep {
	again // the word changed meanwhile: look at it again
	end   // nothing is set aside: end the process as the signal would
	noted // the build is armed and has the signal now: it gives back and ends by it; return
	wait  // the build is publishing, rolling back or setting aside, and has the signal: return
}

__global v3_c_debug_dir_word u64
__global v3_c_debug_dir_signals_pid int
__global v3_c_debug_dir_signals_installed bool
__global v3_c_debug_dir_previous_int os.SignalHandler
__global v3_c_debug_dir_previous_term os.SignalHandler
__global v3_c_debug_dir_previous_hup os.SignalHandler

// v3_c_debug_dir_interrupted is where a build that succeeded puts the directory it replaced
// until it has removed it. A build that ended in between leaves it there, and the next `-cg`
// build of the output removes it.
fn v3_c_debug_dir_interrupted(cc_dir string) string {
	return cc_dir + '.interrupted'
}

// v3_c_debug_dir_retired is the mark beside a set-aside directory that says: this is NOT the
// sources of the executable in place any more. A build that put a new executable in place
// renames what it had set aside (to the name of something to remove); when that cannot be
// done, it leaves this mark instead, so that the directory is under the name of something to
// give back only together with the word that it is not. Everything that would give a
// set-aside directory back, or take one for the sources of the executable in place, looks
// for the mark first.
fn v3_c_debug_dir_retired(cc_dir string) string {
	return v3_c_debug_dir_set_aside(cc_dir) + '.retired'
}

// v3_c_debug_dir_is_set_aside tells whether `cc_dir` has a directory set aside that is still
// the sources of the executable in place.
fn v3_c_debug_dir_is_set_aside(cc_dir string) bool {
	return os.is_dir(v3_c_debug_dir_set_aside(cc_dir)) && !os.exists(v3_c_debug_dir_retired(cc_dir))
}

// v3_drop_retired_c_debug_dir removes a set-aside directory that was retired, and then its
// mark. It returns false while the directory or the mark is still there: the name of a
// set-aside directory cannot be used for a new one then.
fn v3_drop_retired_c_debug_dir(cc_dir string) bool {
	retired := v3_c_debug_dir_retired(cc_dir)
	if !os.exists(retired) {
		return true
	}
	set_aside := v3_c_debug_dir_set_aside(cc_dir)
	v3_remove_c_debug_dir(set_aside)
	if os.exists(set_aside) {
		return false
	}
	// the mark last: a directory under that name without its mark would be given back
	os.rm(retired) or {}
	return !os.exists(retired)
}

// v3_c_debug_dir_load reads the word.
fn v3_c_debug_dir_load() u64 {
	return stdatomic.load_u64(&v3_c_debug_dir_word)
}

// v3_c_debug_dir_swap changes the word from `from` to `to`, when it is `from`, and says
// whether it did.
fn v3_c_debug_dir_swap(from u64, to u64) bool {
	mut expected := from
	return C.atomic_compare_exchange_strong_u64(voidptr(&v3_c_debug_dir_word), &expected, to)
}

// v3_arm_c_debug_dir_signals makes an interrupt of this build give its set-aside directory
// back. Called when the directory is set aside. `state` is what the word is left at: `armed`,
// or `setting aside` while the build does not know yet whether its move of the directory
// worked (v3_end_c_debug_dir_setup follows then).
fn v3_arm_c_debug_dir_signals(state u64) {
	// a signal that still waited for an earlier build of this process is taken out of the
	// word in the step that ends that build's armed state, and raised below
	waiting := v3_take_c_debug_dir_word(c_debug_dir_armed, c_debug_dir_idle)
	stdatomic.store_u64(&v3_c_debug_dir_word, c_debug_dir_idle)
	v3_c_debug_dir_signals_pid = os.getpid()
	if !v3_c_debug_dir_signals_installed {
		v3_c_debug_dir_signals_installed = true
		v3_c_debug_dir_previous_int = v3_install_c_debug_dir_signal(.int)
		v3_c_debug_dir_previous_term = v3_install_c_debug_dir_signal(.term)
		$if !windows {
			v3_c_debug_dir_previous_hup = v3_install_c_debug_dir_signal(.hup)
		}
	}
	stdatomic.store_u64(&v3_c_debug_dir_word, state)
	if waiting > 0 {
		C.raise(i32(waiting))
	}
}

// v3_c_debug_dir_pending_signal returns the signal that waits for an armed build to give its
// directory back (0 for none). A handler puts it there (see v3_c_debug_dir_signal_step).
fn v3_c_debug_dir_pending_signal() int {
	word := v3_c_debug_dir_load()
	if word & c_debug_dir_state_mask != c_debug_dir_armed {
		return 0
	}
	return int(word >> c_debug_dir_signal_shift)
}

// v3_c_debug_dir_checkpoint is called by the build where it can stop: before and after the C
// is generated, before it starts a C compiler for the program, when a C compiler it ran has
// returned or failed, and before it moves its executable into place. When a signal waits for
// it, the build gives the directory back, which raises the signal
// (v3_end_c_debug_dir_rollback), and the process ends by it. Every exit of the build is such a
// place too: its exit hook and its failures go through cleanup_c_build_dir. It returns when no
// signal waits.
fn v3_c_debug_dir_checkpoint() {
	if v3_c_debug_dir_pending_signal() == 0 {
		return
	}
	cleanup_c_build_dir(v3_watched_c_debug_dir())
	// Here when what is installed for the signal returned instead of ending the process,
	// or when there was nothing for this thread to give back. Either way the build was
	// asked to stop, and has nothing to go on with.
	exit(1)
}

// A Windows DLL may already be at its final path when the linker returns.
// Once published, a pending signal must keep its sources. Transfer that signal
// to the publication state before the next checkpoint can roll anything back.
fn v3_c_debug_dir_after_cc(direct bool, output string, status int) {
	if direct && status == 0 && os.is_file(output) && os.file_size(output) > 0 {
		for {
			word := v3_c_debug_dir_load()
			if word & c_debug_dir_state_mask != c_debug_dir_armed {
				break
			}
			if v3_c_debug_dir_swap(word, (word & ~c_debug_dir_state_mask) | c_debug_dir_publishing) {
				// Nothing remains to move. Finish here so a later exit cannot
				// wait for its own publication or roll back the linked sources.
				v3_keep_new_c_debug_dir(v3_watched_c_debug_dir())
				break
			}
		}
	}
	v3_c_debug_dir_checkpoint()
}

// v3_raise_waiting_c_debug_dir_signal is called by the build when it has let go of the word
// and a signal had waited in it (`waiting`, 0 or less for none): the signal is raised again
// now that it can be answered. When the build is armed again by then, the handler only puts
// the signal into the word again, and the build acts on it here.
fn v3_raise_waiting_c_debug_dir_signal(waiting int) {
	if waiting <= 0 {
		return
	}
	C.raise(i32(waiting))
	v3_c_debug_dir_checkpoint()
}

// v3_end_c_debug_dir_setup is called when the build knows whether the directory in place was
// moved aside: the word goes to `next` (armed when it was, idle when the build is refused),
// and a signal that waited meanwhile is raised. It then finds what it can act on: a directory
// that is set aside, or nothing set aside at all. During the move itself it would have found
// neither, or, with the name taken by something else, the wrong thing.
fn v3_end_c_debug_dir_setup(next u64) {
	v3_raise_waiting_c_debug_dir_signal(v3_take_c_debug_dir_word(c_debug_dir_setting_aside,
		next))
}

// v3_disarm_c_debug_dir_signals is called when nothing is set aside any more: an interrupt
// then only ends the process. A publication or a rollback in progress keeps the word. A
// signal that waited for the build to give the directory back is raised: there is nothing to
// give back any more, and it ends the process.
fn v3_disarm_c_debug_dir_signals() {
	waiting := v3_take_c_debug_dir_word(c_debug_dir_armed, c_debug_dir_idle)
	if waiting > 0 {
		C.raise(i32(waiting))
	}
}

// v3_begin_c_debug_dir_publication is called before the new executable is moved into place.
// From here to v3_end_c_debug_dir_publication a signal neither gives the directory back nor
// ends the process: it waits. When a signal already waits for the build to give the directory
// back, this does not return: the build does that here, and ends by the signal, with nothing
// published.
fn v3_begin_c_debug_dir_publication() {
	for {
		match v3_c_debug_dir_publication_step(v3_c_debug_dir_load()) {
			.mine, .nobodys { return }
			.again {}
			.stop { v3_c_debug_dir_checkpoint() }
		}
	}
}

// What the build is to do before it moves its executable into place, from the word it met.
enum CDebugDirPublicationStep {
	again   // the word changed meanwhile: look at it again
	mine    // the publication has begun: v3_end_c_debug_dir_publication is to follow
	stop    // a signal waits for the build: give the directory back and end, publish nothing
	nobodys // the word is not armed: there is nothing to take
}

// v3_c_debug_dir_publication_step decides that from `word`, the word as the build read it,
// and takes the word accordingly in one swap.
fn v3_c_debug_dir_publication_step(word u64) CDebugDirPublicationStep {
	if word & c_debug_dir_state_mask != c_debug_dir_armed {
		return .nobodys
	}
	if word != c_debug_dir_armed {
		return .stop
	}
	if v3_c_debug_dir_swap(word, c_debug_dir_publishing) {
		return .mine
	}
	return .again
}

// v3_take_c_debug_dir_word ends the state `held` (publishing, rolling back, setting aside or
// armed) in one step, to `next`, and returns the signal that
// waited in the word (0 for none). It returns -1 when the word was not in that state.
fn v3_take_c_debug_dir_word(held u64, next u64) int {
	for {
		word := v3_c_debug_dir_load()
		if word & c_debug_dir_state_mask != held {
			return -1
		}
		if v3_c_debug_dir_swap(word, next) {
			return int(word >> c_debug_dir_signal_shift)
		}
	}
	return -1
}

// v3_take_c_debug_dir_publication ends the publication state in one step, to `next`, and
// returns the signal that waited in the word (0 for none). It returns -1 when the word was
// not in the publication state (no publication was begun).
fn v3_take_c_debug_dir_publication(next u64) int {
	return v3_take_c_debug_dir_word(c_debug_dir_publishing, next)
}

// What the build is to do before it gives a directory back, from the word it met.
enum CDebugDirRollbackStep {
	again   // the word changed meanwhile: look at it again
	mine    // the build has the directories now: give back, then v3_end_c_debug_dir_rollback
	busy    // another thread of the build is rolling back or publishing: wait, look again
	nobodys // nothing is set aside for this process: nothing to coordinate
}

// v3_c_debug_dir_rollback_step decides that from `word`, the word as the build read it, and
// takes the word accordingly in one swap. A signal that waited for the build in the armed
// word stays in it: v3_end_c_debug_dir_rollback raises it when the directory is back.
fn v3_c_debug_dir_rollback_step(word u64) CDebugDirRollbackStep {
	match word & c_debug_dir_state_mask {
		c_debug_dir_armed {
			waiting := word & ~c_debug_dir_state_mask
			if v3_c_debug_dir_swap(word, c_debug_dir_rolling_back | waiting) {
				return .mine
			}
			return .again
		}
		c_debug_dir_rolling_back, c_debug_dir_publishing, c_debug_dir_setting_aside {
			return .busy
		}
		else {
			return .nobodys
		}
	}
}

// v3_begin_c_debug_dir_rollback is called by the build before it removes the watched
// directory and moves back what was set aside. It returns true when the build has the
// directories (v3_end_c_debug_dir_rollback is then to follow), and false when nothing is set
// aside for this process.
fn v3_begin_c_debug_dir_rollback() bool {
	for {
		match v3_c_debug_dir_rollback_step(v3_c_debug_dir_load()) {
			.mine { return true }
			.nobodys { return false }
			.again {}
			.busy { time.sleep(10 * time.millisecond) }
		}
	}
	return false
}

// v3_end_c_debug_dir_rollback is called when the build has given the directory back, or found
// nothing to give back: the word goes to `next` (idle when nothing is set aside any more,
// armed when the watch goes on), and a signal that waited meanwhile is raised, now that it
// finds the directories at rest.
fn v3_end_c_debug_dir_rollback(next u64) {
	v3_raise_waiting_c_debug_dir_signal(v3_take_c_debug_dir_word(c_debug_dir_rolling_back,
		next))
}

// v3_retire_c_debug_dir_set_aside is called when the new executable is in place, still inside
// the publication (a signal waits): what was set aside is the sources of nothing any more,
// and must not be found under the name of something to give back when the publication is
// over. One rename does that. When the rename fails (a file in the directory is open, on
// Windows), the directory keeps its name and gets the mark that says it was retired; when
// the mark cannot be written either, the directory is removed here and now, with the signal
// still waiting. It returns what is left to remove after the publication ('' for nothing).
// A directory that could be neither renamed, marked nor removed is said aloud: it is the one
// case in which a later build that fails would give back the wrong sources.
fn v3_retire_c_debug_dir_set_aside(cc_dir string) string {
	set_aside := v3_c_debug_dir_set_aside(cc_dir)
	if !os.is_dir(set_aside) {
		return ''
	}
	interrupted := v3_c_debug_dir_interrupted(cc_dir)
	if !os.exists(interrupted) {
		os.rename(set_aside, interrupted) or {}
		if !os.exists(set_aside) {
			return interrupted
		}
	}
	os.write_file(v3_c_debug_dir_retired(cc_dir), '') or {}
	if os.exists(v3_c_debug_dir_retired(cc_dir)) {
		return set_aside
	}
	for _ in 0 .. 5 {
		v3_remove_c_debug_dir(set_aside)
		if !os.exists(set_aside) {
			return ''
		}
		time.sleep(20 * time.millisecond)
	}
	eprintln('warning: -cg could not rename, mark or remove ${set_aside}, the C sources of the executable that was just replaced. Remove it by hand: while it is there, a later -cg build of this output that fails takes it for the sources of the executable in place.')
	return ''
}

// v3_end_c_debug_dir_publication is called when the move is over. When the new executable is
// in place (`published`), the directory that was set aside belongs to nothing any more: it
// gets the name of something to remove, in one rename, so that no later moment finds it under
// the name of something to give back, and only then is it removed. When the move failed, the
// old executable is still in place and the directory is to be given back as before. A signal
// that arrived meanwhile is raised again now that it can be answered.
fn v3_end_c_debug_dir_publication(cc_dir string, published bool) {
	// What was set aside is retired BEFORE the publication is over, and by something that
	// does not depend on its removal: a signal that waited is raised as soon as the word is
	// taken, and the removal below may then never run, or may fail.
	replaced := if published { v3_retire_c_debug_dir_set_aside(cc_dir) } else { '' }
	waiting := v3_take_c_debug_dir_publication(if published {
		c_debug_dir_idle
	} else {
		c_debug_dir_armed
	})
	v3_raise_waiting_c_debug_dir_signal(waiting)
	if replaced.len > 0 {
		v3_remove_c_debug_dir(replaced)
	}
	if published {
		// a retired directory that can go now goes with its mark, and so does a mark that
		// an earlier build left for a directory that this one could rename after all
		v3_drop_retired_c_debug_dir(cc_dir)
	}
}

// v3_install_c_debug_dir_signal installs the handler for `sig` and returns what was there. A
// signal that this process was started to ignore (nohup) stays ignored: giving the directory
// back and then carrying on with the build would leave the new executable with the old sources.
fn v3_install_c_debug_dir_signal(sig os.Signal) os.SignalHandler {
	previous := os.signal_opt(sig, v3_c_debug_dir_signal) or { return unsafe { nil } }
	if voidptr(previous) == voidptr(C.SIG_IGN) {
		os.signal_opt(sig, previous) or {}
	}
	return previous
}

// v3_c_debug_dir_signal_step decides what a handler of `sig` is to do from `word`, the word
// as the handler read it, and takes the word accordingly in one swap. When the word is not
// `word` any more, nothing is taken and nothing is decided: `.again`. It does nothing but
// that swap: a handler can have interrupted this process anywhere, in the allocator too.
fn v3_c_debug_dir_signal_step(word u64, sig int) CDebugDirSignalStep {
	state := word & c_debug_dir_state_mask
	if state == c_debug_dir_idle {
		return .end
	}
	// Armed: the build may be writing into the directory, on this thread or on another. It
	// finds this signal at its next checkpoint, gives the directory back, and raises it.
	// Publishing, rolling back, setting aside: the build is moving its executable into place
	// and does not know yet which sources belong to the one that will be there; or it is
	// giving the directory back, or moving it aside, and the directories are in between. It
	// takes this signal out of the word when it is done, and raises it.
	// A signal that is already in the word is replaced: the build ends by one of them.
	if !v3_c_debug_dir_swap(word, state | (u64(sig) << c_debug_dir_signal_shift)) {
		return .again
	}
	return if state == c_debug_dir_armed { .noted } else { .wait }
}

// v3_c_debug_dir_previous_handler returns what was installed for `sig` before these handlers.
fn v3_c_debug_dir_previous_handler(sig os.Signal) os.SignalHandler {
	return match sig {
		.int { v3_c_debug_dir_previous_int }
		.term { v3_c_debug_dir_previous_term }
		else { v3_c_debug_dir_previous_hup }
	}
}

// v3_c_debug_dir_signal_returns is the end of a handler that goes back into the build with its
// signal waiting in the word. The build goes on to the place where it answers the signal, and
// may print on the way to what is not read any more: a Ctrl-C that reaches a whole pipeline
// ends the reader too. A broken pipe must not end the build before it has given the directory
// back, so from here its writes to one fail, and it goes on. (The process is ending by the
// signal that waits: nothing later depends on what a broken pipe does.)
fn v3_c_debug_dir_signal_returns(saved_errno int) {
	$if !windows {
		unsafe { C.signal(i32(os.Signal.pipe), voidptr(C.SIG_IGN)) }
	}
	C.errno = saved_errno
}

fn v3_c_debug_dir_signal(sig os.Signal) {
	// A handler that returns goes back into what it interrupted, which may be about to read
	// errno; os.signal_opt clears it.
	saved_errno := C.errno
	mut step := CDebugDirSignalStep.end
	// A forked child must not answer for the build that started it: there a signal only ends.
	if os.getpid() == v3_c_debug_dir_signals_pid {
		step = .again
		for step == .again {
			step = v3_c_debug_dir_signal_step(v3_c_debug_dir_load(), int(sig))
		}
	}
	if step == .noted {
		// The build ends the process by this signal once the directory is back. Until then
		// the signal has what was installed before: a second one does not wait for the build.
		os.signal_opt(sig, v3_c_debug_dir_previous_handler(sig)) or {}
		v3_c_debug_dir_signal_returns(saved_errno)
		return
	}
	if step == .wait {
		$if windows {
			// the C runtime has put the default back before calling this
			os.signal_opt(sig, v3_c_debug_dir_signal) or {}
		}
		v3_c_debug_dir_signal_returns(saved_errno)
		return
	}
	// End as the signal would have ended the process: what was installed before, raised again.
	os.signal_opt(sig, v3_c_debug_dir_previous_handler(sig)) or {}
	C.raise(i32(sig))
}
