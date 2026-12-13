@[has_globals]
module driver

import os
import sync
import v.parser

// Normal returns release sources through the driver's defer. Diagnostics also
// call exit(), which skips defers, so retain the active owner until either path
// completes. The owner and its parser live in the compilation arena.
@[heap]
struct ParserSourceOwner {
	parser    &parser.Parser
	previous  &ParserSourceOwner = unsafe { nil }
	pid       int
	thread_id u64
}

__global active_parser_sources &ParserSourceOwner
__global parser_sources_hook_registered bool

fn track_parser_sources(p &parser.Parser) &ParserSourceOwner {
	if !parser_sources_hook_registered {
		at_exit(release_parser_sources_at_exit) or {}
		parser_sources_hook_registered = true
	}
	owner := &ParserSourceOwner{
		parser:    p
		previous:  active_parser_sources
		pid:       os.getpid()
		thread_id: sync.thread_id()
	}
	active_parser_sources = owner
	return owner
}

fn (mut owner ParserSourceOwner) release() {
	// Driver invocations finish in reverse order, including nested invocations.
	if active_parser_sources != owner {
		return
	}
	active_parser_sources = owner.previous
	mut p := owner.parser
	p.a.close_workers()
	p.release_source_texts()
}

fn release_parser_sources_at_exit() {
	for !isnil(active_parser_sources) {
		mut owner := active_parser_sources
		// A forked child or a failing worker must not dispose the calling
		// thread's parser while that thread or its workers could still use it.
		if owner.pid != os.getpid() || owner.thread_id != sync.thread_id() {
			return
		}
		owner.release()
	}
}
