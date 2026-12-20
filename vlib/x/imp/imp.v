module imp

import hash
import os
import time

// Check selects how a flow decides whether it can be skipped.
pub enum Check {
	mtime // skip when every output is newer than every input
	hash  // skip when inputs and set flags match the last successful run
	none  // never skip
}

// AutoFlow names a flow generated from the context targets.
pub enum AutoFlow {
	clean // deletes the targets
	run   // executes the single target
}

// FlowFn is the body of a flow. Returning an error stops the build.
pub type FlowFn = fn (self Flow) !

// FlowDep is a hook on a flow. By default a hook is tied to its flow doing
// work, and is left out when the flow is skipped. A required hook always runs.
// A required pre hook runs ahead of the skip check, and can affect its result.
pub struct FlowDep {
pub:
	id       string @[required]
	required bool
}

// Dep declares an explicit dependency on a file or on a flow. A `path` adds an
// input to the skip check and links the flow producing it. An `id` links a flow
// directly without a shared path. An `after` flow is order-only: it runs first,
// but changes in it do not defeat the skip check.
@[params]
pub struct Dep {
pub:
	path  string
	id    string
	after string
}

// Flag is a boolean `--id` command line switch, declared by the flows reading
// it. It may appear anywhere on the command line, and reaches a declaring flow
// even when that flow only runs as a dependency. A set flag defeats the skip
// check of a declaring flow, as mtimes cannot tell that the flag changes output.
@[params]
pub struct Flag {
pub:
	id   string @[required]
	help string
}

// system_args runs a program with literal arguments and inherited standard
// streams. Unlike `os.system_args`, a failure is an error, so that propagating
// it with `!` fails the flow.
pub fn system_args(args []string) ! {
	code := os.system_args(args)
	if code != 0 {
		name := args[0] or { return error('no program to run') }
		return error(if code < 0 {
			'could not start `${name}`'
		} else {
			'`${name}` exited with status ${code}'
		})
	}
}

// Flow is a unit of work. It is also the parameter struct of `add_flow`.
@[params]
pub struct Flow {
pub:
	id      string @[required]
	name    string // display name, derived from the id when unset
	help    string
	cmd     string   // command identity; bump when the body changes, to defeat skips
	takes   []string // input files and directories
	deps    []Dep    // explicit dependencies, beyond those inferred from takes
	gives   []string // output files and directories
	depfile string   // write discovered inputs here in Makefile depfile syntax
	restat  bool     // restore output mtimes when the body rewrote identical content
	check   Check = .mtime
	pre     []FlowDep // hooks run before this flow
	post    []FlowDep // hooks run after this flow
	flags   []Flag    // command line switches this flow reads with `flag`
	flow    FlowFn @[required]
mut:
	enabled      []string // the flags set on the command line
	script_flags []string // the ids declared with `Context.flag`
	removes      []string // files the flow deletes, so a dry run can plan them
}

// flag reports whether `--id` was given. Reading a flag declared neither by the
// flow nor by `Context.flag` is a mistake in the build script.
pub fn (f Flow) flag(id string) bool {
	if !f.flags.any(it.id == id) && id !in f.script_flags {
		panic('imp: flow `${f.id}` did not declare flag `${id}`')
	}
	return id in f.enabled
}

// display_name returns the name shown to the user.
pub fn (f Flow) display_name() string {
	return if f.name == '' { f.id } else { f.name }
}

// Context holds the targets, flows and flags of a build script.
pub struct Context {
pub mut:
	cache_dir string = default_cache_dir // where flow state is kept, relative to the working directory
mut:
	targets  []string
	flows    []Flow
	autos    []AutoFlow
	defaults []string
	enabled  []string
	flags    []Flag
	planned  []string // outputs a dry run would update, carried between passes
	dry_run  bool     // print the plan without running bodies or writing state
	verbose  bool     // print each flow's inputs and outputs
	ran      int
	skipped  int
	failed   int
	tool_key string = tool_identity(os.executable()) // identity of the running build program
}

// new returns an empty build context.
pub fn new() Context {
	return Context{}
}

// tool_identity returns a digest of the build program at `exe`. Rebuilding the
// script or upgrading the compiler changes it, so that a flow cannot be skipped
// on the strength of its inputs alone when the program that produces the
// output has changed. The invoked name is not enough: a tool found through
// PATH does not exist in the project directory, so callers pass the resolved
// executable. Size and whole-second mtime are not enough either: a rebuild can
// replace an executable with different contents at the same path in the same
// second, so the identity hashes the contents themselves. A missing or
// unreadable executable gets an unstable identity, making every later run miss
// the cache rather than trust a stale one.
fn tool_identity(exe string) string {
	if exe == '' || !os.exists(exe) {
		return 'unstable ${time.now().unix_nano()}'
	}
	content := os.read_file(exe) or {
		return 'unstable ${time.now().unix_nano()}'
	}
	content_hash := hash.sum64_string(content, 0).hex_full()
	return hash.sum64_string('${@VHASH}\n${exe}\n${content_hash}', 0).hex_full()
}

// identity returns the part of a flow's cache key that comes from the build
// program and the flow's own command declaration, rather than from its inputs.
fn (c &Context) identity(f Flow) string {
	return '${c.tool_key}\n${f.cmd}'
}

// add_target registers a build product, for the auto flows to act on.
pub fn (mut c Context) add_target(path string) {
	c.targets << path
}

// add_flow registers a flow. A duplicate id is a mistake in the build script.
pub fn (mut c Context) add_flow(flow Flow) {
	if c.flows.any(it.id == flow.id) {
		panic('imp: duplicate flow id `${flow.id}`')
	}
	c.flows << flow
}

// flag declares a script-level flag and reports whether it was given. It can
// be called before any flow exists, so the answer may shape the build itself,
// like the name of a target. Unlike a flag on a flow, it never defeats a skip.
pub fn (mut c Context) flag(flag Flag) bool {
	c.flags << flag
	return '--${flag.id}' in os.args[1..]
}

// add_auto_flow requests a flow generated from the targets. The flow is
// generated by `flow()`, so targets may be added after this call.
pub fn (mut c Context) add_auto_flow(kind AutoFlow) {
	c.autos << kind
}

// default sets the flows executed when the user names none. It must be called
// before `flow()`, which does not return control to the script on failure.
pub fn (mut c Context) default(ids []string) {
	c.defaults = ids
}

// flow executes the flows named on the command line, or the defaults. Given
// `help`, `-h` or `--help` first, it prints the flows and flags instead, unless
// the script has a flow called help, which then runs. `-n`/`--dry-run` prints
// the flows that would run without changing files, `-v`/`--verbose` shows each
// flow's inputs and outputs, and either adds a summary. On failure it reports
// the error and exits with status 1.
pub fn (mut c Context) flow() {
	c.resolve_auto_flows()
	c.execute(os.args[1..]) or {
		c.print_summary()
		eprintln('imp: ${err.msg()}')
		exit(1)
	}
	c.print_summary()
}

// print_summary reports what the build did, when the user asked for the extra
// detail carried by dry-run or verbose mode.
pub fn (c &Context) print_summary() {
	if c.dry_run || c.verbose {
		println('summary: ${c.ran} run, ${c.skipped} skipped, ${c.failed} failed')
	}
}

// resolve_auto_flows turns the requested auto flows into ordinary flows.
// A library cannot fail at the script's compile time, because targets are only
// known at runtime. This panics before any flow has executed instead.
fn (mut c Context) resolve_auto_flows() {
	targets := c.targets.clone()
	for kind in c.autos {
		match kind {
			.clean {
				c.add_flow(
					id:      'clean'
					help:    'delete the targets'
					check:   .none
					removes: targets
					flow:    fn [targets] (_ Flow) ! {
						for target in targets {
							remove(target)!
						}
					}
				)
			}
			.run {
				if targets.len != 1 {
					panic('imp: the run flow needs exactly one target, got ${targets.len}')
				}
				target := targets[0]
				c.add_flow(
					id:    'run'
					help:  'execute the target'
					takes: [target]
					check: .none
					flow:  fn [target] (_ Flow) ! {
						system_args([os.abs_path(target)])!
					}
				)
			}
		}
	}
	c.autos = []
}

// execute parses the command line arguments and runs the flows they name.
fn (mut c Context) execute(args []string) ! {
	c.dry_run = false
	c.verbose = false
	c.planned.clear()
	mut argv := []string{}
	for arg in args {
		// Keep existing build scripts in control of their declared flags.
		if arg.starts_with('--') && c.declares_flag(arg[2..]) {
			argv << arg
		} else if arg in ['-n', '--dry-run'] {
			c.dry_run = true
		} else if arg in ['-v', '--verbose'] {
			c.verbose = true
		} else if arg.starts_with('--cache-dir=') {
			c.cache_dir = arg['--cache-dir='.len..]
		} else {
			argv << arg
		}
	}
	if c.cache_dir == '' {
		return error('cache directory cannot be empty')
	}
	if argv.len > 0 && argv[0] in ['help', '-h', '--help'] {
		if !c.flows.any(it.id == 'help') {
			c.print_help()
			return
		}
		// a flow called help replaces the generated help, however it is asked for
		argv[0] = 'help'
	}
	c.enabled = argv.filter(it.starts_with('--')).map(it.all_after('--'))
	for id in c.enabled {
		if !c.declares_flag(id) {
			return error('unknown flag `--${id}`')
		}
	}
	named := argv.filter(!it.starts_with('--'))
	ids := if named.len > 0 { named } else { c.defaults }
	if ids.len == 0 {
		return error('no flow given and no default flow set')
	}
	what := if named.len > 0 { 'flow' } else { 'default flow' }
	for id in ids {
		c.find(id) or { return error('unknown ${what} `${id}`') }
	}
	c.validate()!
	for id in ids {
		// each requested flow is its own pass, so `clean run` rechecks build
		mut pass := Pass{ planned: c.planned.clone() }
		c.visit(id, [], mut pass) or {
			c.add_pass(&pass)
			return err
		}
		c.drain(mut pass) or {
			c.add_pass(&pass)
			return err
		}
		c.add_pass(&pass)
	}
}

fn (c &Context) declares_flag(id string) bool {
	return c.flags.any(it.id == id) || c.flows.any(it.flags.any(it.id == id))
}

// add_pass keeps the progress of a pass, including a failing one. Errors leave
// the pass before its counters are folded in, so this is called on both paths.
fn (mut c Context) add_pass(pass &Pass) {
	c.ran += pass.ran
	c.skipped += pass.skipped
	c.failed += pass.failed
	c.planned = pass.planned.clone()
}

// print_help lists the flows with their flags, then the script-level flags.
fn (c &Context) print_help() {
	width := arrays_max_len(c.flows.map(it.label()))
	println('usage: ${os.file_name(os.args[0])} [flow...]\n')
	for f in c.flows {
		marker := if f.id in c.defaults { ' (default)' } else { '' }
		padding := ' '.repeat(width - f.label().len)
		println('  ${f.label()}${padding}  ${f.help}${marker}'.trim_right(' '))
		for flag in f.flags {
			println('    --${flag.id}  ${flag.help}'.trim_right(' '))
		}
	}
	c.print_script_flags()
}

// label is the help entry of a flow: its display name, plus the id to call it
// by when the two differ.
fn (f Flow) label() string {
	return if f.display_name() == f.id { f.id } else { '${f.display_name()} [${f.id}]' }
}

// arrays_concat returns the items of `a` followed by those of `b`.
fn arrays_concat(a []string, b []string) []string {
	mut all := a.clone()
	all << b
	return all
}

// arrays_max_len returns the length of the longest string in `items`.
fn arrays_max_len(items []string) int {
	mut max := 0
	for item in items {
		if item.len > max {
			max = item.len
		}
	}
	return max
}

// print_script_flags lists the flags declared with `Context.flag`.
fn (c &Context) print_script_flags() {
	if c.flags.len > 0 {
		println('\nflags:')
	}
	for flag in c.flags {
		println('  --${flag.id}  ${flag.help}'.trim_right(' '))
	}
}

// find returns the flow called `id`, or an error if there is none.
fn (c &Context) find(id string) !Flow {
	for f in c.flows {
		if f.id == id {
			return f
		}
	}
	return error('unknown flow `${id}`')
}

// dep_inputs returns the paths of `f` that take part in its skip check: its
// declared inputs plus the paths of explicit path dependencies. An order-only
// path is deliberately absent: it controls sequencing, not freshness.
fn dep_inputs(f Flow) []string {
	mut inputs := f.takes.clone()
	for dep in f.deps {
		if dep.path != '' {
			inputs << dep.path
		}
	}
	return inputs
}

// producers returns the flows that must run before `flow`. Besides flows
// inferred from overlapping paths, this includes explicit path and id
// dependencies, including order-only ones.
fn (c &Context) producers(flow Flow) []string {
	mut ids := []string{}
	inputs := all_inputs(flow, c.cache_dir)
	for other in c.flows {
		if other.id == flow.id {
			continue
		}
		if inputs.any(overlaps_any(it, other.gives)) {
			ids << other.id
			continue
		}
		for dep in flow.deps {
			if dep.after == other.id || dep.id == other.id
				|| (dep.path != '' && overlaps_any(dep.path, other.gives)) {
				ids << other.id
				break
			}
		}
	}
	return ids
}

// overlaps_any reports whether `path` overlaps any of `others`.
fn overlaps_any(path string, others []string) bool {
	return others.any(paths_overlap(path, it))
}

// is_plain_name excludes directory references, separators and Windows drive prefixes.
fn is_plain_name(path string) bool {
	return path != '' && path != '.' && path != '..' && !path.contains_any(r'/\:')
}

// paths_overlap reports whether the paths are equal or one contains the other.
fn paths_overlap(a string, b string) bool {
	if a == b {
		return true
	}
	// Distinct names in the same directory cannot contain one another.
	if is_plain_name(a) && is_plain_name(b) {
		return false
	}
	x, y := path_key(a), path_key(b)
	return contains_path(x, y) || contains_path(y, x)
}

// plans_input reports whether a dry run has already scheduled an update to a
// path this flow reads. The filesystem still shows the old file, so an ordinary
// skip check would disagree with the real build.
fn (pass &Pass) plans_input(path string) bool {
	return pass.planned.any(paths_overlap(it, path))
}

// path_key is the absolute, normalised form of `path`, so that relative and
// absolute spellings of the same file compare equal.
fn path_key(path string) string {
	return os.norm_path(os.abs_path(path))
}

// contains_path reports whether `child` is `parent` or lies under it. Both must
// come from `path_key`.
fn contains_path(parent string, child string) bool {
	return child == parent || child.starts_with(parent.trim_right(os.path_separator) +
		os.path_separator)
}

// validate rejects unknown hooks and dependency cycles before anything runs.
// Post hooks cannot form a cycle, since they start once their flow is done.
fn (c &Context) validate() ! {
	for f in c.flows {
		c.check_hooks(f, 'pre', f.pre)!
		c.check_hooks(f, 'post', f.post)!
		for dep in f.deps {
			for id in [dep.id, dep.after] {
				if id != '' && !c.flows.any(it.id == id) {
					return error('flow `${f.id}` has unknown dependency `${id}`')
				}
			}
		}
	}
	mut state := map[string]int{} // 1: on the current path, 2: finished
	for f in c.flows {
		c.check_cycle(f, mut state)!
	}
}

// check_hooks fails on a hook of `f` that names no flow, saying where it is.
fn (c &Context) check_hooks(f Flow, kind string, hooks []FlowDep) ! {
	for hook in hooks {
		if !c.flows.any(it.id == hook.id) {
			return error('flow `${f.id}` has unknown ${kind} hook `${hook.id}`')
		}
	}
}

// check_cycle walks what `f` runs ahead of itself, and fails on a cycle.
fn (c &Context) check_cycle(f Flow, mut state map[string]int) ! {
	if state[f.id] == 2 {
		return
	}
	if state[f.id] == 1 {
		return error('dependency cycle through flow `${f.id}`')
	}
	state[f.id] = 1
	for hook in f.pre {
		c.check_cycle(c.find(hook.id)!, mut state)!
	}
	for id in c.producers(f) {
		c.check_cycle(c.find(id)!, mut state)!
	}
	state[f.id] = 2
}

// FlowState tracks a flow within one pass.
enum FlowState {
	pending
	active // started, waiting on its dependencies or body
	ran    // body finished or skipped, so its outputs are ready; post work pending
	done   // post hooks finished as well, with their own post hooks
}

// Step is an item of a hook sequence: a flow to visit, or, when `finish` is
// set, the point at which the post work of the flow `id` is complete.
struct Step {
	id     string
	finish bool
}

// visits returns the steps visiting the flows `ids`, in order.
fn visits(ids []string) []Step {
	return ids.map(Step{
		id: it
	})
}

// finish_index returns the position of the finish step of `id`, or -1.
fn finish_index(steps []Step, id string) int {
	for i, step in steps {
		if step.finish && step.id == id {
			return i
		}
	}
	return -1
}

// finish_after_work keeps the work of a post-hook cycle ahead of every finish
// step in it, so that outside waiters cannot observe a partly completed cycle.
fn finish_after_work(steps []Step) []Step {
	mut work := []Step{}
	mut finishes := []Step{}
	for step in steps {
		if step.finish {
			finishes << step
		} else {
			work << step
		}
	}
	work << finishes
	return work
}

// Pass is the progress of one requested flow and everything it pulls in.
struct Pass {
mut:
	ran      int
	skipped  int
	failed   int
	planned  []string // outputs a dry run would update, so consumers cannot skip
	state    map[string]FlowState
	stack    []string            // the active flows, outermost first
	deferred map[string][][]Step // sequences waiting for the body of an active flow
	waiting  map[string][][]Step // sequences waiting for the post work of a flow
	order    []string            // the flows in `waiting`, by when they were first waited for
}

// park holds `steps` back until the body (`body` set) or the post work of the
// flow `id` is complete.
fn (mut pass Pass) park(id string, steps []Step, body bool) {
	if body {
		mut queued := pass.deferred[id] or { [][]Step{} }
		queued << steps
		pass.deferred[id] = queued
	} else {
		if id !in pass.order {
			pass.order << id
		}
		mut queued := pass.waiting[id] or { [][]Step{} }
		queued << steps
		pass.waiting[id] = queued
	}
}

// visit runs a flow and everything it needs, at most once per pass, then the
// steps in `then`, which come after its post work.
fn (c &Context) visit(id string, then []Step, mut pass Pass) ! {
	match pass.state[id] {
		.done {
			c.sequence(then, mut pass)!
			return
		}
		.ran {
			// the outputs are ready, which is all a dependency needs, but what comes
			// after the post work waits for it: the post work completes at its finish
			// step, which is held back, not scheduled yet, or further up the stack.
			end := finish_index(then, id)
			if end >= 0 {
				// A post-hook cycle led back here. Its work can carry on, but none of
				// its flows can release outside waiters before all that work finishes.
				mut steps := finish_after_work(then[..end + 1])
				steps << then[end + 1..]
				c.sequence(steps, mut pass)!
			} else if then.len > 0 {
				pass.park(id, then, false)
			}
			return
		}
		.active {
			// validate rejects pre and producer cycles, and post hooks reaching an
			// active flow are deferred, so this is a bug in imp
			return error('flow `${id}` was reached while still running')
		}
		.pending {}
	}
	pass.state[id] = .active
	pass.stack << id
	post := c.run(c.find(id)!, mut pass)!
	pass.stack.pop()
	// the outputs are ready now, so hooks that need them, including this flow's
	// own post hooks, run instead of waiting for the post hooks to finish
	pass.state[id] = .ran
	// hooks of earlier flows first, as they were waiting for this body only
	deferred := pass.deferred[id] or { [][]Step{} }
	pass.deferred.delete(id)
	for steps in deferred {
		c.sequence(steps, mut pass)!
	}
	mut steps := visits(post)
	steps << Step{
		id:     id
		finish: true
	}
	steps << then
	c.sequence(steps, mut pass)!
}

// sequence runs steps in order, each hook with its own post hooks before the
// next. A hook needing a flow whose body has not run yet, like the flow that
// pulled in the hook's owner, waits for that body, and the steps after it wait
// too.
fn (c &Context) sequence(steps []Step, mut pass Pass) ! {
	if steps.len == 0 {
		return
	}
	if steps[0].finish {
		c.finish(steps[0].id, mut pass)!
		c.sequence(steps[1..], mut pass)!
		return
	}
	mut seen := map[string]bool{}
	waits := c.first_active(steps[0].id, pass, mut seen)
	if waits < 0 {
		c.visit(steps[0].id, steps[1..], mut pass)!
		return
	}
	// queued as a whole and checked again once that body has run, as a later
	// hook may need a flow further out
	pass.park(pass.stack[waits], steps, true)
}

// finish marks the post work of a flow complete, and runs what waited for it.
fn (c &Context) finish(id string, mut pass Pass) ! {
	pass.state[id] = .done
	waiting := pass.waiting[id] or { [][]Step{} }
	pass.waiting.delete(id)
	for steps in waiting {
		c.sequence(steps, mut pass)!
	}
}

// drain runs the sequences still waiting at the end of a pass. Every body has
// run by then, so they can only wait for each other, through a cycle of post
// hooks. Each round joins one cycle's work into a sequence before its finish
// steps, leaving outside continuations waiting for those steps.
fn (c &Context) drain(mut pass Pass) ! {
	for pass.waiting.len > 0 {
		id := pass.cycle_start()
		steps := pass.cycle_steps(id)!
		if steps.len == 0 {
			// No finish step is held for this flow, so it has no remaining work.
			c.finish(id, mut pass)!
		} else {
			c.sequence(steps, mut pass)!
		}
	}
}

// finish_holders maps each queued finish step to the flow it is waiting for.
fn (pass &Pass) finish_holders() map[string]string {
	mut holder := map[string]string{}
	for id, queued in pass.waiting {
		for steps in queued {
			for step in steps {
				if step.finish {
					holder[step.id] = id
				}
			}
		}
	}
	return holder
}

// cycle_steps takes the cyclic continuations selected by `cycle_start`, keeping
// their work in the order of breaking that cycle at `id`. Their finish steps all
// follow the work; any suffix outside the cycle still waits for its own owner.
fn (mut pass Pass) cycle_steps(id string) ![]Step {
	holder := pass.finish_holders()
	if id !in holder {
		return []Step{}
	}
	mut cycle := []string{}
	mut member := id
	for {
		cycle << member
		member = holder[member] or { return error('post work cycle has no finish for `${member}`') }
		if member == id {
			break
		}
	}
	mut steps := []Step{}
	// Finishing a member releases the preceding member in this holder walk.
	for i := cycle.len - 1; i >= 0; i-- {
		owner := cycle[i]
		waits_for := holder[owner]
		mut queued := pass.waiting[waits_for] or { [][]Step{} }
		mut index := -1
		mut end := -1
		for j, continuation in queued {
			end = finish_index(continuation, owner)
			if end >= 0 {
				index = j
				break
			}
		}
		if index < 0 {
			return error('post work cycle lost the finish of `${owner}`')
		}
		continuation := queued[index]
		queued.delete(index)
		if queued.len == 0 {
			pass.waiting.delete(waits_for)
		} else {
			pass.waiting[waits_for] = queued
		}
		steps << continuation[..end + 1]
		if end + 1 < continuation.len {
			pass.park(owner, continuation[end + 1..], false)
		}
	}
	return finish_after_work(steps)
}

// cycle_start returns the flow waited for first among a cycle of flows whose
// post work waits for each other. `waiting` must not be empty.
fn (pass &Pass) cycle_start() string {
	holder := pass.finish_holders()
	waited := pass.order.filter(it in pass.waiting)
	// following the holders from any flow leads into a cycle
	// each step adds a flow to the path or ends the walk, so it always ends
	mut path := []string{}
	mut id := waited[0]
	for id !in path {
		path << id
		id = holder[id] or {
			// not held, so not waiting on anything: complete it as it is
			return id
		}
	}
	// the cycle is the end of the path, from the flow met twice
	start := path.index(id)
	for flow in waited {
		if path.index(flow) >= start {
			return flow
		}
	}
	return id
}

// first_active returns the stack index of the outermost active flow that `id`
// would run ahead of itself, or -1 if there is none.
fn (c &Context) first_active(id string, pass &Pass, mut seen map[string]bool) int {
	if seen[id] || pass.state[id] in [.ran, .done] {
		return -1
	}
	seen[id] = true
	if pass.state[id] == .active {
		return pass.stack.index(id)
	}
	f := c.find(id) or { return -1 }
	mut first := -1
	for dep in arrays_concat(f.pre.map(it.id), c.producers(f)) {
		i := c.first_active(dep, pass, mut seen)
		if i >= 0 && (first < 0 || i < first) {
			first = i
		}
	}
	return first
}

// run executes the pre hooks, dependencies and body of a flow that is now
// active, and returns the post hooks to schedule once its outputs are ready.
fn (c &Context) run(f Flow, mut pass Pass) ![]string {
	for hook in f.pre.filter(it.required) {
		c.visit(hook.id, [], mut pass)!
	}
	for dep in c.producers(f) {
		c.visit(dep, [], mut pass)!
	}
	// checked here and not earlier: a required pre hook or a dependency may
	// have just removed or rebuilt the outputs
	digest := if f.check == .hash { c.digest(f) } else { '' }
	dirty := if f.check == .none { '' } else { dirty_path(f, c.cache_dir) }
	skip := f.check != .none && !os.exists(dirty) && deps_state_available(f, c.cache_dir)
		&& (pass.planned.len == 0 || (!all_inputs(f, c.cache_dir).any(pass.plans_input(it))
			&& !f.gives.any(pass.plans_input(it))))
		&& match f.check {
			.mtime {
				!f.flags.any(it.id in c.enabled) && mtime_can_skip(f, c.cache_dir) && c.identity_unchanged(f)
			}
			.hash { is_unchanged(f, digest, c.cache_dir) }
			.none { false }
		}
	if skip {
		println('>> ${f.display_name()} (skip)')
		pass.skipped++
		return f.post.filter(it.required).map(it.id)
	}
	for hook in f.pre.filter(!it.required) {
		c.visit(hook.id, [], mut pass)!
	}
	if c.verbose {
		eprintln('  takes: ${f.takes.join(', ')}')
		eprintln('  gives: ${f.gives.join(', ')}')
	}
	if c.dry_run {
		// report the plan, but leave the file system and all state untouched;
		// consumers must still see the producer's planned output as stale
		println('>> ${f.display_name()} (would run)')
		pass.ran++
		pass.planned << f.gives.clone()
		// a flow that deletes its outputs must invalidate them for consumers too
		pass.planned << f.removes.clone()
		return f.post.map(it.id)
	}
	println('>> ${f.display_name()}')
	pass.ran++
	c.run_body(f, digest, dirty) or {
		pass.failed++
		return err
	}
	return f.post.map(it.id)
}

// run_body includes the state changes so their failures count in the summary.
fn (c &Context) run_body(f Flow, digest string, dirty string) ! {
	stamps := if f.restat { snapshot_outputs(f.gives) } else { []OutputStamp{} }
	// taken before the body, which may rewrite its own inputs
	input_identity := if f.restat && f.check == .mtime && f.depfile == '' {
		inputs_digest(f, c.cache_dir)
	} else {
		''
	}
	if f.check != .none {
		// marked first, so that a failed or interrupted run, which may have left
		// newer or partial outputs, is never mistaken for a good one
		os.mkdir_all(os.dir(dirty))!
		os.write_file(dirty, '')!
		if f.restat {
			os.rm(restat_path(f, c.cache_dir)) or {}
		}
	}
	runnable := Flow{
		...f
		enabled:      c.enabled
		script_flags: c.flags.map(it.id)
	}
	f.flow(runnable) or {
		return error('flow `${f.id}` failed: ${err.msg()}')
	}
	for path in f.gives {
		if !os.exists(path) {
			return error('flow `${f.id}` did not produce `${path}`')
		}
	}
	if f.depfile != '' {
		// store what the tool discovered, so that later runs can check it before
		// deciding to skip. A missing depfile after success is a script mistake.
		paths := parse_depfile(f.depfile) or {
			return error('flow `${f.id}` has a bad depfile: ${err.msg()}')
		}
		os.mkdir_all(os.dir(deps_path(f, c.cache_dir)))!
		os.write_file(deps_path(f, c.cache_dir), paths.join('\n'))!
	}
	if f.restat {
		restore_outputs(stamps)
		if f.check == .mtime {
			// The first depfile may introduce inputs absent from the pre-run snapshot.
			identity := if f.depfile == '' { input_identity } else { inputs_digest(f, c.cache_dir) }
			write_restat_stamp(f, identity, c.cache_dir)
		}
	}
	if f.check == .hash {
		mut stamp_digest := digest
		if f.depfile != '' {
			// the first run discovers inputs that were absent from the key above;
			// store a digest that already includes them so the next run can skip
			stamp_digest = c.digest(f)
		}
		os.mkdir_all(os.dir(stamp_path(f, c.cache_dir)))!
		os.write_file(stamp_path(f, c.cache_dir), stamp_digest)!
	}
	if f.check == .mtime {
		os.mkdir_all(os.dir(identity_path(f, c.cache_dir)))!
		os.write_file(identity_path(f, c.cache_dir), c.identity(f))!
	}
	if f.check != .none {
		os.rm(dirty)!
	}
}

// OutputStamp remembers a file's content and mtime so that restat can undo a
// rewrite that did not actually change the file.
struct OutputStamp {
	path  string
	mtime i64
	hash  string
}

// snapshot_outputs records the files in `paths` that exist and are regular
// files. Directories and symlinks are left to the flow that owns them: the
// path itself is checked without following links, so a link target is never
// read.
fn snapshot_outputs(paths []string) []OutputStamp {
	mut stamps := []OutputStamp{}
	for path in paths {
		if os.is_link(path) || !os.exists(path) || is_real_dir(path) {
			continue
		}
		bytes := os.read_bytes(path) or { continue }
		stamps << OutputStamp{
			path:  path
			mtime: os.file_last_mod_unix(path)
			hash:  hash.sum64(bytes, 0).hex_full()
		}
	}
	return stamps
}

// restore_outputs puts back the mtimes of files whose content is unchanged.
// Downstream mtime flows then see no change and can still skip. Failure to set
// a timestamp is not a build failure: the output itself is correct.
fn restore_outputs(stamps []OutputStamp) {
	now := int(time.now().unix())
	for stamp in stamps {
		// revalidated without following links: an output replaced by a
		// symlink or a directory is no longer an eligible regular file, so
		// its (possibly new) target must keep its own mtime.
		if os.is_link(stamp.path) || is_real_dir(stamp.path) {
			continue
		}
		bytes := os.read_bytes(stamp.path) or { continue }
		if hash.sum64(bytes, 0).hex_full() != stamp.hash {
			continue
		}
		os.utime(stamp.path, now, int(stamp.mtime)) or {}
	}
}

// restat_path records a successful restat run of an mtime flow. Restoring an
// output's mtime also restores the timestamp the producer's own skip check
// reads, so without this record the producer runs again on every invocation
// whenever an input was newer than the restored output. The record lets it
// skip while downstream flows still see the old mtime.
fn restat_path(f Flow, cache_dir string) string {
	return state_file('restat', f, cache_dir)
}

fn restat_output_hashes(f Flow) ?[]string {
	mut hashes := []string{}
	for path in f.gives {
		if os.is_link(path) || is_real_dir(path) || !os.exists(path) {
			return none
		}
		bytes := os.read_bytes(path) or { return none }
		hashes << hash.sum64(bytes, 0).hex_full()
	}
	return hashes
}

fn write_restat_stamp(f Flow, input_identity string, cache_dir string) {
	hashes := restat_output_hashes(f) or { return }
	mut lines := [input_identity]
	lines << hashes
	os.mkdir_all(os.dir(restat_path(f, cache_dir))) or {}
	os.write_file(restat_path(f, cache_dir), lines.join('\n')) or {}
}

// mtime_can_skip requires a stamp for regular restatted outputs even when
// a later edit has made their timestamps newer than every input.
fn mtime_can_skip(f Flow, cache_dir string) bool {
	if f.restat && !f.gives.any(os.is_link(it) || is_real_dir(it)) {
		return restat_up_to_date(f, cache_dir)
	}
	return is_up_to_date(f, cache_dir)
}

// restat_up_to_date checks the last successful restat run.
// Both the input identity and every output's content
// must match the last successful run, so a changed input or output still runs.
fn restat_up_to_date(f Flow, cache_dir string) bool {
	if f.gives.len == 0 || all_inputs(f, cache_dir).any(!os.exists(it)) || f.gives.any(!os.exists(it)) {
		return false
	}
	data := os.read_file(restat_path(f, cache_dir)) or { return false }
	lines := data.split('\n')
	if lines.len != 1 + f.gives.len {
		return false
	}
	if lines[0] != inputs_digest(f, cache_dir) {
		return false
	}
	current := restat_output_hashes(f) or { return false }
	for i, h in current {
		if h != lines[i + 1] {
			return false
		}
	}
	return true
}

// default_cache_dir holds flow state between runs, relative to the working
// directory. It is never an input, or keeping state would itself be a change.
const default_cache_dir = '.imp'

// state_file names the file of a flow under a subdirectory of `cache_dir`. Bytes
// of the id other than lowercase letters, digits, `-` and `_` are percent-encoded,
// so that distinct ids never share a file, even on a case-insensitive file system.
// A name longer than `max_state_name` is cut short and ends in `+` and a digest
// of the whole id instead, as file systems limit the length of a name, commonly
// to 255 bytes. Encoding never produces `+`, so the two forms cannot meet.
fn state_file(kind string, f Flow, cache_dir string) string {
	mut name := ''
	for b in f.id {
		name += if (b >= `a` && b <= `z`) || b.is_digit() || b in [`-`, `_`] {
			b.ascii_str()
		} else {
			'%${b:02X}'
		}
	}
	if name.len > max_state_name {
		digest := hash.sum64_string(f.id, 0).hex_full()
		mut head := name[..max_state_name - digest.len - 1]
		// keep the readable part free of a cut escape
		escape := head.last_index_u8(`%`)
		if escape >= head.len - 2 {
			head = head[..escape]
		}
		name = '${head}+${digest}'
	}
	return os.join_path(cache_dir, kind, name)
}

// max_state_name is the longest state file name, well under the limits of common
// file systems.
const max_state_name = 128

// stamp_path is where a hash flow keeps the digest of its last successful run.
fn stamp_path(f Flow, cache_dir string) string {
	return state_file('digest', f, cache_dir)
}

// dirty_path marks a flow whose body started but did not finish successfully.
fn dirty_path(f Flow, cache_dir string) string {
	return state_file('dirty', f, cache_dir)
}

// identity_path is where an mtime flow keeps the build program identity of its
// last successful run. Hash flows carry the same information inside their
// digest instead.
fn identity_path(f Flow, cache_dir string) string {
	return state_file('identity', f, cache_dir)
}

// identity_unchanged reports whether the build program that last produced the
// outputs is the one running now. A missing stamp means the flow has never
// completed, so it cannot be skipped.
fn (c &Context) identity_unchanged(f Flow) bool {
	stored := os.read_file(identity_path(f, c.cache_dir)) or { return false }
	return stored == c.identity(f)
}

// deps_path is where a flow keeps the inputs discovered from its depfile.
fn deps_path(f Flow, cache_dir string) string {
	return state_file('deps', f, cache_dir)
}

// deps_state_available reports whether the discovered dependencies of a
// depfile flow are known. A missing or unreadable state is a cache miss: the
// flow must run, because its skip check would otherwise trust only `takes`.
fn deps_state_available(f Flow, cache_dir string) bool {
	if f.depfile == '' {
		return true
	}
	_ := os.read_file(deps_path(f, cache_dir)) or { return false }
	return true
}

// discovered_deps returns the paths recorded from the flow's last successful
// depfile. They are implicit inputs: changes in them defeat the skip check.
fn discovered_deps(f Flow, cache_dir string) []string {
	content := os.read_file(deps_path(f, cache_dir)) or { return []string{} }
	return content.split('\n').filter(it != '')
}

// all_inputs is every path whose content or mtime can affect the flow's output:
// declared inputs, explicit path dependencies, and depfile-discovered inputs.
fn all_inputs(f Flow, cache_dir string) []string {
	mut inputs := dep_inputs(f)
	inputs << discovered_deps(f, cache_dir)
	return inputs
}

// parse_depfile reads the Makefile-style dependency file written by a flow.
// Only the part after the target separator on each logical line is used, which
// is enough for the output of compiler -MD flags. A Windows drive prefix like
// `C:\` is part of the target, not the separator, and a doubled trailing
// backslash is an escaped one rather than a continuation. Lines starting with
// `#` are skipped; a line without a separator, or a file ending in an unfolded
// continuation, is an error instead of a silently incomplete dependency list.
fn parse_depfile(path string) ![]string {
	content := os.read_file(path) or { return error('could not read depfile `${path}`') }
	mut logical := []string{}
	mut line := ''
	for raw in content.split('\n') {
		part := raw.trim_space()
		// An odd number of trailing backslashes continues the line: the last
		// one is not itself escaped.
		mut trailing := 0
		for trailing < part.len && part[part.len - 1 - trailing] == `\\` {
			trailing++
		}
		if trailing % 2 == 1 {
			line += ' ' + part[..part.len - 1]
			continue
		}
		logical << line + ' ' + part
		line = ''
	}
	if line != '' {
		return error('depfile `${path}` ends with a line continuation')
	}
	mut paths := []string{}
	for entry in logical {
		text := entry.trim_space()
		if text == '' || text.starts_with('#') {
			continue
		}
		colon := depfile_target_colon(text)
		if colon < 0 {
			return error('depfile line has no target separator: `${text}`')
		}
		for word in depfile_words(text[colon + 1..]) {
			if word != '' && word !in paths {
				paths << word
			}
		}
	}
	return paths
}

// depfile_target_colon returns the index of the colon separating the targets
// of a depfile line from its dependencies, or -1. A colon after a drive letter
// (`C:\` or `C:/`) belongs to the target path, and an escaped colon is a
// literal one.
fn depfile_target_colon(line string) int {
	mut i := 0
	for i < line.len {
		b := line[i]
		if b == `\\` {
			i += 2
			continue
		}
		if b == `:` {
			after_word_start := i == 1 || (i > 1 && line[i - 2] in [` `, u8(9)])
			drive := i > 0 && line[i - 1].is_letter() && after_word_start && i + 1 < line.len
				&& line[i + 1] in [`\\`, `/`]
			if !drive {
				return i
			}
		}
		i++
	}
	return -1
}

// depfile_words splits a Makefile dependency list, keeping escaped spaces and
// other escaped separators inside a single path. `fields()` would split
// `header\ with\ space.h` before the backslash could be removed. A backslash
// not followed by a Makefile metacharacter is kept, as in Windows paths, and a
// doubled `$` is the Make escape of a literal one.
fn depfile_words(text string) []string {
	mut words := []string{}
	mut word := []u8{}
	mut i := 0
	for i < text.len {
		b := text[i]
		if b == `\\` && i + 1 < text.len && text[i + 1] in [` `, u8(9), `#`, `:`, `$`, `\\`] {
			word << text[i + 1]
			i += 2
			continue
		}
		if b == `$` && i + 1 < text.len && text[i + 1] == `$` {
			word << `$`
			i += 2
			continue
		}
		if b == ` ` || b == u8(9) {
			if word.len > 0 {
				words << word.bytestr()
				word = []u8{}
			}
		} else {
			word << b
		}
		i++
	}
	if word.len > 0 {
		words << word.bytestr()
	}
	return words
}

// excluded_keys are the paths left out of the inputs of `f`: its outputs, and
// the state imp keeps.
fn excluded_keys(f Flow, cache_dir string) []string {
	mut keys := f.gives.map(path_key(it))
	keys << path_key(cache_dir)
	if f.depfile != '' {
		keys << path_key(f.depfile)
	}
	return keys
}

// input_lines identifies the inputs of `f` for a skip record: a line for each
// path, with the content of a file and the entries of a directory. The lines
// are sorted, so the order the flow declares its inputs in does not matter.
fn input_lines(f Flow, cache_dir string) []string {
	mut lines := []string{}
	// Only directory walks need absolute paths to exclude outputs and state.
	mut excluded := []string{}
	for path in all_inputs(f, cache_dir) {
		if !is_real_dir(path) {
			lines << file_input_line(path)
			continue
		}
		if excluded.len == 0 {
			excluded = excluded_keys(f, cache_dir)
		}
		hash_dir(path, path_key(path), excluded, mut lines)
	}
	lines.sort()
	return lines
}

// inputs_digest identifies the inputs of `f` alone. restat records it instead
// of an mtime: a same-second rewrite, or a change to an input that is not the
// newest one, leaves the newest mtime as it was.
fn inputs_digest(f Flow, cache_dir string) string {
	return hash.sum64_string(input_lines(f, cache_dir).join('\n'), 0).hex_full()
}

// digest identifies the inputs of a flow and the flags that can affect it.
// wyhash is not cryptographic, but it only has to notice changes, and is fast
// enough for inputs of hundreds of megabytes.
fn (c &Context) digest(f Flow) string {
	mut lines := input_lines(f, c.cache_dir)
	mut flags := c.enabled.filter(fn [c, f] (id string) bool {
		return f.flags.any(it.id == id) || c.flags.any(it.id == id)
	})
	flags.sort()
	lines << 'flags ${flags.join(' ')}'
	lines << 'identity ${c.identity(f)}'
	return hash.sum64_string(lines.join('\n'), 0).hex_full()
}

// file_input_line records a file or a link without following directory links.
fn file_input_line(path string) string {
	bytes := os.read_bytes(path) or { return 'other ${path}' }
	return 'file ${path} ${hash.sum64(bytes, 0).hex_full()}'
}

// hash_dir records a directory and its non-excluded descendants.
fn hash_dir(path string, key string, excluded []string, mut lines []string) {
	lines << 'dir ${path}'
	for entry in os.ls(path) or { []string{} } {
		child_key := os.join_path(key, entry)
		if child_key in excluded {
			continue
		}
		child := os.join_path(path, entry)
		if is_real_dir(child) {
			hash_dir(child, child_key, excluded, mut lines)
		} else {
			lines << file_input_line(child)
		}
	}
}

// is_unchanged reports whether a hash flow can be skipped. Like mtime flows, it
// needs outputs and all inputs present.
fn is_unchanged(f Flow, digest string, cache_dir string) bool {
	if f.gives.len == 0 || all_inputs(f, cache_dir).any(!os.exists(it))
		|| f.gives.any(!os.exists(it)) {
		return false
	}
	return (os.read_file(stamp_path(f, cache_dir)) or { '' }) == digest
}

// is_up_to_date reports whether an mtime flow can be skipped. It needs outputs
// to compare against, and all inputs present.
//
// Directories count as inputs along with their contents, since creating or
// removing an entry updates the mtime of the directory holding it. An output
// inside an input directory is not an input to itself. mtimes have a resolution
// of one second, so a tie counts as out of date: a needless rebuild beats a
// stale binary.
fn is_up_to_date(f Flow, cache_dir string) bool {
	if f.gives.len == 0 || all_inputs(f, cache_dir).any(!os.exists(it))
		|| f.gives.any(!os.exists(it)) {
		return false
	}
	excluded := excluded_keys(f, cache_dir)
	mut oldest_output := max_i64
	for path in f.gives {
		oldest_output = min_i64_of(oldest_output, oldest_mtime(path))
	}
	mut newest_input := i64(0)
	for path in all_inputs(f, cache_dir) {
		newest_input = max_i64_of(newest_input, newest_mtime(path, path_key(path), excluded))
	}
	return newest_input < oldest_output
}

// max_i64 is the starting point when searching for an oldest mtime.
const max_i64 = i64(9223372036854775807)

// min_i64_of returns the smaller of `a` and `b`.
fn min_i64_of(a i64, b i64) i64 {
	return if a < b { a } else { b }
}

// max_i64_of returns the larger of `a` and `b`.
fn max_i64_of(a i64, b i64) i64 {
	return if a > b { a } else { b }
}

// is_real_dir is false for symlinks, so that walks cannot loop.
fn is_real_dir(path string) bool {
	return os.is_dir(path) && !os.is_link(path)
}

// followed_mtime is the mtime of what `path` names, following links like stat(2) does, so
// that a dangling link has none. On Windows, the C runtime of MinGW and TinyCC reports the
// mtime of a link itself instead, which made a new link look like a changed input.
fn followed_mtime(path string) i64 {
	if os.is_link(path) {
		target := os.real_path(path)
		if os.is_link(target) || !os.exists(target) {
			return 0
		}
		return os.file_last_mod_unix(target)
	}
	return os.file_last_mod_unix(path)
}

// newest_mtime returns the latest mtime under `path`, leaving out `excluded`.
// `key` is the `path_key` of `path`.
fn newest_mtime(path string, key string, excluded []string) i64 {
	mut newest := followed_mtime(path)
	if is_real_dir(path) {
		for entry in os.ls(path) or { []string{} } {
			child_key := os.join_path(key, entry)
			if child_key !in excluded {
				newest = max_i64_of(newest, newest_mtime(os.join_path(path, entry), child_key,
					excluded))
			}
		}
	}
	return newest
}

// oldest_mtime returns the earliest mtime under `path`.
fn oldest_mtime(path string) i64 {
	mut oldest := followed_mtime(path)
	if is_real_dir(path) {
		for entry in os.ls(path) or { []string{} } {
			oldest = min_i64_of(oldest, oldest_mtime(os.join_path(path, entry)))
		}
	}
	return oldest
}

// remove deletes a file, link or directory. A missing path is not an error.
fn remove(path string) ! {
	if is_real_dir(path) {
		os.rmdir_all(path)!
	} else if os.exists(path) || os.is_link(path) {
		os.rm(path)!
	}
}
