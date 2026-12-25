module verify

// Goals that each solver process gets per round. A round ends with its slowest
// goal, and its results are reported then.
const goals_per_worker = 32

// check_all checks obligations with several solver processes and passes the results
// to `report` in the order of `obligations`, as soon as each one and all before
// it are known. The number of jobs changes neither the order nor the solver budget.
//
// An obligation whose function depends on unproved contracts, or whose
// preconditions were not shown to be satisfiable, is not solved: its result
// is unknown. The first solver error in that order ends the run.
pub fn check_all(obligations []&Obligation, config SolverConfig, jobs int, report fn (CheckResult)) ! {
	if obligations.len == 0 { return }
	mut batch := new_batch(obligations)
	workers := if jobs < 1 { 1 } else { jobs }
	mut solvers := []Solver{cap: workers}
	for _ in 0 .. workers { solvers << new_solver(config)! }
	mut reported := 0
	for reported < obligations.len {
		// Each round solves goals that earlier results do not decide.
		pending := batch.next_round(reported, workers * goals_per_worker)
		for outcome in solve_in_parallel(obligations, pending, mut solvers) {
			batch.finish(outcome)
		}
		for reported < obligations.len && batch.outcomes[reported].done {
			outcome := batch.outcomes[reported]
			if outcome.message != '' {
				goal := obligations[reported]
				return error('${goal.file}:${goal.line}:${goal.column}: ${goal.description}: ${outcome.message}')
			}
			report(outcome.result)
			reported++
		}
	}
}

struct Outcome {
	index  int
	done   bool
	result CheckResult
	// The error of a solver that did not answer.
	message string
}

// Batch tracks which obligations earlier results decide. Obligation `i` needs the
// obligations before `i` of the functions it depends on, and its function's
// check that the preconditions are satisfiable.
struct Batch {
	obligations []&Obligation
	// The obligations of each function, in order.
	positions map[string][]int
mut:
	outcomes []&Outcome
	// The first obligation of each function without a result, as an index into
	// `positions`, and the first one that was not proved.
	finished map[string]int
	unproved map[string]int
	started  []bool
}

fn new_batch(obligations []&Obligation) Batch {
	mut positions := map[string][]int{}
	for index, obligation in obligations { positions[obligation.function_name] << index }
	return Batch{
		obligations: obligations
		positions:   positions
		outcomes:    []&Outcome{len: obligations.len, init: &Outcome{}}
		started:     []bool{len: obligations.len}
	}
}

fn (mut b Batch) finish(outcome Outcome) {
	b.outcomes[outcome.index] = &Outcome{
		...outcome
	}
	name := b.obligations[outcome.index].function_name
	if outcome.message != '' || outcome.result.status != .proved {
		previous := b.unproved[name] or { b.obligations.len }
		if outcome.index < previous { b.unproved[name] = outcome.index }
	}
	mut next := b.finished[name]
	for next < b.positions[name].len && b.outcomes[b.positions[name][next]].done { next++ }
	b.finished[name] = next
}

// known_before reports whether every obligation of `name` before `index` has a
// result.
fn (b &Batch) known_before(name string, index int) bool {
	positions := b.positions[name] or { return true }
	next := b.finished[name]
	return next >= positions.len || positions[next] >= index
}

// next_round decides the obligations from `start` on that need no solver, and
// returns at most `limit` of those to solve now.
fn (mut b Batch) next_round(start int, limit int) []int {
	mut pending := []int{}
	for index in start .. b.obligations.len {
		if pending.len >= limit { break }
		if b.started[index] { continue }
		obligation := b.obligations[index]
		name := obligation.function_name
		first := b.positions[name][0]
		feasibility := b.obligations[first].kind == .precondition_satisfiable && first < index
		if feasibility && !b.outcomes[first].done { continue }
		if !obligation.dependencies.all(b.known_before(it, index)) { continue }
		mut detail := ''
		if feasibility && b.outcomes[first].result.status != .proved {
			detail = 'precondition satisfiability was not established; body proof is blocked'
		} else {
			mut blocked := []string{}
			for dependency in obligation.dependencies {
				positions := b.positions[dependency] or { continue }
				unproved := b.unproved[dependency] or { b.obligations.len }
				// A later obligation, or this one, of the same function is open.
				if unproved < index || positions.last() >= index { blocked << '`${dependency}`' }
			}
			if blocked.len > 0 { detail = 'depends on unproved contracts in ${blocked.join(', ')}' }
		}
		b.started[index] = true
		if detail == '' {
			pending << index
		} else {
			b.finish(Outcome{
				index:  index
				done:   true
				result: CheckResult{
					obligation: obligation
					detail:     detail
				}
			})
		}
	}
	return pending
}

fn solve_in_parallel(obligations []&Obligation, pending []int, mut solvers []Solver) []Outcome {
	if pending.len == 0 { return [] }
	count := if pending.len < solvers.len { pending.len } else { solvers.len }
	queue := chan int{cap: pending.len}
	for index in pending { queue <- index }
	queue.close()
	if count == 1 { return solve_queue(obligations, queue, solvers[0]) }
	mut threads := []thread []Outcome{cap: count}
	for worker in 0 .. count { threads << spawn solve_queue(obligations, queue, solvers[worker]) }
	mut outcomes := []Outcome{cap: pending.len}
	for worker in threads { outcomes << worker.wait() }
	return outcomes
}

fn solve_queue(obligations []&Obligation, queue chan int, session Solver) []Outcome {
	mut solver := session
	mut outcomes := []Outcome{}
	for {
		index := <-queue or { break }
		outcomes << solve_one(obligations[index], index, mut solver)
	}
	return outcomes
}

fn solve_one(obligation &Obligation, index int, mut solver Solver) Outcome {
	result := solver.check(obligation) or {
		return Outcome{
			index:   index
			done:    true
			message: err.msg()
		}
	}
	return Outcome{
		index:  index
		done:   true
		result: result
	}
}
