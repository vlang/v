module det

struct Pipeline {
mut:
	ready bool
	lost  int
}

fn make_pipeline() Model[Pipeline] {
	mut m := new_model(Pipeline{}, Config{ seed: 6, max_steps: 20 })
	m.go('producer', fn (mut ctx Context[Pipeline]) Step {
		if ctx.task_steps < 2 {
			return step_yield()
		}
		ctx.shared.ready = true
		return step_finish()
	})
	m.go('consumer', fn (mut ctx Context[Pipeline]) Step {
		if !ctx.shared.ready {
			ctx.shared.lost++
		}
		return step_finish()
	})
	m.check_with(fn (mut ctx Context[Pipeline]) bool {
		return ctx.shared.lost == 0
	})
	return m
}

fn test_shrink_failing_trace() {
	failing := [0, 0, 1]
	initial, _ := replay(make_pipeline, failing.clone(), Config{ seed: 6, max_steps: 20 })
	assert initial.status == .invariant_failed, initial.message
	res, trace, m := shrink(make_pipeline, failing, Config{ seed: 6, max_steps: 20 })
	assert res.status == .invariant_failed
	assert trace == [1]
	assert res.names == ['consumer']
	assert m.shared.lost == 1
}

fn test_shrink_leaves_passing_trace_alone() {
	passing := [0, 0, 0]
	res, trace, _ := shrink(make_pipeline, passing.clone(), Config{ seed: 6, max_steps: 20 })
	assert res.status == .completed
	assert trace == passing
}
