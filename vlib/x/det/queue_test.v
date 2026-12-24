module det

struct Mailbox {
mut:
	inbox    Queue[int]
	sent     int
	received int
	lost     int
}

fn test_queue_fifo() {
	mut q := Queue[int]{}
	assert q.empty()
	assert q.len() == 0
	if _ := q.pop() {
		assert false
	}
	q.push(10)
	q.push(20)
	q.push(30)
	assert q.len() == 3
	assert q.pop() or { panic('empty') } == 10
	assert q.pop() or { panic('empty') } == 20
	assert q.pop() or { panic('empty') } == 30
	assert q.empty()
	if _ := q.pop() {
		assert false
	}
}

fn make_mailbox_model() Model[Mailbox] {
	mut m := new_model(Mailbox{}, Config{ seed: 4, max_steps: 20 })
	m.go('producer', fn (mut ctx Context[Mailbox]) Step {
		ctx.shared.sent++
		ctx.shared.inbox.push(ctx.shared.sent)
		return step_finish()
	})
	m.go('consumer', fn (mut ctx Context[Mailbox]) Step {
		if item := ctx.shared.inbox.pop() {
			ctx.shared.received += item
		} else {
			ctx.shared.lost++
		}
		return step_finish()
	})
	m.check_with(fn (mut ctx Context[Mailbox]) bool {
		return ctx.shared.lost == 0
	})
	return m
}

fn test_explore_finds_premature_consumer() {
	res := explore(make_mailbox_model, ExploreConfig{ seed: 4, max_steps: 20, max_schedules: 100 })
	assert res.status == .invariant_failed, res.message
	assert res.steps == 1
	assert res.names == ['consumer']
	_, bad := replay(make_mailbox_model, res.trace, Config{ seed: 4, max_steps: 20 })
	assert bad.shared.lost == 1
}

fn test_explore_two_item_protocol() {
	make := fn () Model[Mailbox] {
		mut m := new_model(Mailbox{}, Config{ seed: 4, max_steps: 20 })
		m.go('send_one', fn (mut ctx Context[Mailbox]) Step {
			ctx.shared.inbox.push(1)
			return step_finish()
		})
		m.go('send_two', fn (mut ctx Context[Mailbox]) Step {
			ctx.shared.inbox.push(2)
			return step_finish()
		})
		m.go('recv_one', fn (mut ctx Context[Mailbox]) Step {
			if item := ctx.shared.inbox.pop() {
				ctx.shared.received += item
				return step_finish()
			}
			return step_yield()
		})
		m.go('recv_two', fn (mut ctx Context[Mailbox]) Step {
			if item := ctx.shared.inbox.pop() {
				ctx.shared.received += item
				return step_finish()
			}
			return step_yield()
		})
		m.check_with(fn (mut ctx Context[Mailbox]) bool {
			return ctx.shared.received <= 3
		})
		return m
	}
	res, m := replay(make, [0, 0, 0], Config{ seed: 4, max_steps: 20 })
	assert res.status == .completed, res.message
	assert m.shared.received == 3
	assert m.shared.inbox.empty()
}
