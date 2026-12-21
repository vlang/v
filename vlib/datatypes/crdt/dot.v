module crdt

// Dot uniquely identifies one event in a distributed system as an actor's
// monotonically increasing counter value. Dots are the building blocks of
// causal contexts and dotted version vectors; callers normally assign counters
// starting at 1. The actor identity is expected to be unique per replica.
pub struct Dot {
pub:
	actor   string
	counter u64
}

// new_dot creates a Dot for actor with the given counter.
pub fn new_dot(actor string, counter u64) Dot {
	return Dot{
		actor:   actor
		counter: counter
	}
}

// next returns the next dot for the same actor, or an error when the counter
// has reached max_u64.
pub fn (d &Dot) next() !Dot {
	if d.counter == max_u64 {
		return error('crdt: Dot counter exhausted for actor ${d.actor}')
	}
	return Dot{
		actor:   d.actor.clone()
		counter: d.counter + 1
	}
}

// == checks whether two dots identify the same actor and counter.
pub fn (l &Dot) == (r &Dot) bool {
	return l.actor == r.actor && l.counter == r.counter
}
