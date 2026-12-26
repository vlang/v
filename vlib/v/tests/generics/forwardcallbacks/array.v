module forwardcallbacks

import context

pub type Callback[T] = fn (mut context.Context) !T

fn matches[T](index int, jobs []Callback[T], expected Callback[T]) bool {
	return jobs[index] == expected
}

pub fn forward[T](jobs []Callback[T]) bool {
	return matches[T](0, jobs, jobs[0])
}
