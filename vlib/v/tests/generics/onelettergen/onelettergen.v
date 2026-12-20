module onelettergen

pub struct Source {
mut:
	n int
}

pub interface Gen[T] {
	draw(mut s Source) !T
}

pub fn (mut s Source) draw[T](g Gen[T]) !T {
	return g.draw(mut s)
}

struct ConstGen[T] {
	val T
}

fn (g ConstGen[T]) draw(mut s Source) !T {
	s.n++
	return g.val
}

pub fn constant[T](val T) Gen[T] {
	return ConstGen[T]{
		val: val
	}
}

pub fn sample[T](g Gen[T]) !T {
	mut s := Source{}
	return s.draw[T](g)
}

pub struct Exhausted {
	Error
pub:
	attempts int
}

fn (e Exhausted) msg() string {
	return 'exhausted after ${e.attempts}'
}

struct FailGen[T] {}

fn (g FailGen[T]) draw(mut s Source) !T {
	return Exhausted{
		attempts: 1
	}
}

pub fn failing[T]() Gen[T] {
	return FailGen[T]{}
}

// retag smartcasts the error of a generic method call in generic code.
pub fn retag[T](g Gen[T]) !T {
	mut s := Source{}
	return s.draw[T](g) or {
		if err is Exhausted {
			return Exhausted{
				attempts: err.attempts + 1
			}
		}
		return err
	}
}
