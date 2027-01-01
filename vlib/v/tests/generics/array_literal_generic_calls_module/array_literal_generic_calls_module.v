module array_literal_generic_calls_module

pub interface Gen[T] {
	draw() !T
}

struct ConstGen[T] {
	val T
}

fn (g ConstGen[T]) draw() !T {
	return g.val
}

pub fn constant[T](val T) Gen[T] {
	return ConstGen[T]{
		val: val
	}
}

struct OneOfGen[T] {
	gens []Gen[T]
}

fn (g OneOfGen[T]) draw() !T {
	return g.gens[g.gens.len - 1].draw()!
}

pub fn one_of[T](gens []Gen[T]) Gen[T] {
	return OneOfGen[T]{
		gens: gens
	}
}

struct MapOfGen[K, V] {
	keys   Gen[K]
	values Gen[V]
}

fn (g MapOfGen[K, V]) draw() !map[K]V {
	return {
		g.keys.draw()!: g.values.draw()!
	}
}

pub fn map_of[K, V](keys Gen[K], values Gen[V]) Gen[map[K]V] {
	return MapOfGen[K, V]{
		keys:   keys
		values: values
	}
}
