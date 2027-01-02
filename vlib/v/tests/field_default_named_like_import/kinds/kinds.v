module kinds

import deps
import first.part as inner
import second.part as other

const a = 6
const b = 7
const it = 8

// Generic has defaults that V lowers where the struct is created, as those of every generic
// struct. They read enum values through the imports of this file.
pub struct Generic[T] {
pub:
	value   T
	kind    deps.Kind   = deps.Kind.large
	alias   deps.Alias  = deps.Alias.large
	nested  inner.Kind  = inner.Kind.large
	renamed other.Kind  = other.Kind.large
	number  int         = int(deps.Kind.large) + 10
	text    string      = '${deps.Kind.large}'
	same    bool        = deps.Kind.large == deps.Kind.small
	list    []deps.Kind = [deps.Kind.large, deps.Kind.small]
	picked  deps.Kind   = deps.Kind.pick()
	pick    deps.Kind   = deps.Kind.pick
}

// WithLambda has a default with a lambda, which makes V lower the other defaults too.
pub struct WithLambda {
pub:
	kind    deps.Kind  = deps.Kind.large
	alias   deps.Alias = deps.Alias.large
	nested  inner.Kind = inner.Kind.large
	renamed other.Kind = other.Kind.large
	numbers []int      = [1, 2].map(|x| x + 1)
}

// InLambda reads the enum values inside of a lambda.
pub struct InLambda {
pub:
	kinds   []deps.Kind = [1, 2].map(|x| if x > 1 { deps.Kind.large } else { deps.Kind.small })
	numbers []int       = [1, 2].map(|x| x + int(inner.Kind.large))
	// The parameter is a variable of the lambda, and not the import.
	sizes []int = [deps.make()].map(|deps| deps.size)
}

// Arguments passes constants of this module to a function of an import.
pub struct Arguments {
pub:
	first  int = deps.twice(a)
	second int = deps.twice(b)
	third  int = deps.twice(it)
}
