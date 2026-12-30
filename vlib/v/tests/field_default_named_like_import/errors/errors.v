module errors

const err = 'const'
const names = ['a', 'b']

fn reject(message string) !string {
	return error(message)
}

fn absent() ?string {
	return none
}

fn apply(f fn (string) string) string {
	return f('p')
}

// Lambdas has defaults with a lambda in a place that binds `err`, or that does not. A wrong
// `err` is a string too, so that the C compiler does not find it.
pub struct Lambdas {
pub:
	in_result     string = reject('x') or { names.map(|s| s + err.str()).join(' ') }
	in_option     string = absent() or { names.map(|s| s + err).join(' ') }
	in_guard      string = if v := reject('x') { v } else { names.map(|s| s + err.str()).join(' ') }
	in_guard_then string = if v := pass() { names.map(|s| s + v + err).join(' ') } else { '' }
	option_guard  string = if v := absent() { v } else { names.map(|s| s + err).join(' ') }
	nested        string = reject('x') or { names.map(|s| names.map(|t| s + t + err.str()).join('')).join(' ') }
	parameter     string = names.map(|err| err + '!').join(' ')
	parameter_or  string = reject('x') or { names.map(|err| err + '!').join(' ') }
	or_in_lambda  string = names.map(|s| reject(s + err) or { err.str() }).join(' ')
	or_in_or      string = reject('x') or { names.map(|s| reject(s + err.str()) or { err.str() + '.' }).join(' ') }
	option_in_or  string = reject('x') or { names.map(|s| absent() or { s + err.str() }).join(' ') }
	outside       string = names.map(|s| s + err).join(' ')
	after         string = (reject('x') or { err.str() }) + names.map(|s| s + err).join(' ')
	stored        string = apply(|s| (reject(s) or { err.str() }) + err)
}

fn pass() !string {
	return 'v'
}
