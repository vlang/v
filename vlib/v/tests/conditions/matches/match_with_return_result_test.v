import v.tests.testdata.option_inputs

fn maybe_map_map[T, U, X, Y](m map[T]U, f fn (T, U) !(X, Y)) !map[X]Y {
	mut r := map[X]Y{}
	for k, v in m {
		nk, nv := f(k, v)!
		r[nk] = nv
	}
	return r
}

type Snowflake = int

struct User {
	id   Snowflake
	name string
}

fn User.parse(j option_inputs.Value) !User {
	match j {
		map[string]option_inputs.Value {
			return User{
				id:   j['id']! as int
				name: j['name']! as string
			}
		}
		else {
			return error('expected user to be object, got ${j.type_name()}')
		}
	}
}

struct Resolved {
	users ?map[Snowflake]User
}

fn Resolved.parse(j option_inputs.Value) !Resolved {
	match j {
		map[string]option_inputs.Value {
			return Resolved{
				users: if m := j['users'] {
					maybe_map_map[string, option_inputs.Value, Snowflake, User](m as map[string]option_inputs.Value, fn (k string, v option_inputs.Value) !(Snowflake, User) {
						return Snowflake(k.int()), User.parse(v)!
					})!
				} else {
					none
				}
			}
		}
		else {
			panic('asdadsd')
		}
	}
}

fn test_main() {
	a := Resolved.parse({
		'0':  option_inputs.Value('1')
		'2':  '3'
		'a4': 5
		'6':  '7'
	}) or {
		assert err.msg() == 'expected user to be object, got string'
		return
	}
	assert a.users == none
}

fn test_match_returns_populated_users() {
	resolved := Resolved.parse({
		'users': option_inputs.Value({
			'17': option_inputs.Value({
				'id':   option_inputs.Value(17)
				'name': 'Ada'
			})
		})
	})!
	assert resolved == Resolved{
		users: {
			Snowflake(17): User{
				id:   17
				name: 'Ada'
			}
		}
	}
}

fn test_match_propagates_invalid_user() {
	Resolved.parse({
		'users': option_inputs.Value({
			'17': option_inputs.Value('invalid')
		})
	}) or {
		assert err.msg() == 'expected user to be object, got string'
		return
	}
	assert false, 'expected an invalid user to return an error'
}
