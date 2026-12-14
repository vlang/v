import v.tests.testdata.option_inputs { Value }

pub fn maybe_map[T, X](a []T, f fn (T) !X) ![]X {
	mut r := []X{cap: a.len}
	for v in a {
		r << f(v)!
	}
	return r
}

pub enum ApplicationCommandOptionType {
	sub_command = 1
	sub_command_group
	string
	integer
	boolean
	user
	channel
	role
	mentionable
	number
	attachment
}

pub struct ApplicationCommandOption {
pub:
	typ         ApplicationCommandOptionType @[required]
	name        string                       @[required]
	description string                       @[required]
	options     ?[]ApplicationCommandOption
}

// parse builds a command option and its nested options from fixture values.
pub fn ApplicationCommandOption.parse(j Value) !ApplicationCommandOption {
	match j {
		map[string]Value {
			return ApplicationCommandOption{
				typ:         unsafe { ApplicationCommandOptionType(j['type']! as int) }
				name:        j['name']! as string
				description: j['description']! as string
				options:     if a := j['options'] {
					maybe_map(a as []Value, fn (k Value) !ApplicationCommandOption {
						return ApplicationCommandOption.parse(k)!
					})!
				} else {
					none
				}
			}
		}
		else {
			return error('expected application command option to be object, got ${j.type_name()}')
		}
	}
}

fn test_main() {
	assert ApplicationCommandOption.parse({
		'type':        Value(3)
		'name':        'foo'
		'description': 'This is my first command.'
	}) or {
		assert false, 'Should not return error: ${err}'
		return
	} == ApplicationCommandOption{
		typ:         .string
		name:        'foo'
		description: 'This is my first command.'
	}
}
