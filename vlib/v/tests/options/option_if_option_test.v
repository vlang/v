import maps
import v.tests.testdata.option_inputs { Value }

pub type Locale = string

pub struct ApplicationCommandOptionChoice {
pub:
	name               string
	name_localizations ?map[Locale]string
}

// parse builds a choice and its localizations from fixture values.
pub fn ApplicationCommandOptionChoice.parse(j Value) !ApplicationCommandOptionChoice {
	match j {
		map[string]Value {
			return ApplicationCommandOptionChoice{
				name:               j['name']! as string
				name_localizations: if m := j['name_localizations'] {
					maps.to_map[string, Value, Locale, string](m as map[string]Value, fn (k string, v Value) (Locale, string) {
						return k, v as string
					})
				} else {
					none
				}
			}
		}
		else {
			return error('expected application command option choice to be object, got ${j.type_name()}')
		}
	}
}

fn test_main() {
	var := ApplicationCommandOptionChoice.parse({
		'name':               Value('foo')
		'name_localizations': {
			'name': Value('foo')
		}
	})!
	assert dump(var) == ApplicationCommandOptionChoice{
		name:               'foo'
		name_localizations: {
			Locale('name'): 'foo'
		}
	}
}

fn test_optional_map_field_equality_distinguishes_none_and_empty() {
	missing := ApplicationCommandOptionChoice{}
	empty := ApplicationCommandOptionChoice{
		name_localizations: map[Locale]string{}
	}
	assert missing == ApplicationCommandOptionChoice{}
	assert missing != empty
	assert empty != missing
	assert empty == ApplicationCommandOptionChoice{
		name_localizations: map[Locale]string{}
	}
}
