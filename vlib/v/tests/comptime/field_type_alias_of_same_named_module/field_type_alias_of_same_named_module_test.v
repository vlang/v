module main

import lib.zone
import other.zone as other_zone

struct Fields {
	opt   zone.Opt
	own   zone.Own
	other other_zone.Opt
}

// `lib.zone` imports `other.zone`, so the compiler keeps its full path. A condition names it `zone`.
fn test_a_field_type_matches_an_alias_from_a_module_with_a_full_path() {
	mut found := []string{}
	$for field in Fields.fields {
		$if field.typ is zone.Opt {
			found << '${field.name}: alias'
		} $else $if field.typ is zone.Own {
			found << '${field.name}: own'
		} $else {
			found << '${field.name}: unknown'
		}
	}
	assert found[..2] == ['opt: alias', 'own: own']
}
