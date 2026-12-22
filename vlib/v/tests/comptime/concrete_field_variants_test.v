type Choice = int | string

struct Example {
	choice Choice
}

fn test_concrete_field_variants() {
	mut names := []string{}
	$for field in Example.fields {
		$if field.typ is $sumtype {
			$for variant in field.typ.variants {
				names << variant.name
			}
		}
	}
	assert names == ['int', 'string']
}
