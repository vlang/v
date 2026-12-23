type Choice = int | string

struct Example {
	count  int
	choice Choice
}

fn test_concrete_field_variants() {
	mut names := []string{}
	$for field in Example.fields {
		$if field.typ is $sumtype {
			$for variant in field.typ.variants {
				names << typeof(variant.typ).name
			}
		}
	}
	assert names == ['int', 'string']
}
