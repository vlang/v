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

struct Other {
	s string
}

fn test_outer_field_variants_across_nested_loop() {
	mut names := []string{}
	$for f in Example.fields {
		$if f.typ is $sumtype {
			$for g in Other.fields {
				$for v in f.typ.variants {
					names << g.name + ':' + typeof(v.typ).name
				}
			}
		}
		$for g in Other.fields {
			$if f.typ !is $sumtype {
				names << f.name
			} $else {
				$for v in f.typ.variants {
					names << typeof(v.typ).name + ':' + g.name
				}
			}
		}
	}
	assert names == ['count', 's:int', 's:string', 'int:s', 'string:s']
}
