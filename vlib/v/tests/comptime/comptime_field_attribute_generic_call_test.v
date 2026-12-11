@[attribute]
struct GenericFieldSub {
	name string
}

@[attribute]
struct GenericFieldOther {}

struct GenericFieldTool {}

struct GenericFieldLeaf {}

fn (leaf GenericFieldLeaf) run() string {
	return 'leaf'
}

struct GenericFieldGroup {
	x    int
	tool GenericFieldTool @[GenericFieldOther]
	leaf GenericFieldLeaf @[GenericFieldOther; GenericFieldSub: 'payload']
}

fn needs_attribute_run[T](value T) string {
	return value.run()
}

fn walk_attribute_schema[T](proto T) []string {
	mut result := []string{}
	$for field in T.fields {
		$for attr in field.attributes {
			$if attr is GenericFieldSub {
				result << needs_attribute_run(proto.$(field.name))
			}
		}
	}
	return result
}

fn walk_attribute_name[T](proto T) []string {
	mut result := []string{}
	$for field in T.fields {
		$for attr in field.attributes {
			$if attr.name == 'GenericFieldSub' {
				result << needs_attribute_run(proto.$(field.name))
			}
		}
	}
	return result
}

fn walk_attribute_and_field[T](proto T) []string {
	mut result := []string{}
	$for field in T.fields {
		$for attr in field.attributes {
			$if attr is GenericFieldSub && field.typ is GenericFieldLeaf {
				name := needs_attribute_run(proto.$(field.name))
				result << '${attr.name}:${name}'
			}
		}
	}
	return result
}

fn walk_attribute_and_field_else[T](proto T) []string {
	mut result := []string{}
	$for field in T.fields {
		$for attr in field.attributes {
			$if attr !is GenericFieldSub || field.typ !is GenericFieldLeaf {
			} $else {
				name := needs_attribute_run(proto.$(field.name))
				result << '${attr.name}:${name}'
			}
		}
	}
	return result
}

fn test_generic_field_calls_only_in_matching_attribute_branches() {
	assert walk_attribute_schema(GenericFieldGroup{}) == ['leaf']
	assert walk_attribute_name(GenericFieldGroup{}) == ['leaf']
	assert walk_attribute_and_field(GenericFieldGroup{}) == ['payload:leaf']
	assert walk_attribute_and_field_else(GenericFieldGroup{}) == ['payload:leaf']
}
