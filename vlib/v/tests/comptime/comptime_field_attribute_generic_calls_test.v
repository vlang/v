@[attribute]
struct Selected {}

@[attribute]
struct Ignored {}

struct NoRun {}

struct Runnable {
	value string
}

fn (r Runnable) run() string {
	return r.value
}

struct AttributeCalls {
	plain int
	other NoRun    @[Ignored]
	first Runnable @[Selected]
	both  Runnable @[Ignored; Selected]
}

fn call_run[T](value T) string {
	return value.run()
}

fn collect_runs[T](value T) []string {
	mut result := []string{}
	$for field in T.fields {
		$for attr in field.attributes {
			$if attr is Selected {
				result << call_run(value.$(field.name))
			}
		}
	}
	return result
}

fn collect_named_runs[T](value T) []string {
	mut result := []string{}
	$for field in T.fields {
		$for attr in field.attributes {
			$if attr is Selected && field.name == 'both' {
				result << call_run(value.$(field.name))
			}
		}
	}
	return result
}

fn test_attribute_branches_only_specialize_selected_field_calls() {
	value := AttributeCalls{
		first: Runnable{'first'}
		both:  Runnable{'both'}
	}
	assert collect_runs(value) == ['first', 'both']
	assert collect_named_runs(value) == ['both']
}

@[attribute]
struct NamedSelection {
	name string
}

struct NamedAttributeCalls {
	plain int
	item  Runnable @[NamedSelection: 'custom']
}

fn test_combined_condition_preserves_schema_name() {
	value := NamedAttributeCalls{ item: Runnable{'selected'} }
	mut names := []string{}
	$for field in NamedAttributeCalls.fields {
		$for attr in field.attributes {
			$if attr is NamedSelection && field.name == 'item' {
				names << attr.name
				names << call_run(value.$(field.name))
			}
		}
	}
	assert names == ['custom', 'selected']
}
