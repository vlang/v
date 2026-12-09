import v.tests.same_name_types_str_methods.withstr
import net.urllib

fn test_closure_returns_array_of_imported_sum_type() {
	parts := fn (s string) []withstr.Any {
		return s.split(',').map(withstr.Any(it))
	}
	assert parts('a,b') == [withstr.Any('a'), withstr.Any('b')]
	assert parts('') == [withstr.Any('')]
	copy := parts
	assert copy('c,d') == [withstr.Any('c'), withstr.Any('d')]
}

fn test_closure_name_shadows_imported_function() {
	split := fn (s string) []withstr.Any {
		return s.split(',').map(withstr.Any(it))
	}
	assert split('one,two') == [withstr.Any('one'), withstr.Any('two')]
	assert urllib.path_escape('a b') == 'a%20b'
}

fn test_captured_closure_returns_imported_sum() {
	prefix := 'item:'
	parts := fn [prefix] (s string) []withstr.Any {
		return s.split(',').map(withstr.Any(prefix + it))
	}
	assert parts('a,b') == [withstr.Any('item:a'), withstr.Any('item:b')]
}
