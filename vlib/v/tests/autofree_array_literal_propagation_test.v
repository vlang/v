import os

const array_source = "struct Item {
	name string
}

fn maybe(ok bool) ?Item {
	if !ok {
		return none
	}
	return Item{'x'.repeat(3)}
}

fn required(ok bool) !Item {
	if !ok {
		return error('missing')
	}
	return Item{'y'.repeat(3)}
}

fn optional_items(ok bool) ?[]Item {
	return [maybe(ok)?]
}

fn required_items(ok bool) ![]Item {
	return [Item{'a'.repeat(3)}, required(ok)!]
}

fn local_items(ok bool) ?[]string {
	first := 'x'.repeat(if ok { 2 } else { 3 })
	return [first, maybe(ok)?.name]
}

fn spread_items(ok bool, xs []string) ?[]string {
	return [...xs, maybe(ok)?.name]
}

fn spread_first(ok bool, xs []string) ?[]string {
	return [...xs, maybe(ok)?.name, 'tail']
}

fn main() {
	if _ := local_items(false) { panic('expected none') }
	if _ := optional_items(false) { panic('expected none') }
	if _ := required_items(false) { panic('expected error') }
	xs := ['abc'.repeat(3)]
	if _ := spread_items(false, xs) { panic('expected none') }
	if _ := spread_first(false, xs) { panic('expected none') }
	assert xs[0] == 'abc'.repeat(3)
	assert spread_items(true, xs)?.len == 2
	assert spread_first(true, xs)?.len == 3
	assert optional_items(true)?.len == 1
	assert required_items(true)!.len == 2
}"

fn test_autofree_drops_partial_arrays_before_propagation() {
	root := os.join_path(os.vtmp_dir(), 'array_propagation_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	output := os.join_path(root, 'out.c')
	os.write_file(source, array_source)!
	result := os.exec([@VEXE, '-autofree', '-gc', 'none', '-o', output, source])
	assert result.exit_code == 0, result.output
	code := os.read_file(output)!
	for name in ['optional_items', 'required_items', 'local_items'] {
		signature := 'main__${name}(bool ok) {'
		assert code.contains(signature)
		body := code.all_after(signature).all_before('\n}')
		failure := body.all_after('} else {').all_before('return ')
		assert failure.contains('array__free('), body
		if name in ['required_items', 'local_items'] {
			assert failure.count('string__free(') == 1, body
		}
	}
	for name in ['spread_items', 'spread_first'] {
		signature := 'main__${name}(bool ok, Array xs) {'
		assert code.contains(signature)
		body := code.all_after(signature).all_before('\n}')
		failure := body.all_after('} else {').all_before('return ')
		assert failure.contains('array__free('), body
		assert failure.contains('string__free('), body
		assert body.contains('__owned_array_spread_idx'), body
	}
}
