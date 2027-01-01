module wit

fn size_align(doc WitDoc, scope string, t WitType) string {
	size, align := wit_cabi_size_align(doc, scope, t) or { return err.msg() }
	return '${size}/${align}'
}

fn test_wit_cabi_layout_primitives() {
	doc := parse('package a:b; interface i {}')!
	for t, expected in {
		'bool':          '1/1'
		'u8':            '1/1'
		's16':           '2/2'
		'u32':           '4/4'
		'char':          '4/4'
		'f64':           '8/8'
		's64':           '8/8'
		'string':        '8/4'
		'error-context': '4/4'
	} {
		assert size_align(doc, 'i', prim_type(t)) == expected, t
	}
	assert size_align(doc, 'i', WitType{ kind: .list, items: [prim_type('u8')] }) == '8/4'
	assert size_align(doc, 'i', WitType{ kind: .option, items: [prim_type('u16')] }) == '4/2'
	assert size_align(doc, 'i', WitType{ kind: .result, items: [prim_type('u8'), prim_type('u32')] }) == '8/4'
	assert size_align(doc, 'i', WitType{ kind: .tuple, items: [prim_type('u32'), prim_type('u8')] }) == '8/4'
}

// The sizes and alignments follow `elem_size` and `alignment` of the Canonical ABI.
fn test_wit_cabi_layout_named() {
	many_cases := []string{len: 257, init: 'c${index}'}.join(', ')
	doc := parse('package a:b;
interface other {
	type id = u64;
	type pollable = u8;
}
interface i {
	use other.{id as other-id};
	type id = u16;
	resource r;
	enum color { red, green, blue }
	flags f8 { a0, a1, a2, a3, a4, a5, a6, a7 }
	flags f9 { a0, a1, a2, a3, a4, a5, a6, a7, a8 }
	flags f17 { a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16 }
	record point { x: u32, y: u8 }
	variant shape { a(u8), b(u32), c }
	variant many { ${many_cases} }
	record with-many { x: u8, m: many }
	variant many-bytes { ${many_cases}, last(tuple<u8, u8, u8>) }
	record with-handle { h: r, x: u8 }
	type opt-point = option<point>;
	type fixed = list<u32, 4>;
	type fixed-points = list<point, 3>;
	type numbers = map<string, u32>;
	type owned = own<r>;
	type borrowed = borrow<r>;
	type later = future<u64>;
	type bytes = stream<u8>;
	type failure = error-context;
	type only-error = result<_, string>;
	type no-payload = result;
	type only-ok = result<u64>;
	type o1 = option<u8>;
	type o2 = option<o1>;
	type o3 = option<o2>;
	type o4 = option<o3>;
	type o5 = option<o4>;
}
world w {
	use i.{point as p};
	record pair { a: p, b: u64 }
}')!
	for name, expected in {
		'id':           '2/2'
		'other-id':     '8/8'
		'r':            '4/4'
		'color':        '1/1'
		'f8':           '1/1'
		'f9':           '2/2'
		'f17':          '4/4'
		'point':        '8/4'
		'shape':        '8/4'
		'many':         '2/2'
		'with-many':    '4/2'
		'many-bytes':   '6/2'
		'with-handle':  '8/4'
		'opt-point':    '12/4'
		'fixed':        '16/4'
		'fixed-points': '24/4'
		'numbers':      '8/4'
		'owned':        '4/4'
		'borrowed':     '4/4'
		'later':        '4/4'
		'bytes':        '4/4'
		'failure':      '4/4'
		'only-error':   '12/4'
		'no-payload':   '1/1'
		'only-ok':      '16/8'
		'o5':           '6/1'
	} {
		assert size_align(doc, 'i', named_type(name)) == expected, name
	}
	assert size_align(doc, 'other', named_type('pollable')) == '1/1'
	assert size_align(doc, 'other', named_type('id')) == '8/8'
	assert size_align(doc, 'w', named_type('p')) == '8/4'
	assert size_align(doc, 'w', named_type('pair')) == '16/8'
	assert size_align(doc, 'w', named_type('point')).contains('unknown type `point`')
	assert size_align(doc, 'missing', prim_type('u8')).contains('unknown interface or world `missing`')
}

fn test_types_without_a_layout() {
	flags := []string{len: 33, init: 'm${index}'}.join(', ')
	doc := parse('package a:b;
interface i {
	use x:y/z.{external};
	flags max-flags { ${flags.all_before_last(',')} }
	flags f33 { ${flags} }
	flags none {}
	type huge = list<u32, 4294967295>;
	record two { a: list<u8, 2000000000>, b: list<u8, 2000000000> }
	record uses-external { e: external }
	type external-list = list<external>;
}')!
	assert size_align(doc, 'i', named_type('max-flags')) == '4/4'
	assert size_align(doc, 'i', named_type('external-list')) == '8/4'
	for name in ['external', 'f33', 'none', 'huge', 'two', 'uses-external'] {
		assert size_align(doc, 'i', named_type(name)).contains('error_no_layout'), name
	}
	cyclic := parse('package a:b; interface i { type a = option<b>; type b = option<a>; }')!
	assert size_align(cyclic, 'i', named_type('a')).contains('error_cyclic_type')
}

fn test_long_chains_of_declarations() {
	mut src := 'package a:b;\ninterface i {\n\ttype o0 = u8;\n\ttype t0 = u8;\n'
	for i in 1 .. 20001 {
		src += '\ttype o${i} = option<o${i - 1}>;\n'
	}
	for i in 1 .. 41 {
		src += '\ttype t${i} = tuple<t${i - 1}, t${i - 1}>;\n'
	}
	doc := parse(src + '}\n')!
	assert size_align(doc, 'i', named_type('o20000')) == '20001/1'
	assert size_align(doc, 'i', named_type('t20')) == '1048576/1'
	assert size_align(doc, 'i', named_type('t40')).contains('error_no_layout')
}
