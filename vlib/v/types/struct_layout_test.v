module types

import v.parser
import v.pref

fn test_invalid_explicit_struct_layout() {
	for source, message in {
		'@[minify; size: 8]\nstruct Record { n int }':              'cannot be combined'
		'@[aligned: 16; size: 24]\nstruct Record { n u8 }':         'multiple of `16`'
		'@[size: 3]\nstruct Record { n i32 }':                      'struct size must be at least'
		'@[size: 6]\nstruct Record { n i32 }':                      'multiple of `4`'
		'@[size: 8]\nstruct Record { n string }':                   'primitive fields'
		'@[size: 8]\nunion Record { n i32 }':                       'non-empty, non-generic V struct'
		'@[size: 4294967296]\nstruct Record { n i32 }':             'non-negative decimal integer'
		"@[size: '8']\nstruct Record { n i32 }":                    'non-negative decimal integer'
		'struct Record { n i32 @[offset: 1] }':                     'must be a multiple'
		'struct Record { n i32 @[offset: 0]\n m u8 @[offset: 3] }': 'overlaps'
		'struct Record { n u8 @[offset: 2147483647] }':             'struct size exceeds'
		'struct Record { n i32 @[offset] }':                        'non-negative decimal integer'
		'struct Record { n u8 @[size: 3] }':                        'applies to structs'
		'@[offset: 2]\nstruct Record { n i32 }':                    'applies to struct fields'
	} {
		mut p := parser.Parser.new(pref.new_preferences())
		a := p.parse_text('layout.v', 'module main\n' + source + '\nfn main() {}')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := TypeChecker.new(a)
		tc.collect(a)
		tc.check_semantics()
		assert tc.errors.any(it.msg.contains(message)), '${source}: ${tc.errors}'
	}
}
