module token

// every_kind lists each Token variant once, in enum order. The tables below
// compare against it, so a kind whose string name or property changes fails a
// test instead of silently drifting.
const every_kind = [Token.amp, Token.and, Token.and_assign, Token.arrow, Token.assign, Token.attribute,
	Token.bit_not, Token.char, Token.colon, Token.comma, Token.comment, Token.dec, Token.decl_assign,
	Token.div, Token.div_assign, Token.dollar, Token.dot, Token.dotdot, Token.ellipsis, Token.eof,
	Token.eq, Token.ge, Token.gt, Token.hash, Token.inc, Token.key_as, Token.key_asm, Token.key_assert,
	Token.key_atomic, Token.key_break, Token.key_const, Token.key_continue, Token.key_defer,
	Token.key_dump, Token.key_else, Token.key_enum, Token.key_false, Token.key_fn, Token.key_for,
	Token.key_global, Token.key_go, Token.key_goto, Token.key_if, Token.key_import, Token.key_in,
	Token.key_interface, Token.key_is, Token.key_isreftype, Token.key_likely, Token.key_lock,
	Token.key_match, Token.key_module, Token.key_mut, Token.key_nil, Token.key_none,
	Token.key_offsetof, Token.key_or, Token.key_pub, Token.key_return, Token.key_rlock,
	Token.key_select, Token.key_shared, Token.key_sizeof, Token.key_spawn, Token.key_static,
	Token.key_struct, Token.key_true, Token.key_type, Token.key_typeof, Token.key_union,
	Token.key_unlikely, Token.key_unsafe, Token.key_volatile, Token.lcbr, Token.le, Token.left_shift,
	Token.left_shift_assign, Token.logical_or, Token.lpar, Token.lsbr, Token.lt, Token.minus,
	Token.minus_assign, Token.mod, Token.mod_assign, Token.mul, Token.mul_assign, Token.name, Token.ne,
	Token.not, Token.not_in, Token.not_is, Token.number, Token.or_assign, Token.pipe, Token.plus,
	Token.plus_assign, Token.question, Token.rcbr, Token.right_shift, Token.right_shift_assign,
	Token.right_shift_unsigned, Token.right_shift_unsigned_assign, Token.rpar, Token.rsbr,
	Token.semicolon, Token.str_dollar, Token.string, Token.unknown, Token.xor, Token.xor_assign,
	Token.power, Token.power_assign, Token.lifetime]

fn test_every_kind_has_its_string_name() {
	names := {
		Token.amp:                         '&'
		Token.and:                         '&&'
		Token.and_assign:                  '&='
		Token.arrow:                       '<-'
		Token.assign:                      '='
		Token.attribute:                   '@['
		Token.bit_not:                     '~'
		Token.char:                        'char'
		Token.colon:                       ':'
		Token.comma:                       ','
		Token.comment:                     '// comment'
		Token.dec:                         '--'
		Token.decl_assign:                 ':='
		Token.div:                         '/'
		Token.div_assign:                  '/='
		Token.dollar:                      '$'
		Token.dot:                         '.'
		Token.dotdot:                      '..'
		Token.ellipsis:                    '...'
		Token.eof:                         'eof'
		Token.eq:                          '=='
		Token.ge:                          '>='
		Token.gt:                          '>'
		Token.hash:                        '#'
		Token.inc:                         '++'
		Token.key_as:                      'as'
		Token.key_asm:                     'asm'
		Token.key_assert:                  'assert'
		Token.key_atomic:                  'atomic'
		Token.key_break:                   'break'
		Token.key_const:                   'const'
		Token.key_continue:                'continue'
		Token.key_defer:                   'defer'
		Token.key_dump:                    'dump'
		Token.key_else:                    'else'
		Token.key_enum:                    'enum'
		Token.key_false:                   'false'
		Token.key_fn:                      'fn'
		Token.key_for:                     'for'
		Token.key_global:                  '__global'
		Token.key_go:                      'go'
		Token.key_goto:                    'goto'
		Token.key_if:                      'if'
		Token.key_import:                  'import'
		Token.key_in:                      'in'
		Token.key_interface:               'interface'
		Token.key_is:                      'is'
		Token.key_isreftype:               'isreftype'
		Token.key_likely:                  '_likely_'
		Token.key_lock:                    'lock'
		Token.key_match:                   'match'
		Token.key_module:                  'module'
		Token.key_mut:                     'mut'
		Token.key_nil:                     'nil'
		Token.key_none:                    'none'
		Token.key_offsetof:                '__offsetof'
		Token.key_or:                      'or'
		Token.key_pub:                     'pub'
		Token.key_return:                  'return'
		Token.key_rlock:                   'rlock'
		Token.key_select:                  'select'
		Token.key_shared:                  'shared'
		Token.key_sizeof:                  'sizeof'
		Token.key_spawn:                   'spawn'
		Token.key_static:                  'static'
		Token.key_struct:                  'struct'
		Token.key_true:                    'true'
		Token.key_type:                    'type'
		Token.key_typeof:                  'typeof'
		Token.key_union:                   'union'
		Token.key_unlikely:                '_unlikely_'
		Token.key_unsafe:                  'unsafe'
		Token.key_volatile:                'volatile'
		Token.lcbr:                        '{'
		Token.le:                          '<='
		Token.left_shift:                  '<<'
		Token.left_shift_assign:           '<<='
		Token.logical_or:                  '||'
		Token.lpar:                        '('
		Token.lsbr:                        '['
		Token.lt:                          '<'
		Token.minus:                       '-'
		Token.minus_assign:                '-='
		Token.mod:                         '%'
		Token.mod_assign:                  '%='
		Token.mul:                         '*'
		Token.mul_assign:                  '*='
		Token.name:                        'name'
		Token.ne:                          '!='
		Token.not:                         '!'
		Token.not_in:                      '!in'
		Token.not_is:                      '!is'
		Token.number:                      'number'
		Token.or_assign:                   '|='
		Token.pipe:                        '|'
		Token.plus:                        '+'
		Token.plus_assign:                 '+='
		Token.question:                    '?'
		Token.rcbr:                        '}'
		Token.right_shift:                 '>>'
		Token.right_shift_assign:          '>>='
		Token.right_shift_unsigned:        '>>>'
		Token.right_shift_unsigned_assign: '>>>='
		Token.rpar:                        ')'
		Token.rsbr:                        ']'
		Token.semicolon:                   ';'
		Token.str_dollar:                  '\${'
		Token.string:                      'string'
		Token.unknown:                     'unknown'
		Token.xor:                         '^'
		Token.xor_assign:                  '^='
		Token.power:                       '**'
		Token.power_assign:                '**='
		Token.lifetime:                    'lifetime'
	}
	// `lifetime` is the last variant, so the enum has exactly this many kinds.
	// The map has one unique key per kind, so its length proves that it lists
	// every one of them.
	assert int(Token.lifetime) + 1 == every_kind.len
	assert names.len == every_kind.len
	for t in every_kind {
		assert t in names, '${t} has no string name'
		assert t.str() == names[t], '${t} should print `${names[t]}`, not `${t.str()}`'
	}
}

fn test_is_keyword_matches_the_keyword_kinds() {
	keywords := {
		Token.key_as:        true
		Token.key_asm:       true
		Token.key_assert:    true
		Token.key_atomic:    true
		Token.key_break:     true
		Token.key_const:     true
		Token.key_continue:  true
		Token.key_defer:     true
		Token.key_dump:      true
		Token.key_else:      true
		Token.key_enum:      true
		Token.key_false:     true
		Token.key_fn:        true
		Token.key_for:       true
		Token.key_global:    true
		Token.key_go:        true
		Token.key_goto:      true
		Token.key_if:        true
		Token.key_import:    true
		Token.key_in:        true
		Token.key_interface: true
		Token.key_is:        true
		Token.key_isreftype: true
		Token.key_likely:    true
		Token.key_lock:      true
		Token.key_match:     true
		Token.key_module:    true
		Token.key_mut:       true
		Token.key_nil:       true
		Token.key_none:      true
		Token.key_offsetof:  true
		Token.key_or:        true
		Token.key_pub:       true
		Token.key_return:    true
		Token.key_rlock:     true
		Token.key_select:    true
		Token.key_shared:    true
		Token.key_sizeof:    true
		Token.key_spawn:     true
		Token.key_static:    true
		Token.key_struct:    true
		Token.key_true:      true
		Token.key_type:      true
		Token.key_typeof:    true
		Token.key_union:     true
		Token.key_unlikely:  true
		Token.key_unsafe:    true
		Token.key_volatile:  true
	}
	assert keywords.len == 48
	for t in every_kind {
		assert t.is_keyword() == (t in keywords), 'is_keyword must be ${t in keywords} for ${t}'
	}
}

fn test_operator_predicates_match_their_exact_sets() {
	prefix := {
		Token.amp:     true
		Token.and:     true
		Token.arrow:   true
		Token.bit_not: true
		Token.minus:   true
		Token.mul:     true
		Token.not:     true
	}
	infix := {
		Token.amp:                  true
		Token.and:                  true
		Token.arrow:                true
		Token.div:                  true
		Token.eq:                   true
		Token.ge:                   true
		Token.gt:                   true
		Token.key_in:               true
		Token.key_is:               true
		Token.le:                   true
		Token.left_shift:           true
		Token.logical_or:           true
		Token.lt:                   true
		Token.minus:                true
		Token.mod:                  true
		Token.mul:                  true
		Token.ne:                   true
		Token.not_in:               true
		Token.not_is:               true
		Token.pipe:                 true
		Token.plus:                 true
		Token.power:                true
		Token.right_shift:          true
		Token.right_shift_unsigned: true
		Token.xor:                  true
	}
	postfix := {
		Token.dec: true
		Token.inc: true
	}
	assignment := {
		Token.and_assign:                  true
		Token.assign:                      true
		Token.decl_assign:                 true
		Token.div_assign:                  true
		Token.left_shift_assign:           true
		Token.minus_assign:                true
		Token.mod_assign:                  true
		Token.mul_assign:                  true
		Token.or_assign:                   true
		Token.plus_assign:                 true
		Token.power_assign:                true
		Token.right_shift_assign:          true
		Token.right_shift_unsigned_assign: true
		Token.xor_assign:                  true
	}
	overloadable := {
		Token.div:   true
		Token.eq:    true
		Token.ge:    true
		Token.gt:    true
		Token.le:    true
		Token.lt:    true
		Token.minus: true
		Token.mod:   true
		Token.mul:   true
		Token.ne:    true
		Token.pipe:  true
		Token.plus:  true
		Token.power: true
		Token.xor:   true
	}
	comparison := {
		Token.eq:     true
		Token.ge:     true
		Token.gt:     true
		Token.key_in: true
		Token.key_is: true
		Token.le:     true
		Token.lt:     true
		Token.ne:     true
		Token.not_in: true
		Token.not_is: true
	}
	for t in every_kind {
		assert t.is_prefix() == (t in prefix), 'is_prefix must be ${t in prefix} for ${t}'
		assert t.is_infix() == (t in infix), 'is_infix must be ${t in infix} for ${t}'
		assert t.is_postfix() == (t in postfix), 'is_postfix must be ${t in postfix} for ${t}'
		assert t.is_assignment() == (t in assignment), 'is_assignment must be ${t in assignment} for ${t}'
		assert t.is_overloadable() == (t in overloadable), 'is_overloadable must be ${t in overloadable} for ${t}'
		assert t.is_comparison() == (t in comparison), 'is_comparison must be ${t in comparison} for ${t}'
	}
}

fn test_binding_power_of_every_operator() {
	compare := [Token.eq, Token.ge, Token.gt, Token.key_in, Token.key_is, Token.le, Token.lt, Token.ne,
		Token.not_in, Token.not_is]
	sum := [Token.minus, Token.pipe, Token.plus, Token.xor]
	product := [Token.amp, Token.div, Token.left_shift, Token.mod, Token.mul, Token.right_shift,
		Token.right_shift_unsigned]
	assert Token.logical_or.left_binding_power() == .logical_or
	assert Token.logical_or.right_binding_power() == .logical_and
	assert Token.and.left_binding_power() == .logical_and
	assert Token.and.right_binding_power() == .compare
	for t in compare {
		assert t.left_binding_power() == .compare, '${t}'
		assert t.right_binding_power() == .sum, '${t}'
	}
	for t in sum {
		assert t.left_binding_power() == .sum, '${t}'
		assert t.right_binding_power() == .product, '${t}'
	}
	for t in product {
		assert t.left_binding_power() == .product, '${t}'
		assert t.right_binding_power() == .power, '${t}'
	}
	// ** is right-associative: both of its sides use the same level.
	assert Token.power.left_binding_power() == .power
	assert Token.power.right_binding_power() == .power
	// Every other binary operator is left-associative: its right level is the
	// level immediately above its left one.
	for t in [Token.logical_or, Token.and, Token.eq, Token.key_in, Token.plus, Token.pipe, Token.mul,
		Token.amp, Token.left_shift] {
		if t != Token.power {
			assert int(t.right_binding_power()) == int(t.left_binding_power()) + 1, '${t}'
		}
	}
	// Everything that is not a binary operator binds nothing.
	for t in [Token.name, Token.number, Token.assign, Token.lpar, Token.comma, Token.eof,
		Token.unknown, Token.key_fn, Token.string, Token.semicolon] {
		assert t.left_binding_power() == .lowest, '${t}'
		assert t.right_binding_power() == .lowest, '${t}'
	}
}
