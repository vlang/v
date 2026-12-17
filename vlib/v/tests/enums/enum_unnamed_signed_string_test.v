enum UnnamedKind {
	first
	second
}

enum BackedKind as u32 {
	first
	second
}

fn test_unnamed_enum_formats_its_integer_value() {
	negative := -3
	kind := unsafe { UnnamedKind(negative) }
	assert kind.str() == '-3'
	assert '${kind}' == '-3'
	assert UnnamedKind.second.str() == 'second'

	unsigned := u32(4294967293)
	backed := unsafe { BackedKind(unsigned) }
	assert backed.str() == '4294967293'
}
