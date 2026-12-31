fn foo() string {
	return 'zzz'
}

fn main() {
	assert foo() == 'www'
	println('unreachable')
}
