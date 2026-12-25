// vtest ownership
struct Limit {
	Error
	name string
}

fn convert(err IError) IError {
	if err is Limit {
		return err
	}
	return error('other')
}

fn test_return_ierror_after_smartcast() {
	assert convert(Limit{ name: 'a' }) is Limit
	assert convert(error('other')) is MessageError
}
