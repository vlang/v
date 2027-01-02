module lib

pub struct Box {
pub:
	z int
}

pub fn (b Box) names[U](u U) string {
	return 'lib box ${b.z} ${u}'
}

pub struct Wide {
	Box
}

pub fn (w Wide) names[U](u U) string {
	return 'lib wide ${u}'
}

pub type Other = Box

pub fn (o Other) names[U](u U) string {
	return 'lib other ${u}'
}

pub fn call_and_value[R, T](r R, x T) string {
	f := r.names[T]
	return f(x) + '|' + r.names[T](x) + '|' + r.names(x)
}
