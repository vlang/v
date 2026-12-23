module enumhelperdecoy

pub type Word = u16

pub comptime fn offset(value int) int {
	return value + 100
}
