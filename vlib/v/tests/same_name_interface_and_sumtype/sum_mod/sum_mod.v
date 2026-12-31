module sum_mod

// Any is the namesake sum type used by the regression fixture.
pub type Any = int | string

// describe reports which Any variant it receives.
pub fn describe(a Any) string {
	return match a {
		int { 'int' }
		string { 'string' }
	}
}

pub type Choice = string | int

pub type Mixed = string | int

pub type Items = string | int

pub type Box[T] = string | T

pub type Own = string | int

pub type Part = string | int

pub struct Names {
pub:
	n int = 3
}

pub type Error = string | int

pub fn new_error() Error {
	return Error{}
}

// Outer has a namesake struct in the main module.
pub type Outer = string | int

// Failed is the same for a struct with a default of the builtin Error.
pub type Failed = string | int
