module errors

// as_type returns err as a value of type T if err holds T, or none otherwise.
// It is the generic form of `if err is T` for IError values and mirrors Go's
// errors.AsType[T]. T can be a concrete error type or a pointer type such as
// &MyError that implements IError (e.g. by embedding MessageError and defining
// msg on the pointer receiver).
pub fn as_type[T](err IError) ?T {
	if err is T {
		return err
	}
	return none
}
