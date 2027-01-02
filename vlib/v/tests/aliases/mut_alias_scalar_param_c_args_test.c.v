#include <ctype.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#flag -lm

fn C.fabs(f64) f64
fn C.labs(i64) i64
fn C.toupper(i32) i32
fn C.pow(f64, f64) f64
fn C.modf(f64, &f64) f64
fn C.memcpy(voidptr, voidptr, usize) voidptr
fn C.snprintf(&char, usize, &char, ...voidptr) i32

type Real = f64
type Num = int
type Code = i32

fn absolute(mut a Real) f64 {
	return C.fabs(a) + C.fabs(a) + C.fabs(-a)
}

fn letter(mut a Code) i32 {
	return C.toupper(a)
}

fn power(mut a Real, mut b Real) f64 {
	return C.pow(a, b)
}

fn fraction(mut a Real, mut whole Real) f64 {
	return C.modf(a, &whole)
}

fn generic_absolute[T](mut a T) T {
	$if T is f64 {
		return C.fabs(a)
	} $else {
		return int(C.labs(a))
	}
}

fn formatted(mut n Num, mut a Real) string {
	mut buffer := []u8{len: 32}
	unsafe {
		C.snprintf(&char(buffer.data), 32, c'%d %.2f', i32(n), a)
		return cstring_to_vstring(&char(buffer.data))
	}
}

fn copied[T](mut a T, b T) T {
	old := a
	unsafe { C.memcpy(&a, &b, sizeof(a)) }
	return old
}

fn test_value_arguments() {
	mut a := Real(-2.5)
	assert absolute(mut a) == 7.5
	mut code := Code(97)
	assert letter(mut code) == 65
	mut base := Real(2.0)
	mut exponent := Real(3.0)
	assert power(mut base, mut exponent) == 8.0
	mut x := -1.5
	assert generic_absolute(mut x) == 1.5
	mut i := -3
	assert generic_absolute(mut i) == 3
	mut values := [f64(-1.5), 2.0]
	mut total := 0.0
	for mut value in values {
		total += C.fabs(value)
	}
	assert total == 3.5
}

fn test_variadic_arguments() {
	mut n := Num(7)
	mut a := Real(1.25)
	assert formatted(mut n, mut a) == '7 1.25'
}

fn test_pointer_arguments() {
	mut a := Real(2.5)
	mut whole := Real(0.0)
	assert fraction(mut a, mut whole) == 0.5
	assert whole == Real(2.0)
	mut n := Num(1)
	assert copied(mut n, Num(5)) == Num(1)
	assert n == Num(5)
	mut s := 'old'
	assert copied(mut s, 'new') == 'old'
	assert s == 'new'
}
