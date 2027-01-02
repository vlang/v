module main

import limits { Level, Limits }

struct Point {
	x int
	y int
}

struct User {
	name string
	age  int = User.max_age
}

const User.max_age = 150
const User.twice = User.max_age * 2
const User.greeting = 'hello'
const User.ratio = 1.5
const User.names = ['a', 'b']
const User.origin = Point{1, 2}
const User.buffer = 4
const User.max = 77
const User.label = 'user'
const User.computed = compute(3)

fn compute(n int) int {
	return n * n
}

fn User.new() User {
	return User{
		name: 'new'
	}
}

fn (u User) limit() int {
	return User.max_age
}

enum Color {
	red
	green
}

const Color.default = Color.green

type Value = int | string

const Value.zero = Value(0)

interface Shape {
	area() int
}

const Shape.sides = 3

type Account = User
type OldAccount = Account

struct Box[T] {
	value T
}

const Box.capacity = 10

struct Buffer {
	data  [User.buffer]int
	other [limits.Limits.max]u8
}

// A module constant and a local variable can have the name of a type constant.
const buffer = 1

fn max_age_of[T]() int {
	return T.max_age
}

fn capacity_of[T](_ T) int {
	return T.capacity
}

fn test_values() {
	assert User.max_age == 150
	assert User.twice == 300
	assert User.greeting + '!' == 'hello!'
	assert User.greeting.to_upper() == 'HELLO'
	assert '${User.ratio}' == '1.5'
	assert User.names == ['a', 'b']
	assert User.names.len == 2
	assert User.origin.y == 2
	assert User.computed == 9
	assert Color.default == .green
	assert Value.zero is int
	assert Shape.sides == 3
}

fn test_type_constants_live_next_to_other_names() {
	max_age := 1
	assert max_age + User.max_age == 151
	assert buffer == 1
	assert User.new().age == 150
	assert User.new().limit() == 150
	make := User.new
	assert make().name == 'new'
}

fn test_aliases_have_the_constants_of_their_type() {
	assert Account.max_age == 150
	assert OldAccount.max_age == 150
}

fn test_constants_of_generic_types() {
	assert Box.capacity == 10
	assert Box[int].capacity == 10
	assert capacity_of(Box[string]{}) == 10
}

fn test_generic_functions() {
	assert max_age_of[User]() == 150
	assert max_age_of[Account]() == 150
	assert limits.max_of[User]() == 77
	assert limits.max_of[Limits]() == 4
	assert limits.label_of(User{}) == 'user:4'
	assert limits.label_of(Limits{}) == 'limits:6'
}

fn test_fixed_array_lengths() {
	a := [User.buffer]int{}
	assert a.len == 4
	assert Buffer{}.data.len == 4
	assert Buffer{}.other.len == 4
	b := [Limits.max]int{}
	assert b.len == 4
	assert limits.buffer().len == 4
	assert sizeof([User.buffer]u8) == 4
}

fn test_expressions_that_need_a_constant() {
	mut total := 0
	for i in 0 .. User.buffer {
		total += i
	}
	assert total == 6
	matched := match 150 {
		User.max_age { 'max_age' }
		else { 'other' }
	}
	assert matched == 'max_age'
	imported := match 4 {
		limits.Limits.max { 'max' }
		else { 'other' }
	}
	assert imported == 'max'
	get := fn () int {
		return User.max_age
	}
	assert get() == 150
}

fn test_imported_constants() {
	assert limits.Limits.max == 4
	assert limits.Limits.table == [4, 2]
	assert limits.Limits.label == 'limits'
	assert limits.Level.default == .high
	assert limits.secret() == 9
	// The type is imported by name.
	assert Limits.half == 2
	assert Level.default == Level.high
}
