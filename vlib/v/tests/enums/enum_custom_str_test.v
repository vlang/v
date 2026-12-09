enum Color {
	red
	green
}

fn (c Color) str() string {
	return 'color ${int(c)}'
}

type ColorAlias = Color

enum Level as u8 {
	low
	high
}

fn (l &Level) str() string {
	return 'level ${u8(*l)}'
}

enum Plain {
	one
	two
}

struct Pixel {
	color Color
	alias ColorAlias
	level Level
	plain Plain
}

interface Stringer {
	str() string
}

fn test_a_pointer_to_an_enum_uses_its_custom_str() {
	color := Color.green
	color_ptr := &color
	assert '${color_ptr}' == '&color 1'
	alias := ColorAlias(Color.green)
	alias_ptr := &alias
	assert '${alias_ptr}' == '&color 1'
}

fn test_the_automatic_str_of_a_boxed_struct_uses_the_custom_str_of_its_enums() {
	boxed := Stringer(Pixel{
		color: .green
		alias: Color.green
		level: .high
		plain: .two
	})
	assert boxed.str() == 'Pixel{
    color: color 1
    alias: color 1
    level: level 1
    plain: two
}'
}

struct Label {
	text string
}

fn (l &Label) str() string {
	return 'label ${l.text}'
}

struct Tagged {
	level &Level
	label &Label
}

fn test_the_custom_str_with_a_reference_receiver_is_used_through_a_pointer() {
	level := Level.high
	boxed := Stringer(Tagged{
		level: &level
		label: &Label{'a'}
	})
	assert boxed.str() == 'Tagged{
    level: level 1
    label: label a
}'
}
