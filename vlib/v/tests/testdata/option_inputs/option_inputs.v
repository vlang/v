module option_inputs

pub struct Null {}

pub type Value = []Value | bool | int | map[string]Value | string | Null
