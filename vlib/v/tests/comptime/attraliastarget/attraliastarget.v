module attraliastarget

@[attribute]
pub struct Label {
pub:
	text string
}

// Same shares its name with a type of the importing test.
@[deprecated: 'module']
pub struct Same {}

pub type SameAlias = Same

@[Label: 'imported']
pub struct Labelled {}

pub type LabelledAlias = Labelled

// attribute_names returns `name:arg` for every attribute of `T`.
pub fn attribute_names[T]() []string {
	mut names := []string{}
	$for attr in T.attributes {
		names << '${attr.name}:${attr.arg}'
	}
	return names
}

// label_text returns the text of the `Label` attribute of `T`.
pub fn label_text[T]() string {
	mut text := ''
	$for attr in T.attributes {
		$if attr is Label {
			text = attr.text
		}
	}
	return text
}
