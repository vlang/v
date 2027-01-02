module other

import aliases { OfAlias, OfInstance, OfQualified, OfSelected }

fn OfInstance.parse(text string) string {
	return 'own ${text}'
}

fn OfSelected.parse(text string) string {
	return 'own ${text}'
}

fn OfQualified.parse(text string) string {
	return 'own ${text}'
}

fn OfAlias.parse(text string) string {
	return 'own ${text}'
}

pub fn show_static_methods_of_aliases() string {
	return [OfInstance.parse('a'), OfSelected.parse('b'), OfQualified.parse('c'), OfAlias.parse('d')].join(' ')
}
