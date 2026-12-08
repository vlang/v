module driver

import v.flat
import v.pref
import v.types

fn prepare_meta_expressions(mut a flat.FlatAst, prefs &pref.Preferences) []types.TypeError {
	return []
}

fn prepare_deferred_meta_expressions(mut a flat.FlatAst, prefs &pref.Preferences,
	tc &types.TypeChecker) []types.TypeError {
	return []
}

fn finish_meta_expressions(mut a flat.FlatAst) {}
