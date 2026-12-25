module js

// es.v selects the ECMAScript target of the emitted JavaScript.
//
// The emitter produces a small set of ES2015+ constructs (let/const, arrow
// callbacks, for...of, `**`, Object.values, Array.includes); each one that the
// selected target predates is lowered to an ES5-compatible spelling. The
// default target is `.latest`, which keeps the output exactly as before the
// selection existed.

// EsVersion is the ECMAScript target requested with `-es <version>`.
// Members are declared oldest to newest so `at_least` is an ordinal compare.
pub enum EsVersion {
	es5
	es2015
	es2016
	es2017
	es2018
	es2019
	es2020
	es2021
	es2022
	latest
}

// es_version_values lists the accepted `-es` values for error messages.
pub const es_version_values = '5, 2015-2022, or latest'

// parse_es_version maps a `-es` argument to its target. It accepts bare years,
// `es`-prefixed spellings, the ES5/ES6 names, and `latest`/`next`.
pub fn parse_es_version(value string) ?EsVersion {
	match value.trim_space().to_lower() {
		'5', 'es5', '2009' {
			return .es5
		}
		'6', 'es6', '2015', 'es2015' {
			return .es2015
		}
		'2016', 'es2016' {
			return .es2016
		}
		'2017', 'es2017' {
			return .es2017
		}
		'2018', 'es2018' {
			return .es2018
		}
		'2019', 'es2019' {
			return .es2019
		}
		'2020', 'es2020' {
			return .es2020
		}
		'2021', 'es2021' {
			return .es2021
		}
		'2022', 'es2022' {
			return .es2022
		}
		'latest', 'next' {
			return .latest
		}
		else {
			return none
		}
	}
}

// at_least reports whether this target is at least `minimum`.
pub fn (version EsVersion) at_least(minimum EsVersion) bool {
	return int(version) >= int(minimum)
}

// decl_keyword is the declaration keyword for the selected target: `let` or
// `const` on ES2015+, plain `var` on ES5.
fn (g &Gen) decl_keyword(is_const bool) string {
	if !g.es_version.at_least(.es2015) {
		return 'var'
	}
	return if is_const { 'const' } else { 'let' }
}
