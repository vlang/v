// Module html provides the trust type and the interpolation filter used by the
// `$html` template directive. A template escapes every interpolated value; `raw`
// (or a `Html` cast) marks a value as already-safe markup.
module html

import encoding.html as ehtml

// Html is a string that is trusted to be valid HTML. A `$html` template emits a
// value of this type verbatim; every other value is HTML-escaped.
pub type Html = string

// raw marks s as trusted HTML. A cast to Html has the same effect; both are the
// only ways to bypass `$html` escaping, so never pass unvalidated user input
// through either of them.
pub fn raw(s string) Html {
	return Html(s)
}

// filter renders one `$html` interpolation. A trusted Html value is emitted
// verbatim; every other value is HTML-escaped, including the .str() of a
// non-string. A `?Html` is trusted when present and renders as '' when none.
pub fn filter[T](x T) string {
	$if T is $option {
		if x != none {
			// Unwrapping through `or` loses the nominal type, so a `?html.Html` would
			// reach the recursive call as a plain string and be escaped. Trust it here.
			// This comparison is true even though `typeof(x).name` prints `?html.Html`:
			// the compiler folds it against the underlying name. Do not drop it.
			if typeof(x).name == 'html.Html' {
				return (x or { return '' }).str()
			}
			return filter(x or { return '' })
		}
		return ''
	} $else $if T is string {
		if typeof(x).name == 'html.Html' {
			return x
		}
		return ehtml.escape(x)
	} $else {
		return ehtml.escape(x.str())
	}
}
