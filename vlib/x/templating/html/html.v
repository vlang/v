// Module html provides the trust type and the interpolation filter used by the
// `$html` template directive. A template escapes every interpolated value; `raw`
// marks a value as already-safe markup.
module html

import encoding.html as ehtml

// Html wraps a string that is trusted to be valid HTML. A `$html` template emits a
// value of this type verbatim; every other value is HTML-escaped. The underlying
// string is private and the struct is `@[noinit]`, so `raw` is the only way to
// construct a trusted value.
@[noinit]
pub struct Html {
	s string
}

// raw marks s as trusted HTML. It is the only way to bypass `$html` escaping, so
// never pass unvalidated user input through it.
pub fn raw(s string) Html {
	return Html{ s: s }
}

// str returns the underlying markup as a plain string. Passing the result to a
// `$html` interpolation loses its trusted status and escapes it again.
pub fn (h Html) str() string {
	return h.s
}

// filter renders one `$html` `@{...}` interpolation. A trusted Html value is emitted
// verbatim; every other value is HTML-escaped, including the .str() of a
// non-string. A `?Html` is trusted when present and renders as '' when none.
// Sum types are not trusted implicitly: they are escaped through .str().
pub fn filter[T](x T) string {
	$if T is Html {
		return x.s
	} $else $if T is $option {
		return filter(x or { return '' })
	} $else $if T is string {
		return ehtml.escape(x)
	} $else {
		return ehtml.escape(x.str())
	}
}
