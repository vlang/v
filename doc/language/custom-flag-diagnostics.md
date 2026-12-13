# Custom compile-time flag diagnostics

Pass `-d feature_name` to define a custom compile-time flag. If an undefined name appears
in a bare `$if feature_name`, the diagnostic suggests either defining it with `-d` or
using the optional form `$if feature_name ?`.

An optional flag is false when it is absent. Use its `$else` branch for a feature that
is enabled by default and removed by a flag:

```v
fn main() {
	$if minimal ? {
		println('minimal build')
	} $else {
		println('full build')
	}
}
```

Run this program normally for the full build, or with `v -d minimal run main.v` for
the minimal build. The optional form compiles in both cases.

A bare flag still requires its definition:

```v failcompile
fn main() {
	$if undefined_feature {
		println('enabled')
	}
}
```

The additional guidance does not define missing identifiers or change built-in conditions
such as `$if windows`. For whole files, `_d_feature_name.v` selects a file only when the
flag is present, while `_notd_feature_name.v` selects it only when the flag is absent.
