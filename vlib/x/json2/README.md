## Description

`x.json2` is a backwards-compatible alias for the `json2` module in `vlib`,
kept so that existing `import x.json2` code keeps working. New code should
`import json2` directly.

```v
import x.json2

fn main() {
	encoded := json2.encode({
		'a': 1
	})
	println(encoded)
}
```
