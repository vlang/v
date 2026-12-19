# browser VM example

The mock page verifies the V control adapter without downloading an OS:

```sh
v -b js -path vlib -o dist/vm_probe.js vm_probe.v
v browser serve dist
```

For a real OS, replace the mock `V86` object in `index.html` with
`libv86.js`, then supply BIOS, VGA BIOS, and disk image URLs. `v86` can boot Linux and
several other x86 systems in a browser tab.
