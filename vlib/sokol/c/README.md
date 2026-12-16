## Description

`sokol.c` holds the C interop and build configuration shared by the sokol
bindings: include paths for the bundled sokol headers, platform linker flags
(X11/EGL on Linux, OpenGL or D3D11 on Windows, Metal on macOS, ...) and the
`SOKOL_*` defines.

It has no public V API. Other `sokol.*` modules import it so that a program
links the right libraries. The Linux backend defaults to X11; compile with
`-d sokol_wayland` for Wayland. On Windows, `-d sokol_d3d11` selects D3D11
instead of OpenGL.
