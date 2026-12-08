## Description

`x.x11` contains raw X11 C bindings: type aliases for X11 identifiers
(`Atom`, `Colormap`, `Time`, `VisualID`, `Window`), opaque handles such as
`C.Display`, and the Xlib event structs (`XButtonEvent`, `XClientMessageEvent`,
`XCrossingEvent`, `XFocusChangeEvent`, `XDestroyWindowEvent`, ...) together
with the Xlib functions used to open a display, create windows and read
events.

It is only usable on systems with an X11 server and the X11 development
libraries, typically Linux and other Unix-like targets.
