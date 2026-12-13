# Functions and globals with the same name

If a module defines a function called `hook` and another module declares a global
called `hook`, the bare name `hook` in the first module refers to its function.
This applies both to a call such as `hook(20)` and to passing `hook` as a callback.
Use the declaring module's name, such as `ctl.hook`, to refer to its public global.

If a module declares both a function and a global with the same name, the bare
name in that module still refers to its global.
