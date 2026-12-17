# Standalone V script runner

Run `vsh --explain script.vsh` to see the execution route on standard error.
With `--mode=interpret`, a script that requires compilation reports `route=refused`,
prints the fallback reasons and exits with code 5 without compiling or running the script.
