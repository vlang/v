# Script preparation and fallback

The paired compiler reads changed scripts from a private snapshot. The runner passes the
original directory with the internal `-vsh-resource-dir DIR` option for scripts that use
`$embed_file`. Relative paths and `@VMODROOT` then resolve from the original script location.
Imported files resolve their own resources normally.
