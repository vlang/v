# Code generation

Run `v generate model User name:string age:int` to generate an ORM model.
Model names use CamelCase; field names use lowercase letters, digits and underscores,
and cannot begin with a digit. Invalid fields are rejected before an output file is written.

Model filenames normally use snake_case. If V would treat the file as a test or select it
conditionally by platform, architecture or build flag, the generator uses hyphens instead.
For example, `v generate model LoadTest name:string` writes `models/load-test.v` and keeps the
table name `load_tests`.
