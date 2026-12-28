# Code generation

Run `v generate model User name:string age:int` to generate an ORM model.
Model names use CamelCase. Field names start with a lowercase letter and may contain
lowercase letters, digits and underscores. A lone `_` is also allowed.
V keywords are invalid field names.
The generator rejects invalid fields before writing a file.

Model filenames normally use snake_case. If V would treat the file as a test or select it
conditionally by platform, architecture or build flag, the generator uses hyphens instead.
For example, `v generate model LoadTest name:string` writes `models/load-test.v` and keeps the
table name `load_tests`.
