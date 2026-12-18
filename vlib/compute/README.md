# compute

`compute` is the V-side contract for heterogeneous compute described by
[RFC 39](https://github.com/vlang/rfcs/pull/39). It does not talk to a GPU yet:
it defines the versioned metadata and manifest formats that a shader build
tool and a future device runtime share.

## Program metadata

A compiled program is described by a `ProgramMetadata` JSON document, usually
written as `program.vmeta` next to its artifacts:

```json
{
    "schema_version": 1,
    "source": {
        "language": "slang",
        "compiler": "slangc",
        "compiler_version": "2026.17",
        "source_hash": "..."
    },
    "targets": [
        {
            "format": "spirv",
            "profile": "",
            "artifact_path": "spirv/main.spv",
            "artifact_hash": "..."
        }
    ],
    "entry_points": [
        {
            "name": "main",
            "stage": "compute",
            "workgroup_size": [64, 1, 1],
            "resources": [
                {
                    "name": "values",
                    "kind": "structuredBuffer",
                    "access": "readWrite",
                    "group_or_set": 0,
                    "binding": 0,
                    "element_type": "float32",
                    "array_shape": "",
                    "minimum_size": 0,
                    "layout": ""
                }
            ],
            "required_capabilities": []
        }
    ]
}
```

`artifact_path` is always relative to the directory holding the metadata, so a
program directory can be moved as a unit. `artifact_hash` is a lowercase hex
SHA-256 of the artifact; an empty hash means that no hash was provided.

Use `read_metadata` / `decode_metadata` to load and validate a document,
`load_program` to also verify every artifact, and `encode` / `encode_pretty`
to write one back.

## Manifest

The optional `.vcompute` manifest is a TOML build description, not a shader
language:

```toml
version = 1

[[program]]
name = "vector_add"
source = "kernels/vector_add.slang"
entries = ["main"]
targets = ["spirv"]
```

`read_manifest` / `decode_manifest` parse and validate it. Source extensions
are limited to `.slang` and `.wgsl`.

## Limits

This is the Phase 1 contract only. There is no device, buffer, pipeline or
dispatch API in this module yet, and reflection is supplied by the shader
toolchain rather than inferred from the shader source. A program currently
records at most one artifact per target format, and WGSL sources do not carry
reflected resource bindings.
