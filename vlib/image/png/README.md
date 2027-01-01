# image.png

PNG decoding, configuration inspection, and lossless encoding. Importing this module registers PNG
with `image.decode`. See [image](../README.md) for examples and limits.

Apple optimized PNGs containing a `CgBI` chunk are unsupported. Both decoding and configuration
inspection return an error for them; Apple's `iDOT` ancillary chunk is accepted as metadata.

## PNG Third Edition metadata

`decode_with_metadata`, `decode_bytes_with_metadata`, `decode_config_with_metadata`, and
`decode_config_bytes_with_metadata` expose parsed `cICP`, `mDCV`, `cLLI`, `eXIf`, and `iDOT` chunks
on `Image.metadata` / `Metadata`. Unknown ancillary chunks are ignored safely; corrupt ancillary
CRCs cause the chunk to be skipped, while critical chunks must have valid CRCs. Duplicate
non-repeatable chunks, unknown critical chunks, invalid PNG-3 chunk lengths, out-of-order chunks
(`cICP`, `mDCV`, `cLLI`, and `eXIf` must precede `IDAT` and, except `eXIf`, `PLTE`), and oversized
or truncated image data are rejected with errors. `parse_chunks` and `make_chunk` are public for
tools that need chunk-level access.

## SaveOptions

`save_with_options` and `encode_to_bytes_with_options` configure indexed palettes (1/2/4/8-bit
`PLTE` with optional `tRNS`), deflate `compression_level` (0..9), scanline `filter`, Adam7
`interlace`, and `cICP`/`mDCV`/`cLLI`/`eXIf`/`iDOT` metadata chunks. Chunks are emitted in PNG-3
order: color-space chunks before `PLTE`, `tRNS` and `eXIf` before `IDAT`, and `iDOT` after `IDAT`.
