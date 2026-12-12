# OTA

Over-the-air firmware updates: parse a signed manifest, download an image,
verify it, and write it to an A/B slot with rollback.

## Manifest

A manifest is JSON with these fields:

| Field       | Type   | Meaning                                              |
| ----------- | ------ | ---------------------------------------------------- |
| `version`   | string | Human readable firmware version.                     |
| `url`       | string | Where to download the image.                         |
| `sha256`    | string | Hex SHA-256 digest of the image (64 characters).      |
| `signature` | string | Hex Ed25519 signature over the digest (128 chars).    |
| `size`      | u64    | Expected image size in bytes.                         |

`parse_manifest` rejects a manifest that is missing a field, has a zero size,
or has a malformed digest or signature.

```v
import x.ota

fn main() {
	digest := '0000000000000000000000000000000000000000000000000000000000000000'
	signature := '0000000000000000000000000000000000000000000000000000000000000000' +
		'0000000000000000000000000000000000000000000000000000000000000000'
	text := '{"version":"1.2.0","url":"https://example.com/fw.bin",' +
		'"sha256":"${digest}","signature":"${signature}","size":4}'
	manifest := ota.parse_manifest(text) or { panic(err) }
	println('${manifest.version}: ${manifest.size} bytes from ${manifest.url}')
}
```

## Updating a device

`update` fetches the manifest, downloads the image, verifies its size, digest
and signature, writes it to the slot and marks it bootable. If writing fails,
the slot is rolled back.

```v
import x.ota

fn install(public_key []u8) ! {
	mut slot := ota.new_file_slot('./firmware')!
	result := ota.update('https://updates.example.com/latest.json', public_key, mut slot)!
	println('installed ${result.version} (${result.image_size} bytes)')
}
```

## Slots

`Slot` is the interface a device implements to receive images:

```v
pub interface Slot {
mut:
	write_image(data []u8) !
	mark_bootable() !
	rollback() !
}
```

`FileSlot` is a ready-made implementation that stores `image.bin` and
`state.json` (`active`, `pending` or `bootable`) in a directory, keeping the
previous image for rollback:

```v
import x.ota

fn main() {
	mut slot := ota.new_file_slot('./firmware') or { panic(err) }
	slot.write_image('firmware bytes'.bytes()) or { panic(err) }
	println(slot.state())
	slot.mark_bootable() or { panic(err) }
	println(slot.state())
	slot.activate() or { panic(err) }
	println(slot.state())
}
```

## Security notes

- The image is authenticated with Ed25519 before anything is written to a
  slot, so a bad download never replaces a working image.
- The size is checked before hashing, and the digest before the signature.
- Keys are supplied by the caller; a device should ship with the vendor's
  public key baked into read-only storage.
