#!/usr/bin/env python3
"""Regenerates the LZMA interop fixtures in this directory.

Fixture naming is NAME.EXT where NAME is <plain>.<variant>: the expected
plaintext of every variant is <plain>.bin, so all variants of the same
payload share one .bin file. Raw LZMA1 fixtures (.raw) additionally have
NAME.props with the 5-byte LZMA properties field.

Requires Python 3.3+ (the lzma module). Run from anywhere:

    python generate.py
"""
import lzma
import os
import shutil

HERE = os.path.dirname(os.path.abspath(__file__))


def text_data(n=8192):
    return (b'The quick brown fox jumps over the lazy dog. ' * 300)[:n]


def binary_data(n=8192):
    x = 0x9E3779B9
    out = bytearray()
    for _ in range(n):
        x = (x * 1664525 + 1013904223) & 0xFFFFFFFF
        out.append((x >> 24) & 0xFF)
    return bytes(out)


def lzma1(c):
    return [{'id': lzma.FILTER_LZMA1, **c}]


def props(c):
    d = (c['pb'] * 5 + c['lp']) * 9 + c['lc']
    return bytes([d]) + c['dict_size'].to_bytes(4, 'little')


def write(name, data):
    path = os.path.join(HERE, name)
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, 'wb') as f:
        f.write(data)


def clean():
    for name in os.listdir(HERE):
        if name.endswith(('.bin', '.lzma', '.xz', '.raw', '.props')):
            os.remove(os.path.join(HERE, name))
    invalid = os.path.join(HERE, 'invalid')
    if os.path.isdir(invalid):
        shutil.rmtree(invalid)


def main():
    clean()

    plains = {
        'text': text_data(),
        'binary': binary_data(),
        'empty': b'',
        'one': b'X',
        'zeros': b'\0' * 100000,
        'short_text': text_data(4096),
        'concat': text_data(1000) + binary_data(1000),
    }
    for name, data in plains.items():
        write(name + '.bin', data)

    # (fixture prefix, plaintext, LZMA1 filter options)
    cases = [
        ('text.default', 'text', dict(lc=3, lp=0, pb=2, dict_size=1 << 23)),
        ('text.lc0_pb0', 'text', dict(lc=0, lp=0, pb=0, dict_size=1 << 12)),
        ('text.lc4_pb4', 'text', dict(lc=4, lp=0, pb=4, dict_size=1 << 16)),
        ('text.lp2_pb1', 'text', dict(lc=2, lp=2, pb=1, dict_size=1 << 20)),
        ('binary.default', 'binary', dict(lc=3, lp=0, pb=2, dict_size=1 << 20)),
        ('empty.default', 'empty', dict(lc=3, lp=0, pb=2, dict_size=1 << 16)),
        ('one.default', 'one', dict(lc=3, lp=0, pb=2, dict_size=1 << 16)),
        ('zeros.default', 'zeros', dict(lc=3, lp=0, pb=2, dict_size=1 << 20)),
    ]
    text_props = cases[0][2]
    for name, plain_key, c in cases:
        plain = plains[plain_key]
        # .lzma alone, with the uncompressed size in the header
        write(name + '.lzma', lzma.compress(plain, format=lzma.FORMAT_ALONE, filters=lzma1(c)))
        # raw LZMA1 stream, terminated by an end marker
        write(name + '.raw', lzma.compress(plain, format=lzma.FORMAT_RAW, filters=lzma1(c)))
        write(name + '.props', props(c))
        # .xz container (LZMA2), CRC32 check; one per plaintext is enough
        if name.endswith('.default'):
            write(name + '.xz', lzma.compress(plain, format=lzma.FORMAT_XZ))

    # .lzma alone with an unknown size: props + 0xFFFF... + a raw stream
    # (raw LZMA1 carries an end marker).
    write('text.unknown_size.lzma', props(text_props) + b'\xff' * 8 + lzma.compress(
        plains['text'], format=lzma.FORMAT_RAW, filters=lzma1(text_props)))

    short = plains['short_text']
    write('short_text.crc64.xz', lzma.compress(short, format=lzma.FORMAT_XZ, check=lzma.CHECK_CRC64))
    write('short_text.sha256.xz', lzma.compress(short, format=lzma.FORMAT_XZ, check=lzma.CHECK_SHA256))
    write('short_text.no_check.xz', lzma.compress(short, format=lzma.FORMAT_XZ, check=lzma.CHECK_NONE))

    # Two concatenated .xz streams are one valid .xz file.
    write('concat.streams.xz', lzma.compress(plains['text'][:1000], format=lzma.FORMAT_XZ)
          + lzma.compress(plains['binary'][:1000], format=lzma.FORMAT_XZ))

    # A BCJ filter in front of LZMA2 is valid .xz that this module does not
    # support; the decoder must report a clear error.
    write('text.bcj.xz', lzma.compress(short, format=lzma.FORMAT_XZ, filters=[
        {'id': lzma.FILTER_X86},
        {'id': lzma.FILTER_LZMA2},
    ]))

    # Corrupted variants of one good stream, to exercise error handling.
    good = lzma.compress(short, format=lzma.FORMAT_XZ)
    write('invalid/bad_magic.xz', b'XX' + good[2:])
    write('invalid/truncated.xz', good[:len(good) // 2])
    write('invalid/bad_footer.xz', good[:-1] + bytes([good[-1] ^ 0xFF]))

    for root, _, files in os.walk(HERE):
        for name in sorted(files):
            if name.endswith(('.bin', '.lzma', '.xz', '.raw', '.props')):
                path = os.path.join(root, name)
                print('%-32s %7d' % (os.path.relpath(path, HERE), os.path.getsize(path)))


if __name__ == '__main__':
    main()
