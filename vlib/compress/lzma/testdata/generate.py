#!/usr/bin/env python3
"""Regenerates the LZMA interop fixtures in this directory.

Every compressed fixture NAME.EXT has a matching NAME.bin with the expected
plaintext. Raw LZMA1 fixtures (.raw) additionally have NAME.props with the
5-byte LZMA properties field.

Requires Python 3.3+ (the lzma module). Run from anywhere:

    python generate.py
"""
import lzma
import os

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
    with open(os.path.join(HERE, name), 'wb') as f:
        f.write(data)


def main():
    cases = {
        'text_default': (text_data(), dict(lc=3, lp=0, pb=2, dict_size=1 << 23)),
        'text_lc0_pb0': (text_data(), dict(lc=0, lp=0, pb=0, dict_size=1 << 12)),
        'text_lc4_pb4': (text_data(), dict(lc=4, lp=0, pb=4, dict_size=1 << 16)),
        'text_lp2_pb1': (text_data(), dict(lc=2, lp=2, pb=1, dict_size=1 << 20)),
        'binary_default': (binary_data(), dict(lc=3, lp=0, pb=2, dict_size=1 << 20)),
        'empty': (b'', dict(lc=3, lp=0, pb=2, dict_size=1 << 16)),
        'one_byte': (b'X', dict(lc=3, lp=0, pb=2, dict_size=1 << 16)),
        'zeros': (b'\0' * 100000, dict(lc=3, lp=0, pb=2, dict_size=1 << 20)),
    }

    for name, (plain, c) in cases.items():
        write(name + '.bin', plain)
        # .lzma alone, with the uncompressed size in the header
        write(name + '.lzma', lzma.compress(plain, format=lzma.FORMAT_ALONE, filters=lzma1(c)))
        # raw LZMA1 stream, terminated by an end marker
        write(name + '.raw', lzma.compress(plain, format=lzma.FORMAT_RAW, filters=lzma1(c)))
        write(name + '.props', props(c))
        # .xz container (LZMA2), CRC32 check
        write(name + '.xz', lzma.compress(plain, format=lzma.FORMAT_XZ))

    # .lzma alone with an unknown size: props + 0xFFFF... + a raw stream
    # (raw LZMA1 carries an end marker).
    c = cases['text_default'][1]
    write('alone_unknown.lzma', props(c) + b'\xff' * 8 + lzma.compress(
        cases['text_default'][0], format=lzma.FORMAT_RAW, filters=lzma1(c)))
    write('alone_unknown.bin', cases['text_default'][0])

    data = text_data(4096)
    write('xz_crc64.bin', data)
    write('xz_crc64.xz', lzma.compress(data, format=lzma.FORMAT_XZ, check=lzma.CHECK_CRC64))
    write('xz_sha256.bin', data)
    write('xz_sha256.xz', lzma.compress(data, format=lzma.FORMAT_XZ, check=lzma.CHECK_SHA256))
    write('xz_check_none.bin', data)
    write('xz_check_none.xz', lzma.compress(data, format=lzma.FORMAT_XZ, check=lzma.CHECK_NONE))

    # Two concatenated .xz streams are one valid .xz file.
    first = lzma.compress(text_data(1000), format=lzma.FORMAT_XZ)
    second = lzma.compress(binary_data(1000), format=lzma.FORMAT_XZ)
    write('xz_concat.bin', text_data(1000) + binary_data(1000))
    write('xz_concat.xz', first + second)

    # A BCJ filter in front of LZMA2 is valid .xz that this module does not
    # support; the decoder must report a clear error.
    write('xz_bcj.bin', data)
    write('xz_bcj.xz', lzma.compress(data, format=lzma.FORMAT_XZ, filters=[
        {'id': lzma.FILTER_X86},
        {'id': lzma.FILTER_LZMA2},
    ]))

    # Corrupted variants of one good stream, to exercise error handling.
    good = lzma.compress(data, format=lzma.FORMAT_XZ)
    write('xz_bad_magic.xz', b'XX' + good[2:])
    write('xz_truncated.xz', good[:len(good) // 2])
    write('xz_bad_check.xz', good[:-1] + bytes([good[-1] ^ 0xFF]))

    for name in sorted(os.listdir(HERE)):
        if name.endswith(('.bin', '.lzma', '.xz', '.raw', '.props')):
            print('%-24s %7d' % (name, os.path.getsize(os.path.join(HERE, name))))


if __name__ == '__main__':
    main()
