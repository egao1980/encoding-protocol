"""Cross-implementation fixtures for the HPACK / QPACK tests.

HPACK blocks come from python-hyper `hpack`, QPACK exchanges from `pylsqpack` 1.1.3
(the ls-qpack C library). Field names and values are hex, so any octet fits.

usage: uv run --with hpack==4.2.0 --with pylsqpack==1.1.3 python -I tools/gen-header-fixtures.py tests/fixtures
"""
import os
import random
import sys

import hpack
import pylsqpack
from hpack.huffman import HuffmanEncoder
from hpack.huffman_constants import REQUEST_CODES, REQUEST_CODES_LENGTH

rng = random.Random(9204)

NAMES = [b"accept", b"accept-encoding", b"cache-control", b"content-type", b"cookie",
         b"user-agent", b"x-request-id", b"x-trace", b"set-cookie", b"etag", b"via",
         b"authorization", b"x-custom", b"location", b"date"]
VALUES = [b"*/*", b"gzip, deflate, br", b"no-cache", b"application/json", b"text/html",
          b"max-age=0", b"Mozilla/5.0 (X11; Linux x86_64)", b""]


def random_octets(low, high):
    n = rng.randint(low, high)
    alphabet = rng.choice([range(0x20, 0x7f), range(0, 256), b"abcdefghijklmnop0123456789-_=;"])
    return bytes(rng.choice(alphabet) for _ in range(n))


def random_fields():
    fields = []
    if rng.random() < 0.7:
        fields += [(b":method", rng.choice([b"GET", b"POST", b"PATCH"])),
                   (b":scheme", b"https"),
                   (b":path", rng.choice([b"/", b"/index.html", b"/api/" + random_octets(1, 12)])),
                   (b":authority", rng.choice([b"example.com", b"www.example.org"]))]
    else:
        fields.append((b":status", rng.choice([b"200", b"204", b"302", b"404", b"418"])))
    for _ in range(rng.randint(0, 8)):
        name = rng.choice(NAMES) if rng.random() < 0.8 else random_octets(1, 10).lower()
        value = rng.choice(VALUES) if rng.random() < 0.5 else random_octets(0, 60)
        fields.append((name, value))
    return fields


def hexs(octets):
    return '"' + octets.hex() + '"'


def sexp_fields(fields):
    return "(" + " ".join(f"({hexs(n)} {hexs(v)})" for n, v in fields) + ")"


def huffman_fixture(out):
    encoder = HuffmanEncoder(REQUEST_CODES, REQUEST_CODES_LENGTH)
    with open(os.path.join(out, "hpack-huffman.sexp"), "w") as f:
        f.write(";; (PLAIN-HEX HUFFMAN-HEX) from python-hyper hpack 4.2.0\n(\n")
        for low, high in [(0, 0), (1, 4), (5, 40), (100, 300)] * 10:
            plain = random_octets(low, high)
            f.write(f" ({hexs(plain)} {hexs(encoder.encode(plain))})\n")
        f.write(")\n")


def hpack_fixture(out):
    with open(os.path.join(out, "hpack-interop.sexp"), "w") as f:
        f.write(";; One HPACK connection from python-hyper hpack 4.2.0 (table 4096, Huffman on).\n")
        f.write(";; Each entry: (BLOCK-HEX FIELDS), FIELDS ((NAME-HEX VALUE-HEX) ...).\n(\n")
        encoder = hpack.Encoder()
        for i in range(60):
            fields = random_fields()
            if i == 30:
                encoder.header_table_size = 256
            block = encoder.encode([hpack.NeverIndexedHeaderTuple(n, v)
                                    if n == b"authorization" else (n, v)
                                    for n, v in fields])
            f.write(f" ({hexs(block)} {sexp_fields(fields)})\n")
        f.write(")\n")


def qpack_fixture(out):
    with open(os.path.join(out, "qpack-interop.sexp"), "w") as f:
        f.write(";; One QPACK connection from pylsqpack 1.1.3 (ls-qpack): peer decoder settings\n")
        f.write(";; 4096 octets, 16 blocked streams. Entries: (STREAM-ID ENCODER-STREAM-HEX\n")
        f.write(";; SECTION-HEX FIELDS). The first entry's encoder stream holds the settings.\n(\n")
        encoder = pylsqpack.Encoder()
        decoder = pylsqpack.Decoder(4096, 16)
        pending = encoder.apply_settings(4096, 16)
        for i in range(60):
            stream_id = 4 * i
            fields = random_fields()
            encoder_data, section = encoder.encode(stream_id, fields)
            encoder_data = pending + encoder_data
            pending = b""
            decoder.feed_encoder(encoder_data)
            acks, decoded = decoder.feed_header(stream_id, section)
            assert decoded == fields, (decoded, fields)
            encoder.feed_decoder(acks)
            f.write(f" ({stream_id} {hexs(encoder_data)} {hexs(section)} {sexp_fields(fields)})\n")
        f.write(")\n")


def main():
    out = sys.argv[1]
    huffman_fixture(out)
    hpack_fixture(out)
    qpack_fixture(out)


if __name__ == "__main__":
    main()
