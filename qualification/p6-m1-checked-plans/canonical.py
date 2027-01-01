"""Independent implementation of the published native descriptor byte format.

Uses Python integers, fractions, UTF-8, and hashlib. It imports no native code
and does not reuse historical R serialization or R identity digests.
"""

from __future__ import annotations

import hashlib
import re
from fractions import Fraction

HEADER = b"SimLang-Canonical-v1\0"
MAX_BYTES = 4 * 1024 * 1024
MAX_DEPTH = 256


def require(condition: bool, message: str) -> None:
    if not condition:
        raise AssertionError(message)


def frame(value: bytes) -> bytes:
    return len(value).to_bytes(8, "big") + value


def encode_value(value, depth: int = 0) -> bytes:
    require(depth <= MAX_DEPTH, "canonical depth bound")
    if value is None:
        return b"\x00"
    if isinstance(value, bool):
        return b"\x01" + bytes([int(value)])
    if isinstance(value, int):
        return b"\x02" + frame(str(value).encode("ascii"))
    if isinstance(value, str):
        return b"\x03" + frame(value.encode("utf-8"))
    if isinstance(value, bytes):
        return b"\x04" + frame(value)
    if isinstance(value, list):
        return b"\x05" + len(value).to_bytes(8, "big") + b"".join(
            encode_value(child, depth + 1) for child in value
        )
    if isinstance(value, dict):
        require(all(isinstance(key, str) for key in value), "record keys are text")
        fields = sorted(value.items(), key=lambda item: item[0].encode("utf-8"))
        return b"\x06" + len(fields).to_bytes(8, "big") + b"".join(
            frame(key.encode("utf-8")) + encode_value(child, depth + 1)
            for key, child in fields
        )
    if isinstance(value, Fraction):
        return b"\x07" + frame(str(value.numerator).encode("ascii")) + frame(
            str(value.denominator).encode("ascii")
        )
    raise AssertionError(f"unsupported canonical value: {type(value).__name__}")


def canonical_bytes(domain: str, value) -> bytes:
    require(bool(re.fullmatch(r"[A-Za-z0-9._/-]{1,128}", domain)), "canonical domain")
    encoded = HEADER + frame(domain.encode("ascii")) + encode_value(value)
    require(len(encoded) <= MAX_BYTES, "canonical byte bound")
    return encoded


class Decoder:
    def __init__(self, data: bytes):
        require(len(data) <= MAX_BYTES, "canonical byte bound")
        self.data = data
        self.offset = 0

    def take(self, count: int) -> bytes:
        require(0 <= count <= len(self.data) - self.offset, "truncated canonical bytes")
        value = self.data[self.offset : self.offset + count]
        self.offset += count
        return value

    def count(self) -> int:
        return int.from_bytes(self.take(8), "big")

    def framed(self) -> bytes:
        return self.take(self.count())

    def integer(self) -> int:
        text = self.framed().decode("ascii")
        require(bool(re.fullmatch(r"0|-?[1-9][0-9]*", text)), "noncanonical integer")
        return int(text)

    def value(self, depth: int = 0):
        require(depth <= MAX_DEPTH, "canonical depth bound")
        tag = self.take(1)[0]
        if tag == 0:
            return None
        if tag == 1:
            value = self.take(1)[0]
            require(value in (0, 1), "noncanonical Boolean")
            return bool(value)
        if tag == 2:
            return self.integer()
        if tag == 3:
            return self.framed().decode("utf-8")
        if tag == 4:
            return self.framed()
        if tag == 5:
            count = self.count()
            require(count <= len(self.data) - self.offset, "unbounded canonical list")
            return [self.value(depth + 1) for _ in range(count)]
        if tag == 6:
            count = self.count()
            require(count <= len(self.data) - self.offset, "unbounded canonical record")
            result = {}
            previous = None
            for _ in range(count):
                raw = self.framed()
                require(previous is None or previous < raw, "unordered or duplicate record key")
                previous = raw
                key = raw.decode("utf-8")
                result[key] = self.value(depth + 1)
            return result
        if tag == 7:
            numerator = self.integer()
            denominator = self.integer()
            require(denominator > 0, "nonpositive exact denominator")
            value = Fraction(numerator, denominator)
            require(value.numerator == numerator and value.denominator == denominator,
                    "unreduced exact rational")
            return value
        raise AssertionError(f"unknown canonical tag {tag}")


def decode(data: bytes):
    decoder = Decoder(data)
    require(decoder.take(len(HEADER)) == HEADER, "canonical schema header")
    domain = decoder.framed().decode("ascii")
    value = decoder.value()
    require(decoder.offset == len(data), "trailing canonical bytes")
    require(canonical_bytes(domain, value) == data, "canonical round trip")
    return domain, value


def verify_identity(identity: dict, domain: str, descriptor) -> None:
    require(set(identity) == {"schema", "domain", "sha256", "canonical_hex"},
            "identity fields")
    require(identity["schema"] == "SimLang-Canonical-v1", "identity schema")
    require(identity["domain"] == domain, "identity domain")
    encoded = canonical_bytes(domain, descriptor)
    require(identity["canonical_hex"] == encoded.hex(), "canonical descriptor bytes")
    require(identity["sha256"] == hashlib.sha256(encoded).hexdigest(),
            "independent SHA-256 identity")
    require(decode(encoded) == (domain, descriptor), "independent typed decoding")
