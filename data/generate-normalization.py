#!/usr/bin/env python3
"""Generate the vendored Nucleo matcher's single-letter search mappings."""

import argparse
from hashlib import sha256
from pathlib import Path
import re
from typing import NamedTuple

ROOT = Path(__file__).resolve().parents[1]
OUTPUT = ROOT / "vendor/nucleo-matcher/src/chars/normalize_data.rs"
UNICODE_VERSION = "16.0.0"
SNAPSHOT = ROOT / f"data/normalization-{UNICODE_VERSION}.txt"
SNAPSHOT_SHA256 = "7e5a643c395280cb634c3bef7d7108dc0b3ffd9173c37e5b87029740aeff635b"

# Keep the lookup regions separate to avoid allocating dense
# tables for the large gaps between Unicode blocks.
REGIONS = (
    range(0x00C0, 0x0370),
    range(0x1D00, 0x1F00),
    range(0x2070, 0x2185),
    # Lowercase partners of Ⱥ and Ⱦ live in Latin Extended-C. Both cases
    # need mappings so smart normalization recognizes a folded query.
    range(0x2C65, 0x2C67),
)

# Nucleo also matches letters by shape. Unicode decomposition alone cannot
# tell us that, for example, an open O or a sideways O should match O.
VARIANTS = {
    "B": "ᴃ",
    "D": "Ɖ",
    "E": "ƎƐ",
    "G": "ʛ",
    "L": "ᴌ",
    "M": "Ɯ",
    "N": "ᴎ",
    "O": "Ɔᴐ",
    "Q": "Ɋ",
    "R": "ʁᴙᴚ",
    "U": "Ʉ",
    "V": "Ʌ",
    "a": "ɐɑẚ",
    "c": "ʗↄ",
    "e": "ǝɘɛɜɝɞʚᴈ",
    "g": "ɡ",
    "h": "ɥʮ",
    "i": "ıᴉ",
    "j": "ȷɟ",
    "k": "ʞ",
    "m": "ɯɰᴟ",
    "o": "ɔɵᴑᴒᴓᴖᴗ",
    "r": "ɹɺɻɿ",
    "s": "ßſ",
    "t": "ʇ",
    "u": "ʉᴝᴞ",
    "v": "ʌ",
    "w": "ʍ",
    "y": "ʎ",
}


class Character(NamedTuple):
    name: str
    category: str
    nfd: str
    nfkd: str


def export_ucd():
    """Only maintainers updating the snapshot need a matching Python UCD."""
    import unicodedata as ucd

    if ucd.unidata_version != UNICODE_VERSION:
        raise SystemExit(f"Export needs Unicode {UNICODE_VERSION}, found {ucd.unidata_version}")

    def decomposition(form, char):
        return " ".join(f"{ord(c):04X}" for c in ucd.normalize(form, char))

    lines = [f"# Unicode {UNICODE_VERSION} | Code;Name;General_Category;NFD;NFKD"]
    for region in REGIONS:
        for code in region:
            char = chr(code)
            lines.append(";".join([
                f"{code:04X}", ucd.name(char, ""), ucd.category(char),
                decomposition("NFD", char), decomposition("NFKD", char),
            ]))
    raw = ("\n".join(lines) + "\n").encode("ascii")
    SNAPSHOT.write_bytes(raw)
    print(f"{sha256(raw).hexdigest()}  {SNAPSHOT.name}")


def load_ucd():
    """Read the pinned character properties without consulting the host UCD."""
    try:
        raw = SNAPSHOT.read_bytes()
    except FileNotFoundError:
        raise SystemExit(f"Missing Unicode snapshot: {SNAPSHOT}") from None
    if sha256(raw).hexdigest() != SNAPSHOT_SHA256:
        raise SystemExit(f"SHA-256 mismatch for {SNAPSHOT.name}")

    def decode(points):
        return "".join(chr(int(point, 16)) for point in points.split())

    records = {}
    for line in raw.decode("ascii").splitlines()[1:]:
        code, name, category, nfd, nfkd = line.split(";")
        records[chr(int(code, 16))] = Character(name, category, decode(nfd), decode(nfkd))
    return records


def unicode_letter(char, records):
    """Return one ASCII letter, keeping digraphs and nonletters distinct."""
    code = ord(char)
    record = records[char]
    name = record.name
    if 0x1D62 <= code <= 0x1D65 or 0x2070 <= code <= 0x209F:
        # Only super/subscripts use compatibility decomposition.
        base = record.nfkd
        return base if re.fullmatch("[A-Za-z]", base) else None

    if 0x00C0 <= code <= 0x024F or 0x1E00 <= code <= 0x1EFF:
        base, *marks = record.nfd
        if marks and all(records[mark].category.startswith("M") for mark in marks):
            # Ǿ and ẛ decompose to a non-ASCII base plus a combining mark.
            if base.isascii() and base.isalpha():
                return base
            return {"Ø": "O", "ø": "o", "ſ": "s"}.get(base)

    if (code <= 0x02AF or 0x2C60 <= code <= 0x2C7F) and record.category in ("Lu", "Ll"):
        # Letters with a stroke or hook often have no decomposition.
        match = re.fullmatch(r"LATIN (CAPITAL|SMALL) LETTER ([A-Z]) WITH .+", name)
        if match:
            return match[2] if match[1] == "CAPITAL" else match[2].lower()

    if 0x0363 <= code <= 0x036F:
        match = re.fullmatch(r"COMBINING LATIN SMALL LETTER ([A-Z])", name)
        if match:
            return match[1].lower()

    if 0x0250 <= code <= 0x02AF or 0x1D00 <= code <= 0x1D2B:
        match = re.fullmatch(r"LATIN LETTER SMALL CAPITAL ([A-Z])", name)
        if match:
            return match[1]
    return None


def generate():
    records = load_ucd()
    variants = {}
    for letter, chars in VARIANTS.items():
        if not re.fullmatch("[A-Za-z]", letter):
            raise ValueError(f"invalid search letter: {letter!r}")
        for char in chars:
            if char in variants or unicode_letter(char, records) is not None:
                raise ValueError(f"duplicate mapping for {char!r}")
            variants[char] = letter

    lines = ["// Generated by data/generate-normalization.py. Do not edit by hand."]
    for number, region in enumerate(REGIONS, 1):
        rows = []
        for code in region:
            char = chr(code)
            letter = variants.pop(char, None) or unicode_letter(char, records)
            if letter is not None:
                rows.append(f"    ('\\u{{{code:04X}}}', '{letter}'), // {records[char].name}")
        lines.extend(["", f"const DATA{number}: [(char, char); {len(rows)}] = [", *rows, "];"])
    if variants:
        raise ValueError(f"mappings outside lookup regions: {variants}")
    return "\n".join(lines) + "\n"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--check", action="store_true", help="fail if the committed tables differ")
    mode.add_argument("--export-ucd", action="store_true", help="refresh the pinned Unicode snapshot")
    args = parser.parse_args()
    if args.export_ucd:
        export_ucd()
        return
    generated = generate().encode("utf-8")
    if args.check:
        if not OUTPUT.exists() or OUTPUT.read_bytes() != generated:
            raise SystemExit(
                f"{OUTPUT.name} is stale (Unicode {UNICODE_VERSION}). "
                "Run python3 data/generate-normalization.py"
            )
    else:
        OUTPUT.write_bytes(generated)


if __name__ == "__main__":
    main()
