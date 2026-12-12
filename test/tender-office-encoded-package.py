#!/usr/bin/env python3
"""Wire-level oracle; no Habu/ZEN imports or generated manifest."""
import argparse
from pathlib import Path
from posixpath import basename, dirname, join, normpath
from urllib.parse import unquote, urlsplit
from xml.etree import ElementTree as ET
from zipfile import ZipFile

PKG = "{http://schemas.openxmlformats.org/package/2006/relationships}"
REL = ("http://schemas.openxmlformats.org/officeDocument/2006/relationships",
       "http://purl.oclc.org/ooxml/officeDocument/relationships")
WORD = ("http://schemas.openxmlformats.org/wordprocessingml/2006/main",
        "http://purl.oclc.org/ooxml/wordprocessingml/main")
SHEET = ("http://schemas.openxmlformats.org/spreadsheetml/2006/main",
         "http://purl.oclc.org/ooxml/spreadsheetml/main")
ENC = ("utf-8", "utf-8", "utf-16le", "utf-16be", "utf-16le", "utf-16be")
BOM = (b"", b"\xef\xbb\xbf", b"\xff\xfe", b"\xfe\xff", b"", b"")
ORIGINAL = "Café 😀 & < €"
FILLED = "Bé 😀 & < ✓"


def load(path):
    with ZipFile(path) as package:
        assert package.testzip() is None, path
        entries = package.namelist()
        assert len(entries) == len(set(entries))
        return {name: package.read(name) for name in entries}


def relationship(parts, owner, strict, kind, rid=None):
    name = join(dirname(owner), "_rels", basename(owner) + ".rels")
    root = ET.fromstring(parts[name])
    candidates = [node for node in root.findall(PKG + "Relationship")
                  if node.attrib["Type"] == REL[strict] + "/" + kind
                  and (rid is None or node.attrib["Id"] == rid)]
    assert len(candidates) == 1
    target = urlsplit(candidates[0].attrib["Target"])
    assert not target.scheme and not target.netloc
    path = target.path
    path = path[1:] if path.startswith("/") else join(dirname(owner), path)
    result = unquote(normpath(path), errors="strict")
    assert result in parts
    return result


def wire(raw, mode):
    codec, bom = ENC[mode], BOM[mode]
    if bom:
        assert raw.startswith(bom)
    else:
        assert not raw.startswith(tuple(b for b in BOM if b))
    text = raw[len(bom):].decode(codec)
    expected = {2: "UTF-16", 3: "UTF-16", 4: "UTF-16LE", 5: "UTF-16BE"}.get(mode)
    if expected:
        assert text.startswith(f"<?xml version='1.0' encoding='{expected}'?>"), text[:80]
    else:
        assert text.startswith("<") and not text.startswith("<?xml")
    return ET.fromstring(text)


def observe(parts, fmt, strict, mode):
    main = relationship(parts, "", strict, "officeDocument")
    assert main == f"pkg/€/{'main' if fmt == 'docx' else 'book'}.xml"
    root = wire(parts[main], mode)
    if fmt == "docx":
        w = "{" + WORD[strict] + "}"
        assert root.tag == w + "document"
        return main, root.find(f"{w}body/{w}p/{w}r/{w}t").text
    s = "{" + SHEET[strict] + "}"
    assert root.tag == s + "workbook"
    sheet = root.find(f"{s}sheets/{s}sheet")
    assert sheet.attrib["name"] == "Details"
    part = relationship(parts, main, strict, "worksheet", sheet.attrib["{" + REL[strict] + "}id"])
    assert part == "pkg/tab/€.xml"
    cell = wire(parts[part], mode).find(f"{s}sheetData/{s}row/{s}c")
    assert cell.attrib == {"r": "B3", "t": "inlineStr"}
    return part, cell.find(f"{s}is/{s}t").text


def negative(parts, fmt, strict, mode):
    main = relationship(parts, "", strict, "officeDocument")
    raw = parts[main]
    if mode == 6:
        assert raw.startswith(BOM[2]) and len(raw) % 2 == 1
        try:
            raw[len(BOM[2]):].decode("utf-16le")
        except UnicodeDecodeError:
            return
        raise AssertionError("expected invalid UTF-16 odd length")
    if mode == 7:
        if fmt == "xlsx":
            # In Excel the ASCII workbook root parses; the related worksheet
            # carries the mismatched declaration and non-ASCII value.
            raw.decode("ascii")
            raw = parts["pkg/tab/€.xml"]
        assert raw.startswith(b"<?xml version='1.0' encoding='US-ASCII'?>")
        try:
            raw.decode("ascii")
        except UnicodeDecodeError:
            return
        raise AssertionError("expected literal non-ASCII under US-ASCII declaration")
    if mode == 8:
        assert raw.startswith(b"\x00<\x00?")
        assert raw.decode("utf-16be").startswith("<?xml version='1.0' encoding='UTF-16LE'?>")
        return
    raise AssertionError((fmt, strict, mode))


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("src", type=Path)
    p.add_argument("--filled", type=Path,
                   help="independently verify output of Zen's office-encoded-read.f")
    args = p.parse_args()
    expected = {f"{fmt}-{strict}-{mode}.{fmt}" for fmt in ("docx", "xlsx")
                for strict in range(2) for mode in range(9)}
    assert {path.name for path in args.src.iterdir()} == expected
    if args.filled:
        positives = {name for name in expected if int(name.split(".")[0][-1]) < 6}
        assert {path.name for path in args.filled.iterdir()} == positives
    for name in sorted(expected):
        fmt, strict, mode = name.split(".")[0].split("-")
        strict, mode = int(strict), int(mode)
        parts = load(args.src / name)
        if mode >= 6:
            negative(parts, fmt, strict, mode)
            continue
        part, value = observe(parts, fmt, strict, mode)
        assert value == ORIGINAL, (name, value)
        if args.filled is None:
            continue
        after = load(args.filled / name)
        assert after.keys() == parts.keys(), name
        outpart, value = observe(after, fmt, strict, mode)
        assert (outpart, value) == (part, FILLED), (name, outpart, value)
        assert all(after[k] == b for k, b in parts.items() if k != part), (name, "unrelated ZIP part changed")
    print("36 Office wire witnesses: 24 positive files and 12 deliberate encoding faults")
    if args.filled:
        print("24 edited packages retain their encoding, physical destinations and byte-identical unrelated parts")


if __name__ == "__main__":
    main()
