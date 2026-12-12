#!/usr/bin/env python3
"""Independent physical check of the native header/footer VML witness."""
import argparse
import posixpath
import struct
import zlib
from pathlib import Path
from xml.etree import ElementTree as ET
from zipfile import ZipFile

S = "{http://schemas.openxmlformats.org/spreadsheetml/2006/main}"
R = "{http://schemas.openxmlformats.org/officeDocument/2006/relationships}"
V = "{urn:schemas-microsoft-com:vml}"
O = "{urn:schemas-microsoft-com:office:office}"
LAYOUT = {
    "sheetPr", "printOptions", "pageMargins", "pageSetup", "rowBreaks", "colBreaks",
    "phoneticPr", "conditionalFormatting", "ignoredErrors", "sortState", "dataConsolidate",
    "sheetCalcPr", "cellWatches", "webPublishItems", "tableParts",
}


def require(value, description):
    if not value:
        raise ValueError(description)


def target(source, rel):
    return posixpath.normpath(posixpath.join(posixpath.dirname(source), rel["Target"]))


def png(image):
    require(image.startswith(b"\x89PNG\r\n\x1a\n"), "bad PNG signature")
    ptr = 8
    tags = []
    pixels = bytearray()
    while ptr < len(image):
        size, tag = struct.unpack_from("!I4s", image, ptr)
        data = image[ptr+8:ptr+8+size]
        expected = struct.unpack_from("!I", image, ptr+8+size)[0]
        require(zlib.crc32(tag+data) == expected, "bad PNG chunk CRC")
        tags.append(tag)
        if tag == b"IHDR":
            require(struct.unpack("!2I5B", data) == (1, 1, 8, 2, 0, 0, 0), "unexpected image geometry")
        if tag == b"IDAT":
            pixels.extend(zlib.decompress(data))
        ptr += size + 12
    require(tags == [b"IHDR", b"IDAT", b"IEND"] and pixels == b"\x00\x10\x2c\x4d", "bad fixture raster")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("package", type=Path)
    args = parser.parse_args()
    with ZipFile(args.package) as z:
        require(z.testzip() is None and len(z.namelist()) == len(set(z.namelist())), "invalid ZIP")
        p = "xl/worksheets/sheet1.xml"
        sheet = ET.fromstring(z.read(p))
        names = [child.tag.removeprefix(S) for child in sheet]
        require(len(names) == len(set(names)), "duplicate direct worksheet witness")
        require(set(names) == LAYOUT | {"sheetData", "headerFooter", "legacyDrawingHF", "unrecognizedLayoutSentinel"},
                "one or more named worksheet skip witnesses missing")
        require(sheet.find(S+"legacyDrawingHF").attrib[R+"id"] == "rId1", "wrong header/footer drawing reference")
        rels = ET.fromstring(z.read("xl/worksheets/_rels/sheet1.xml.rels"))
        require(len(rels) == 1 and rels[0].attrib["Id"] == "rId1" and
                rels[0].attrib["Type"].endswith("/vmlDrawing"), "wrong relationship kind/scope")
        vml = target(p, rels[0].attrib)
        require(vml == "xl/drawings/vmlHeader.vml", "incorrect resolved VML member")
        header = ET.fromstring(z.read(vml))
        shapes = {node.attrib["id"]: node.find(V+"imagedata").attrib for node in header.findall(V+"shape")}
        require(shapes == {"LH": {O+"relid": "rId1"}, "RH": {R+"id": "rId1"}, "CF": {R+"id": "rId2"}},
                "missing or incorrect distinct picture reference")
        rels = ET.fromstring(z.read("xl/drawings/_rels/vmlHeader.vml.rels"))
        rels = {row.attrib["Id"]: row.attrib for row in rels}
        require(all(row["Type"].endswith("/image") for row in rels.values()), "VML relationship not an image")
        good, bad = [target(vml, rels[r]) for r in ("rId1", "rId2")]
        require(good == "xl/media/logo.png" and bad not in z.namelist(), "missing valid or absent broken image witness")
        png(z.read(good))
    print("Independent XLSX header VML check passed: 15 layout tags, valid PNG and deliberately absent target")


if __name__ == "__main__":
    main()
