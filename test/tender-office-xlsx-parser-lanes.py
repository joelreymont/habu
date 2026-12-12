#!/usr/bin/env python3
"""Independently verify a native XLSX parser witness and plant branch regressions."""
import argparse
import io
from pathlib import Path
from xml.etree import ElementTree as ET
from zipfile import ZipFile

S = "{http://schemas.openxmlformats.org/spreadsheetml/2006/main}"
R = "{http://schemas.openxmlformats.org/officeDocument/2006/relationships}"
SHEET = "xl/worksheets/sheet1.xml"
SHEET_RELS = "xl/worksheets/_rels/sheet1.xml.rels"


def require(test, lane):
    if not test:
        raise ValueError(lane)


def attrs(root, path, attribute):
    return [elem.attrib.get(attribute) for elem in root.findall(path)]


def verify(package):
    with ZipFile(package) as z:
        require(z.testzip() is None, "invalid package CRC")
        require(len(z.namelist()) == len(set(z.namelist())), "duplicate members")
        parts = {name: ET.fromstring(z.read(name)) for name in z.namelist()}
    workbook = parts["xl/workbook.xml"]
    sheets = workbook.findall(f"{S}sheets/{S}sheet")
    require([(x.attrib["name"], x.attrib[R + "id"]) for x in sheets] ==
            [("Bid", "rId1"), ("Options", "rId2")], "sheet inventory")
    workbook_rels = parts["xl/_rels/workbook.xml.rels"]
    require({elem.attrib["Id"]: elem.attrib["Target"] for elem in workbook_rels} ==
            {"rId1": "worksheets/sheet1.xml", "rId2": "worksheets/sheet2.xml"}, "worksheet targets")
    sheet = parts[SHEET]
    require(sheet.find(S + "dimension").attrib["ref"] == "A1:I9", "authored extent")
    require(sheet.find(S + "sheetFormatPr").attrib.get("zeroHeight") == "1", "default-hidden geometry")
    cols = sheet.findall(f"{S}cols/{S}col")
    require([(c.attrib["min"], c.attrib["max"], c.attrib.get("hidden")) for c in cols] ==
            [("2", "3", "1"), ("4", "4", "0"), ("5", "5", None)], "column geometry")
    rows = sheet.findall(f"{S}sheetData/{S}row")
    require([(r.attrib["r"], r.attrib.get("hidden")) for r in rows] ==
            [("2", "0"), ("3", "1"), ("4", None), ("5", "0"), ("7", "0")], "row geometry")
    require(attrs(sheet, f"{S}mergeCells/{S}mergeCell", "ref") == ["A2:D2", "A7:A8"], "merge rectangles")
    require(sheet.find(S + "autoFilter").attrib["ref"] == "A2:F5", "filter range")
    require(sheet.find(S + "sheetProtection").attrib["sheet"] == "1", "sheet protection")
    ranges = sheet.findall(f"{S}protectedRanges/{S}protectedRange")
    require([(r.attrib["sqref"], r.attrib.get("password")) for r in ranges] ==
            [("B3:D4 F5", None), ("B5", "ABCD")], "protected ranges")
    rules = sheet.findall(f"{S}dataValidations/{S}dataValidation")
    require([(v.attrib["type"], v.attrib["sqref"], v.findtext(S + "formula1")) for v in rules] ==
            [("list", "B3", '"Yes,No,Gamma"'), ("list", "C4 D4", "Options!$A$2:$A$3"),
             ("list", "B4", "BidChoices"), ("whole", "I9", "1")], "validation formulas")
    require([v.attrib.get("allowBlank") for v in rules] == ["0", "1", None, None], "blank policy")
    require(rules[0].attrib["promptTitle"] == "Bid" and rules[0].attrib["prompt"] == "Pick one",
            "validation prompt")
    require(rules[3].attrib["operator"] == "between" and rules[3].findtext(S+"formula2") == "10", "validation bounds")
    name = workbook.find(f"{S}definedNames/{S}definedName")
    require(name.attrib["name"] == "BidChoices" and name.text == "Options!$A$2:$A$3", "defined choices")
    choice_cells = parts["xl/worksheets/sheet2.xml"].findall(f"{S}sheetData/{S}row/{S}c")
    require([(c.attrib["r"], c.findtext(f"{S}is/{S}t")) for c in choice_cells] ==
            [("A2", "Alpha"), ("A3", "Beta")], "cross-sheet choices")
    links = sheet.findall(f"{S}hyperlinks/{S}hyperlink")
    require([(x.attrib["ref"], x.attrib.get(R+"id"), x.attrib.get("location")) for x in links] ==
            [("E5", "rIdLink", None), ("F5", None, "Options!A2")], "link locations")
    rels = {e.attrib["Id"]: e.attrib for e in parts[SHEET_RELS]}
    require(rels["rIdLink"]["Target"] == "https://example.invalid/tender?ref=1&format=xlsx" and
            rels["rIdLink"]["TargetMode"] == "External", "external link target")


def mutants(package):
    for lane, match, replace in [
        ("merge rectangles", b"ref='A7:A8'", b"ref='A2:A8'"),
        ("protected ranges", b" password='ABCD'", b""),
        ("validation formulas", b"Options!$A$2:$A$3</formula1>", b"Options!$A$2:$A$2</formula1>"),
        ("link locations", b"location='Options!A2'", b"location='Options!A3'"),
    ]:
        output = io.BytesIO()
        with ZipFile(package) as old, ZipFile(output, "w") as new:
            for part in old.namelist():
                raw = old.read(part)
                if part == SHEET:
                    require(raw.count(match) == 1, "mutation did not uniquely identify XML")
                    raw = raw.replace(match, replace)
                new.writestr(part, raw)
        yield lane, output.getvalue()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("package", type=Path)
    parser.add_argument("--emit-mutants", type=Path)
    args = parser.parse_args()
    verify(args.package)
    for lane, mutated in mutants(args.package):
        try:
            verify(io.BytesIO(mutated))
        except ValueError as e:
            require(str(e) == lane, f"wrong mutation failure: {e}")
        else:
            raise ValueError(f"accepted mutation: {lane}")
        if args.emit_mutants:
            args.emit_mutants.mkdir(parents=True, exist_ok=True)
            (args.emit_mutants / (lane.replace(" ", "-") + ".xlsx")).write_bytes(mutated)
    print("Independent XLSX parser lane package checks passed; four planted regressions rejected")


if __name__ == "__main__":
    main()
