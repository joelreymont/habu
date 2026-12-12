#!/usr/bin/env python3
"""Check structural differences in native XLSX print/extension witnesses."""
import argparse
from pathlib import Path
from xml.etree import ElementTree as ET
from zipfile import ZipFile

S = "{http://schemas.openxmlformats.org/spreadsheetml/2006/main}"
R = "{http://schemas.openxmlformats.org/officeDocument/2006/relationships}"
X14 = "{http://schemas.microsoft.com/office/spreadsheetml/2009/9/main}"
XM = "{http://schemas.microsoft.com/office/excel/2006/main}"
PART = "xl/worksheets/sheet1.xml"
TAGS = ("oddHeader", "oddFooter", "evenHeader", "evenFooter", "firstHeader", "firstFooter")


def require(value, description):
    if not value:
        raise ValueError(description)


def sheet(package):
    with ZipFile(package) as z:
        require(z.testzip() is None, "invalid package CRC")
        require(len(z.namelist()) == len(set(z.namelist())), "duplicate package parts")
        parts = {name: ET.fromstring(z.read(name)) for name in z.namelist()}
    workbook = parts["xl/workbook.xml"]
    ws = workbook.find(f"{S}sheets/{S}sheet")
    require(ws.attrib["name"] == "Print" and ws.attrib[R+"id"] == "rId1", "workbook sheet identity")
    rels = parts["xl/_rels/workbook.xml.rels"]
    require([(e.attrib["Id"], e.attrib["Target"]) for e in rels] ==
            [("rId1", "worksheets/sheet1.xml")], "workbook linkage")
    return parts[PART]


def texts(footer):
    return tuple(footer.findtext(S + tag) for tag in TAGS)


def check_print(valid):
    data = valid.find(S + "sheetData")
    require([(r.attrib["r"], r.find(S+"c").attrib["r"], r.findtext(f"{S}c/{S}is/{S}t")) for r in data] ==
            [("2", "B2", "Keep the sheet readable"), ("3", "B3", "yes")],
            "primary cell values changed")
    pane = valid.find(f"{S}sheetViews/{S}sheetView/{S}pane")
    require(pane.attrib["state"] == "frozen" and pane.attrib["topLeftCell"] == "B2", "sheetViews marker absent")
    require(texts(valid.find(S+"headerFooter")) ==
            ("&COdd heading _x0041_\r!", "Odd footer", "Even heading", "Even footer", "First heading", "First footer"),
            "incorrect worksheet-level authored texts")
    views = valid.findall(f"{S}customSheetViews/{S}customSheetView")
    require(len(views) == 2 and views[0].attrib["guid"] != views[1].attrib["guid"], "custom view inventory")
    require(texts(views[0].find(S+"headerFooter")) ==
            ("Local odd heading", "Local odd footer", "Local even heading", "Local even footer",
             "Local first heading", "Local first footer"), "incorrect first view texts")
    require(texts(views[1].find(S+"headerFooter")) == ("Second view heading", "", None, None, None, None) and
            views[1].find(S+"unsupportedViewElement") is not None, "second view or gap witness absent")
    require(valid.find(S+"drawingHF").attrib.get(R+"id") == "rIdFuture", "drawingHF witness absent")


def rules(root):
    return root.findall(f"{S}extLst/{S}ext/{X14}dataValidations/{X14}dataValidation")


def check_x14(valid):
    entries = rules(valid)
    require([(v.attrib["type"], v.findtext(f"{X14}formula1/{XM}f"), v.findtext(f"{X14}formula2/{XM}f"),
              v.findtext(XM+"sqref")) for v in entries] ==
            [("list", '"yes,no"', None, "B3 C4"), ("whole", "2", "7", "D5")],
            "wrong x14 wrappers or range coordinates")
    require(valid.find(f"{S}extLst/{S}ext/{S}ignoredFutureItem") is not None, "unknown extension witness absent")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("directory", type=Path)
    args = parser.parse_args()
    good = sheet(args.directory / "print-views.xlsx")
    check_print(good)
    check_x14(good)
    stray = sheet(args.directory / "stray-row.xlsx")
    misplaced = stray.findall(S + "row")
    require(len(misplaced) == 1 and misplaced[0].attrib["r"] == "3", "stray row mutation absent")
    stray.remove(misplaced[0])
    require(ET.tostring(stray) == ET.tostring(good), "unrelated stray row mutations")
    wrapper = sheet(args.directory / "x14-missing-wrapper.xlsx")
    missing = rules(wrapper)[0].find(X14 + "formula1")
    require(missing.find(XM+"f") is None and missing.text == '"yes,no"', "missing-wrapper mutation absent")
    text, missing.text = missing.text, None
    ET.SubElement(missing, XM+"f").text = text
    require(ET.tostring(wrapper) == ET.tostring(good), "unrelated missing-wrapper mutations")
    print("Independent XLSX print lanes witness passed; malformed inputs each differ in one designed branch")


if __name__ == "__main__":
    main()
