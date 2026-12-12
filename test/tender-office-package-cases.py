#!/usr/bin/env python3
"""Independent physical oracle for the native OPC relationship witnesses."""
import argparse
from pathlib import Path
from posixpath import basename, dirname, join, normpath
from xml.etree import ElementTree as ET
from zipfile import ZipFile

P = "{http://schemas.openxmlformats.org/package/2006/relationships}"
R = "{http://schemas.openxmlformats.org/officeDocument/2006/relationships}"
T = "{http://schemas.openxmlformats.org/package/2006/content-types}"
W = "{http://schemas.openxmlformats.org/wordprocessingml/2006/main}"
S = "{http://schemas.openxmlformats.org/spreadsheetml/2006/main}"


def contents(path):
    with ZipFile(path) as z:
        assert z.testzip() is None and len(z.namelist()) == len(set(z.namelist())), path
        return {n: ET.fromstring(z.read(n)) for n in z.namelist()}


def resolve(parts, owner, by_id=None, role=None):
    rels = join(dirname(owner), "_rels", basename(owner) + ".rels")
    matches = [r for r in parts[rels].findall(P + "Relationship")
               if (by_id is None or r.get("Id") == by_id)
               and (role is None or r.get("Type", "").rsplit("/", 1)[-1] == role)]
    assert len(matches) == 1 and matches[0].get("TargetMode") in (None, "Internal")
    dest = matches[0].attrib["Target"]
    return normpath(dest[1:] if dest.startswith("/") else join(dirname(owner), dest))


def assert_content_types(parts, expected):
    declared = {e.get("PartName").lstrip("/"): e.get("ContentType")
                for e in parts["[Content_Types].xml"].findall(T + "Override")}
    assert declared.keys() == expected.keys()
    assert all(declared[p].endswith(suffix + "+xml") for p, suffix in expected.items())


def read_word(path):
    parts = contents(path)
    assert "word/document.xml" not in parts
    main = resolve(parts, "", role="officeDocument")
    assert main == "custom/text/main.xml"
    body = parts[main].find(W + "body")
    sec = body.find(W + "sectPr")
    hdr = resolve(parts, main, sec.find(W + "headerReference").attrib[R + "id"], "header")
    ftr = resolve(parts, main, sec.find(W + "footerReference").attrib[R + "id"], "footer")
    assert (hdr, ftr) == ("custom/stories/top.xml", "stories/bottom.xml")
    assert_content_types(parts, {main: "wordprocessingml.document.main",
                                 hdr: "wordprocessingml.header", ftr: "wordprocessingml.footer"})
    result = [main]
    for part, root, tag, expected in ((main, body, "body", "Main question"),
                                       (hdr, parts[hdr], "hdr", "Header witness"),
                                       (ftr, parts[ftr], "ftr", "Footer witness")):
        assert root.tag == W + tag
        paras = root.findall(W + "p")
        assert len(paras) == 1
        actual = "".join(t.text or "" for t in paras[0].iter(W + "t"))
        assert actual == expected
        # Zen uses its #body/p[] physical address convention for all three stories.
        result.append(f"{part}#body/p[0] {actual}")
    return result


def read_excel(path):
    parts = contents(path)
    assert "xl/workbook.xml" not in parts
    main = resolve(parts, "", role="officeDocument")
    assert main == "pkg/book/index.xml" and parts[main].tag == S + "workbook"
    declared = {main: "spreadsheetml.sheet.main"}
    out = [main]
    sheets = parts[main].findall(f"{S}sheets/{S}sheet")
    expected = (("Questions", "pkg/grid/questions.xml", "Which option?"),
                ("Replies", "other/replies.xml", "Unassigned"))
    assert len(sheets) == len(expected)
    for sheet, (name, expected_part, value) in zip(sheets, expected):
        assert sheet.get("name") == name
        part = resolve(parts, main, sheet.attrib[R + "id"], "worksheet")
        assert part == expected_part
        declared[part] = "spreadsheetml.worksheet"
        cells = list(parts[part].iter(S + "c"))
        assert len(cells) == 1 and cells[0].attrib == {"r": "B3", "t": "inlineStr"}
        assert cells[0].find(f"{S}is/{S}t").text == value
        out.extend((f"{name} {part}", f"{part}#B3 {value}"))
    assert_content_types(parts, declared)
    return out


def main():
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument("dir", type=Path)
    cli.add_argument("--zen-log", type=Path, help="compare against Zen test/office-package-read.f output")
    args = cli.parse_args()
    entries = set(p.name for p in args.dir.iterdir())
    assert entries == {"relocated.docx", "relocated.xlsx", "missing-main.docx"}, entries
    expected = read_word(args.dir / "relocated.docx") + read_excel(args.dir / "relocated.xlsx")
    broken = contents(args.dir / "missing-main.docx")
    target = resolve(broken, "", role="officeDocument")
    assert target == "custom/text/missing.xml" and target not in broken
    assert "custom/text/main.xml" in broken
    expected.append("missing-main OPC:E-PART / DOCUMENT:E-DOCUMENT")
    if args.zen_log:
        assert args.zen_log.read_text(encoding="utf-8").splitlines() == expected
    print("OPC: relative and absolute package relationships, five semantic readbacks, and one precise missing-part rejection"
          if args.zen_log else "OPC: independently checked three packages and their relationship targets")


if __name__ == "__main__":
    main()
