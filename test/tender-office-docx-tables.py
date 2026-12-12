"""Check exact DOCX grid topology independently; optionally verify Zen receipts."""

import argparse
from pathlib import Path
import xml.etree.ElementTree as ET
from zipfile import ZipFile

W = "{http://schemas.openxmlformats.org/wordprocessingml/2006/main}"
R = "{http://schemas.openxmlformats.org/package/2006/relationships}"
MAIN = "word/document.xml"
MALFORMED = {
    "bad-before": ("tr/trPr/gridBefore", "-1"),
    "bad-after": ("tr/trPr/gridAfter", "oops"),
    "bad-hidden": ("tr/trPr/hidden", "oops"),
    "bad-span": ("tr/tc/tcPr/gridSpan", "0"),
    "bad-vmerge": ("tr/tc/tcPr/vMerge", "contradiction"),
}


def require(condition, text):
    if not condition:
        raise ValueError(text)


def word(path):
    return "/".join(W + name for name in path.split("/"))


def locate(node, path):
    element = node.find(word(path))
    require(element is not None, f"missing {path}")
    return element


def val(node, path):
    return locate(node, path).get(W + "val")


def contents(node):
    return "".join(t.text or "" for t in node.iter(W + "t"))


def table(path):
    with ZipFile(path) as z:
        require(z.testzip() is None, f"{path}: invalid ZIP CRC")
        names = z.namelist()
        require(len(names) == 3 and set(names) == {"[Content_Types].xml", "_rels/.rels", MAIN},
                f"{path}: wrong package members")
        rels = ET.fromstring(z.read("_rels/.rels"))
        roots = [r.attrib["Target"] for r in rels.findall(R + "Relationship")
                 if r.attrib["Type"].endswith("/officeDocument")]
        require(roots == [MAIN], f"{path}: wrong main relationship")
        root = ET.fromstring(z.read(MAIN))
        require(root.tag == W + "document", f"{path}: wrong root namespace")
    return locate(root, "body/tbl")


def verify_topology(main):
    rows = main.findall(word("tr"))
    require(len(rows) == 3, "outer table lost a row")
    padded, visible, inherited = rows
    before, after = map(int, (val(padded, "trPr/gridBefore"), val(padded, "trPr/gridAfter")))
    require((before, after) == (1, 2), "row padding changed")
    require(val(padded, "trPr/hidden") is None and val(visible, "trPr/hidden") == "off",
            "wrong hidden semantics")
    require(inherited.find(word("trPr/hidden")) is None, "expected no override")
    cells = padded.findall(word("tc"))
    require(len(cells) == 2, "nested cell leaked into outer grid")
    owning, neighbor = cells
    span = int(val(owning, "tcPr/gridSpan"))
    require(span == 2 and before + span == 3 and before + span + 1 + after == 6,
            "logical cell columns or row limit changed")
    require(val(neighbor, "tcPr/hMerge") == "restart", "lost legacy merge sentinel")
    require([child.tag for child in owning] == [W + t for t in ("tcPr", "p", "tbl", "p")],
            "nested table no longer lies between outer paragraphs")
    require(contents(owning[1]) == "Outer before" and contents(owning[3]) == "Outer after",
            "outer paragraphs not preserved")
    require(contents(locate(owning, "tbl/tr/tc/p")) == "Inner" and contents(neighbor) == "Neighbor",
            "nested or neighboring prose not preserved")
    require(len(main.findall(word("tblGrid/gridCol"))) == 6, "declared grid width changed")


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("fixtures", type=Path)
    p.add_argument("--zen-log", type=Path)
    args = p.parse_args()
    positive = table(args.fixtures / "topology.docx")
    verify_topology(positive)
    # The verifier must distinguish an ordinal-correct document whose logical
    # columns have been shifted. No file written by Habu is modified.
    locate(positive, "tr/trPr/gridBefore").set(W + "val", "0")
    try:
        verify_topology(positive)
    except ValueError as error:
        require(str(error) == "row padding changed", "wrong planted failure")
    else:
        raise ValueError("accepted planted logical-column shift")

    for stem, (element, value) in MALFORMED.items():
        require(val(table(args.fixtures / f"{stem}.docx"), element) == value,
                f"{stem}: wrong malformed XML attribute")
    if args.zen_log:
        successes = args.zen_log.read_text(encoding="utf-8").splitlines()
        require(len(successes) == 6 and successes[0] ==
                "Positive: row padding, hidden three-state, nested ownership/restoration, and hMerge gap verified",
                "wrong positive Zen receipt")
        for line, stem in zip(successes[1:], MALFORMED):
            require(line.endswith(f"/{stem}.docx rejected as E-DOCUMENT"), f"wrong Zen fault: {line}")
        print("Zen OPEN: topology and addressed unsupported-content gap verified; five E-DOCUMENT rejections")
    print("Independent ZIP/XML: topology, five malformed attributes, and logical-column shift mutation verified")


if __name__ == "__main__":
    main()
