"""Independent physical verification of the generated Word control matrix."""
import argparse
from pathlib import Path
from xml.etree import ElementTree as ET
from zipfile import ZipFile

W = "{http://schemas.openxmlformats.org/wordprocessingml/2006/main}"
W14 = "{http://schemas.microsoft.com/office/word/2010/wordml}"


def require(condition, diagnostic):
    if not condition:
        raise ValueError(diagnostic)


def open_body(path):
    with ZipFile(path) as archive:
        require(archive.testzip() is None, f"bad CRC: {path}")
        names = archive.namelist()
        require(len(names) == 3 and set(names) ==
                {"word/document.xml", "[Content_Types].xml", "_rels/.rels"},
                f"wrong OPC members: {path}")
        for name in names:
            ET.fromstring(archive.read(name))
        return ET.fromstring(archive.read("word/document.xml")).find(W + "body")


def val(element, child_name, namespace=W):
    child = element.find(child_name)
    return None if child is None else child.get(namespace + "val", "")


def main(folder):
    body = open_body(folder / "control-matrix.docx")
    p = body.findall(W + "p")
    require(len(p) == 18, "paragraphs")
    legacy = [para.find(f".//{W}checkBox") for para in p[:4]]
    modern = [para.find(f".//{W14}checkbox") for para in p[4:8]]
    require([(val(box, W + "checked"), val(box, W + "default")) for box in legacy] ==
            [("0", ""), (None, "on"), (None, None), ("", None)], "legacy field states")
    require([val(box, W14 + "checked", W14) for box in modern] ==
            ["true", "0", "", None], "modern field states")
    for i, kind, expected in (
        (8, "comboBox", [("a", "Alpha"), ("b", "Beta"), (None, None)]),
        (9, "dropDownList", [("x", "X-ray"), (None, "No token"), ("no-label", None)]),
    ):
        choice = p[i].find(f".//{W}{kind}")
        require([(opt.get(W + "value"), opt.get(W + "displayText"))
                 for opt in choice.findall(W + "listItem")] == expected, kind)
    date = p[10].find(f".//{W}date")
    require(date.get(W + "fullDate") == "2026-12-12T00:00:00Z", "date value")
    require(val(date, W + "dateFormat") == "dd MMM yyyy", "date format")
    group = p[11].find(W + "sdt")
    require(group.find(f"{W}sdtPr/{W}group") is not None, "group kind")
    child = group.find(f"{W}sdtContent/{W}sdt")
    require(val(child.find(W + "sdtPr"), W + "tag") == "child", "nesting")
    require(p[12].find(f".//{W}docPartObj") is not None, "object block")
    require(p[13].find(f".//{W}docPartList") is not None, "list block")
    prompt = p[14].find(f".//{W}sdtPr")
    absent = p[15].find(f".//{W}sdtPr")
    require(prompt.find(W + "showingPlcHdr") is not None and
            val(prompt, W + "lock") == "sdtLocked", "locked placeholder")
    require((val(prompt, W + "alias"), val(prompt, W + "tag")) == ("", "") and
            (val(absent, W + "alias"), val(absent, W + "tag")) == (None, None),
            "alias/tag empty vs absent")
    text = p[16].find(f".//{W}ffData")
    require((val(text, W + "name"), val(text, W + "helpText"), val(text, W + "statusText")) ==
            ("legacy-text", "Hint", ""), "legacy metadata")
    input_ = text.find(W + "textInput")
    require([val(input_, W + k) for k in ("type", "format", "maxLength", "default")] ==
            ["regular", "Uppercase", "24", "Initial"], "legacy form text")
    sparse = p[17].find(f".//{W}ffData")
    require(val(sparse, W + "statusText") is None and
            val(sparse.find(W + "textInput"), W + "default") == "", "legacy sparse metadata")
    for file, ns in (("invalid-legacy.docx", W), ("invalid-modern.docx", W14)):
        require(open_body(folder / file).find(f".//{ns}checked").get(ns + "val") == "invalid",
                f"{file} no longer invalid")
    print("DOCX controls: 18 matrix witnesses, 2 malformed input files passed source checks")


if __name__ == "__main__":
    cli = argparse.ArgumentParser()
    cli.add_argument("directory", type=Path, nargs="?",
                     default=Path("test-output/tender-office-docx-controls"))
    main(cli.parse_args().directory)
