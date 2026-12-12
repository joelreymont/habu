"""Check the DOCX parser lanes without using Habu or Zen's reader."""
import argparse
from copy import deepcopy
from pathlib import Path
from xml.etree import ElementTree as ET
from zipfile import ZipFile

W = "{http://schemas.openxmlformats.org/wordprocessingml/2006/main}"


def check(condition, message):
    if not condition:
        raise ValueError(message)


def read_package(path):
    with ZipFile(path) as f:
        check(f.testzip() is None, f"CRC: {path}")
        names = f.namelist()
        check(len(names) == 3 and set(names) ==
              {"[Content_Types].xml", "_rels/.rels", "word/document.xml"},
              f"unexpected ZIP members: {path}")
        others = tuple(f.read(p) for p in ("[Content_Types].xml", "_rels/.rels"))
        return ET.fromstring(f.read("word/document.xml")).find(W + "body"), others


def props(body, width, mode, edited):
    table = body.find(W + "tbl")
    check(len(table.find(W + "tblGrid")) == width + 1, "table grid column count")
    rows = table.findall(W + "tr")
    check(len(rows) == 2, "table row count")
    for row, merge in zip(rows, ("restart", None)):
        cells = row.findall(W + "tc")
        check(len(cells) == 2, "physical cell count")
        merged = cells[0].find(W + "tcPr")
        check(merged.find(W + "gridSpan").get(W + "val") == str(width), "gridSpan")
        check(merged.find(W + "vMerge").get(W + "val") == merge, "vMerge")
    control = body.findall(W + "p")[1].find(W + "sdt")
    meta = control.find(W + "sdtPr")
    check(meta.find(W + "tag").get(W + "val") == "bid-response", "control tag")
    check(meta.find(W + "alias").get(W + "val") == "Tender response", "control alias")
    check((meta.find(W + "text") is not None) == (mode == 0), "control kind")
    content = control.find(W + "sdtContent")
    tokens = [(n.tag.removeprefix(W), n.text or "") for n in content.iter()
              if n.tag in (W + "t", W + "tab", W + "br")]
    wanted = ([("t", "Answer & café"), ("tab", ""), ("t", "second"),
               ("br", ""), ("t", "third")] if edited else [("t", "Replace me")])
    check(tokens == wanted, f"content tokens: {tokens!r}")
    return content


def reject(call, message):
    try:
        call()
    except ValueError as error:
        check(str(error) == message, f"wrong diagnostic: {error}")
    else:
        raise ValueError(f"accepted negative control: {message}")


def main(original, filled):
    count = 0
    for width in (2, 3):
        for mode in (0, 1):
            name = f"{width}-{mode}.docx"
            before, package = read_package(original / name)
            original_content = props(before, width, mode, edited=False)
            if filled is not None:
                after, final_package = read_package(filled / name)
                check(final_package == package, "unrelated ZIP member changed")
                changed_content = props(after, width, mode, edited=True)
                original_content.clear()
                changed_content.clear()
                check(ET.tostring(before) == ET.tostring(after), "outside edit changed")
            broken = deepcopy(before)
            continuation = broken.findall(f".//{W}vMerge")[1]
            continuation.set(W + "val", "restart")
            reject(lambda: props(broken, width, mode, edited=False), "vMerge")
            count += 1
    print(f"DOCX parser lanes: {count} original and {count if filled else 0} edited files "
          f"passed independent OOXML; {count} broken merges rejected")


if __name__ == "__main__":
    cli = argparse.ArgumentParser()
    cli.add_argument("original", type=Path, nargs="?",
                     default=Path("test-output/tender-office-docx-parser-lanes"))
    cli.add_argument("--filled", type=Path)
    options = cli.parse_args()
    main(options.original, options.filled)
