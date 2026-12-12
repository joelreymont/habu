"""Audit DOCX note witnesses independently; optionally compare Zen's OPEN output."""

import argparse
from pathlib import Path, PurePosixPath
import xml.etree.ElementTree as ET
from zipfile import ZipFile

W = "{http://schemas.openxmlformats.org/wordprocessingml/2006/main}"
R = "{http://schemas.openxmlformats.org/package/2006/relationships}"
C = "{http://schemas.openxmlformats.org/package/2006/content-types}"
T = "http://schemas.openxmlformats.org/officeDocument/2006/relationships/"
MAIN = "word/document.xml"
PARTS = {"footnote": "footnotes", "endnote": "endnotes", "comment": "comments"}
LAYOUT = {"separator", "continuationSeparator", "continuationNotice"}
PARAGRAPHS = {
    "footnote": ("Footnote witness", "Second footnote paragraph"),
    "endnote": ("Endnote witness",),
    "comment": ("Comment witness",),
}


def require(condition, message):
    if not condition:
        raise ValueError(message)


def canonical(lexical):
    if lexical and lexical.isascii() and lexical.isdecimal():
        return str(int(lexical))
    return None


def read_package(path, mode):
    records = {}
    paragraphs = []
    with ZipFile(path) as z:
        require(z.testzip() is None, f"{path}: invalid CRC")
        root_rels = ET.fromstring(z.read("_rels/.rels"))
        root_targets = [r.attrib["Target"] for r in root_rels.findall(R + "Relationship")
                        if r.attrib["Type"] == T + "officeDocument"]
        require(root_targets == [MAIN], f"{path}: wrong main relationship")
        rels = ET.fromstring(z.read("word/_rels/document.xml.rels"))
        links = {r.attrib["Type"]: r.attrib["Target"] for r in rels.findall(R + "Relationship")
                 if r.attrib.get("TargetMode", "Internal") == "Internal"}
        require(len(links) == len(PARTS), f"{path}: wrong relationship count")
        content = {x.attrib["PartName"]: x.attrib["ContentType"]
                   for x in ET.fromstring(z.read("[Content_Types].xml")).findall(C + "Override")}
        require(content["/" + MAIN].endswith(".document.main+xml"),
                f"{path}: incorrect main media type")
        physical = {"[Content_Types].xml", "_rels/.rels", "word/_rels/document.xml.rels", MAIN}

        for singular, plural in PARTS.items():
            part = str(PurePosixPath(MAIN).parent / links[T + plural])
            physical.add(part)
            require(content["/" + part].endswith(f".{plural}+xml"),
                    f"{path}: incorrect note media type")
            notes = ET.fromstring(z.read(part))
            require(notes.tag == W + plural, f"{path}: wrong note root {part}")
            seen = set()
            raw_ids = []
            layout = set()
            for note in notes.findall(W + singular):
                note_type = note.attrib.get(W + "type")
                if note_type in LAYOUT:
                    layout.add(note_type)
                    continue
                lexical = note.attrib.get(W + "id")
                raw_ids.append(lexical)
                key = canonical(lexical)
                require(key is not None, f"{path}: malformed definition ID")
                if key in seen:
                    require(mode == "duplicate" and singular == "footnote",
                            f"{path}: unexpected duplicate")
                else:
                    seen.add(key)
                addr = f"{part}#{singular}[id={key}]"
                records[(singular, key)] = addr
                texts = []
                for i, p in enumerate(note.findall(W + "p")):
                    txt = "".join(n.text or "" for n in p.iter(W + "t"))
                    paragraphs.append(f"P\t{addr}/p[{i}]\t{txt}")
                    texts.append(txt)
                if mode != "duplicate":
                    require(tuple(texts) == PARAGRAPHS[singular],
                            f"{path}: wrong {singular} paragraph texts")

            expected_ids = ["0007", "7"] if mode == "duplicate" and singular == "footnote" \
                else ["0007"] if singular == "footnote" else ["7"]
            require(raw_ids == expected_ids, f"{path}: wrong raw {singular} IDs: {raw_ids}")
            expected_layout = LAYOUT if mode != "duplicate" and singular == "footnote" else set()
            require(layout == expected_layout, f"{path}: wrong layout note kinds {layout}")

        require(set(z.namelist()) == physical and len(z.namelist()) == len(physical),
                f"{path}: unexpected duplicate or extraneous members")
        body = ET.fromstring(z.read(MAIN)).find(W + "body")
        ps = body.findall(W + "p")
        require(len(ps) == 1, f"{path}: wrong main paragraph count")
        text = ""
        seen_refs = []
        results = []
        for node in ps[0].iter():
            local = node.tag.removeprefix(W)
            if node.tag == W + "t":
                text += node.text or ""
            elif node.tag.startswith(W) and local.endswith("Reference"):
                kind = local.removesuffix("Reference")
                lexical = node.attrib.get(W + "id")
                address = f"{MAIN}#p[0]/ref[{len(seen_refs)}]/byte[{len(text.encode('utf-8'))}]"
                seen_refs.append((kind, lexical))
                target = records.get((kind, canonical(lexical)))
                results.append(f"R\t{address}\t{MAIN}\t{kind}\t{target}" if target else "G\t" + address)
        expected_refs = list(zip(PARTS, ("99", "oops", None) if mode == "broken" else ("7", "0007", "7")))
        require(seen_refs == expected_refs, f"{path}: incorrect reference fixtures")
        require(text == "AΩBCD", f"{path}: incorrect main paragraph text or encoding")
        if mode == "broken":
            require(all(r.startswith("G\t") for r in results), f"{path}: a broken ref resolved")
        elif mode == "positive":
            require(all(r.startswith("R\t") for r in results), f"{path}: missing positive reference")
    return {f"P\t{MAIN}#p[0]\t{text}", *paragraphs, *results}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("fixtures", type=Path)
    parser.add_argument("--zen-log", type=Path)
    args = parser.parse_args()
    positive = read_package(args.fixtures / "notes.docx", "positive")
    broken = read_package(args.fixtures / "broken-note-refs.docx", "broken")
    read_package(args.fixtures / "duplicate-note-id.docx", "duplicate")

    if args.zen_log:
        data = args.zen_log.read_text(encoding="utf-8").splitlines()
        a, b, c = (data.index(s) for s in ("positive", "broken refs", "duplicate"))
        require(a == 0 and a < b < c, "malformed Zen receipt")
        for want, actual in ((positive, data[a + 1:b]), (broken, data[b + 1:c])):
            require(set(actual) == want and len(actual) == len(want),
                    f"Zen OPEN differs: extra={set(actual) - want}, missing={want - set(actual)}")
        require(data[c + 1:] == ["E-DOCUMENT: duplicate canonical note ID"], "wrong source rejection")
        print("Zen OPEN: three anchored notes, three exact gaps, and duplicate canonical ID rejection")
    print("Independent ZIP/XML: three package shapes, typed relationships, note IDs and UTF-8 placements verified")


if __name__ == "__main__":
    main()
