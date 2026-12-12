"""Independent validation of the native DOCX token and field witnesses."""
import argparse
from pathlib import Path
from xml.etree import ElementTree as ET
from zipfile import ZipFile

W = "{http://schemas.openxmlformats.org/wordprocessingml/2006/main}"


def require(condition, diagnostic):
    if not condition:
        raise ValueError(diagnostic)


def read(path):
    with ZipFile(path) as package:
        require(package.testzip() is None, f"bad CRC: {path}")
        require(len(package.namelist()) == 3 and set(package.namelist()) ==
                {"word/document.xml", "[Content_Types].xml", "_rels/.rels"},
                f"wrong OPC members: {path}")
        for name in package.namelist():
            ET.fromstring(package.read(name))
        doc = ET.fromstring(package.read("word/document.xml"))
    return doc.find(W + "body").findall(W + "p")


def tokens(para):
    def one(node):
        kind = node.tag.removeprefix(W)
        if kind == "t":
            return node.text
        if kind == "br":
            return "br:" + node.get(W + "type", "default")
        if kind == "sym":
            return "sym:" + node.get(W + "font") + ":" + node.get(W + "char")
        return kind
    return [one(node) for node in list(para[0])]


def main(directory):
    paragraphs = read(directory / "paragraph-fields.docx")
    require(len(paragraphs) == 11, "wrong direct paragraph count")
    tok, tracked, simple, complex_field, layout, unended, following, hide_mark, _, del_mark, _ = paragraphs
    require(tokens(tok) == ["A", "tab", "B", "br:default", "C", "br:textWrapping",
                            "D", "br:page", "E", "br:column", "F", "cr", "G",
                            "noBreakHyphen", "H", "softHyphen", "I", "sym:Symbol:F057", "J"],
            "wrong source token sequence")
    require(tracked.find(f".//{W}vanish") is not None, "hidden-run marker missing")
    require(tracked.find(f"{W}ins/{W}r/{W}t").text == "Insert", "insertion missing")
    require(tracked.find(f"{W}del/{W}r/{W}delText").text == "Delete", "deletion missing")
    for para, instruction, supplied in ((simple, "AUTHOR", "Simple"), (layout, "PAGE", "123")):
        field = para.find(W + "fldSimple")
        require(field.get(W + "instr") == instruction, f"wrong {instruction} instruction")
        require(field.find(f"{W}r/{W}t").text == supplied, f"wrong {instruction} stored result")
    phases = [n.get(W + "fldCharType") for n in complex_field.iter(W + "fldChar")]
    require(phases == ["begin", "separate", "end"], "wrong complex field phase sequence")
    require([n.text for n in complex_field.iter(W + "instrText")] == ["AUTH", "OR"],
            "missing split complex instruction")
    require([n.text for n in complex_field.iter(W + "t")] == ["C:", "Complex", "!"],
            "wrong complex field body")
    require([n.get(W + "fldCharType") for n in unended.iter(W + "fldChar")] ==
            ["begin", "separate"], "unended field unexpectedly closed")
    require(not list(following.iter(W + "fldChar")), "field leaked into next paragraph")
    require(hide_mark.find(f"{W}pPr/{W}rPr/{W}vanish") is not None, "paragraph mark not hidden")
    require(del_mark.find(f"{W}pPr/{W}rPr/{W}del") is not None, "paragraph mark not deleted")
    bad, = read(directory / "invalid-field.docx")
    require(bad.find(f"{W}r/{W}fldChar").get(W + "fldCharType") == "invalid",
            "malformed field witness accidentally valid")
    print("DOCX tokens: independent source checks passed for positive and malformed specimens")


if __name__ == "__main__":
    cli = argparse.ArgumentParser()
    cli.add_argument("directory", type=Path, nargs="?",
                     default=Path("test-output/tender-office-docx-tokens"))
    main(cli.parse_args().directory)
