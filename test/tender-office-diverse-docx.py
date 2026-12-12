"""Independent physical check of native Habu DOCX cases (standard library only)."""
import argparse
import csv
from collections import Counter
from copy import deepcopy
from pathlib import Path
from xml.etree import ElementTree as ET
from zipfile import ZipFile

W = "{http://schemas.openxmlformats.org/wordprocessingml/2006/main}"
PART = "word/document.xml"
PREFIX = PART + "#body"
SEEDS = (1, 20261212, 982451653)
TRIALS = 100


class InvalidFixture(ValueError):
    """An oracle or diversity mismatch, not a Python programming error."""


def check(condition, detail):
    if not condition:
        raise InvalidFixture(detail)


def word_body(package):
    with ZipFile(package) as archive:
        check(archive.testzip() is None, f"bad CRC: {package}")
        check(len(archive.namelist()) == 3 and set(archive.namelist()) == {PART, "[Content_Types].xml", "_rels/.rels"},
              f"wrong members: {package}")
        for name in archive.namelist():
            ET.fromstring(archive.read(name))
        body = ET.fromstring(archive.read(PART)).find(W + "body")
    check(body is not None, "missing main body")
    return body


def paragraphs(body):
    def walk(node, prefix):
        counters = Counter()
        for child in node:
            kind = child.tag.removeprefix(W)
            if kind not in {"tbl", "tr", "tc", "p"}:
                continue
            address = f"{prefix}/{kind}[{counters[kind]}]"
            counters[kind] += 1
            if kind == "p":
                yield address, child
            else:
                yield from walk(child, address)
    return dict(walk(body, PREFIX))


def visible(paragraph):
    return "".join(t.text or "" for t in paragraph.iter(W + "t"))


def structural_signature(node):
    """Only names and ordered children: no text, paths, IDs or attribute values."""
    return node.tag.removeprefix(W), tuple(map(structural_signature, node))


def validate(body, rows):
    physical = paragraphs(body)
    expected = {}
    locations = Counter()
    features = Counter()
    ids = [r["question_id"] for r in rows]
    check(3 <= len(rows) <= 8 and ids == list(map(str, range(1, len(rows) + 1))),
          f"invalid question IDs: {ids}")
    for row in rows:
        qpath, apath = row["question_address"], row["slot_address"]
        question, answer = row["question_text"], row["slot_text"]
        qid = row["question_id"]
        check(question.startswith(f"Question {qid}: ") and answer.startswith(f"Response {qid}: "),
              f"invalid logical pair: {row}")
        check(qpath != apath and qpath not in expected and apath not in expected,
              f"repeated physical target: {row}")
        expected[qpath], expected[apath] = question, answer
        if "/tc[" in qpath:
            locations["reversed-table" if "/tc[1]/" in qpath else "normal-table"] += 1
        else:
            locations["body"] += 1
    for address, value in expected.items():
        check(address in physical, f"physical address missing: {address}")
        result = visible(physical[address])
        check(result == value, f"text differs at {address}: {result!r} != {value!r}")
        runs = physical[address].findall(W + "r")
        features["split"] += len(runs) > 1
        features["decorated"] += any(run.find(W + "rPr") is not None for run in runs)
    reality = {path: visible(p) for path, p in physical.items()
               if visible(p).startswith(("Question ", "Response "))}
    check(reality == expected, "unreported question or slot paragraph")
    check(len(physical) > len(expected), "no unrelated paragraph to protect")
    check(features["split"] > 0, "no target span across runs")
    check(features["decorated"] > 0, "no decorated target")
    return locations, features


def rejects(call, expected_diagnostic):
    try:
        call()
    except InvalidFixture as e:
        check(expected_diagnostic in str(e), f"mutation rejected for the wrong reason: {e}")
    else:
        raise InvalidFixture(f"mutation accepted; expected {expected_diagnostic}")


def negative_controls(body, rows):
    rows_wrong = deepcopy(rows)
    rows_wrong[0]["slot_address"], rows_wrong[1]["slot_address"] = (
        rows_wrong[1]["slot_address"], rows_wrong[0]["slot_address"])
    rejects(lambda: validate(body, rows_wrong), "text differs at")

    split_at = next(path for path, p in paragraphs(body).items()
                    if path in {r[k] for r in rows for k in ("question_address", "slot_address")}
                    and len(p.findall(W + "r")) > 1)
    lost_run = deepcopy(body)
    p = paragraphs(lost_run)[split_at]
    p.remove(p.findall(W + "r")[-1])
    rejects(lambda: validate(lost_run, rows), "text differs at")

    flat = deepcopy(body)
    for p in paragraphs(flat).values():
        content = visible(p)
        for child in list(p):
            p.remove(child)
        ET.SubElement(ET.SubElement(p, W + "r"), W + "t").text = content
    check({k: visible(v) for k, v in paragraphs(flat).items()} ==
          {k: visible(v) for k, v in paragraphs(body).items()}, "bad collapse control")
    rejects(lambda: validate(flat, rows), "no target span across runs")


def verify_filled(original, filled, body, rows, stem):
    new_body = word_body(filled)
    before = {address: visible(p) for address, p in paragraphs(body).items()}
    after = {address: visible(p) for address, p in paragraphs(new_body).items()}
    for row in rows:
        before[row["slot_address"]] = f"Answer {stem}-{row['question_id']}: café & <ready>"
    check(after == before, f"changed wrong OOXML text or addresses in {stem}")
    with ZipFile(original) as old, ZipFile(filled) as new:
        for member in ("[Content_Types].xml", "_rels/.rels"):
            check(old.read(member) == new.read(member),
                  f"unrelated package member changed in {stem}: {member}")


def main(directory, filled=None):
    stems = {f"{seed}-{trial}" for seed in SEEDS for trial in range(TRIALS)}
    for suffix in ("docx", "tsv"):
        actual = {filename.stem for filename in directory.glob(f"*.{suffix}")}
        check(actual == stems, f"missing or stale {suffix}: {sorted(stems ^ actual)}")

    all_shapes = set()
    counts = Counter()
    for seed in SEEDS:
        seed_shapes = set()
        for trial in range(TRIALS):
            stem = f"{seed}-{trial}"
            body = word_body(directory / f"{stem}.docx")
            with (directory / f"{stem}.tsv").open(encoding="utf-8", newline="") as stream:
                rows = list(csv.DictReader(stream, delimiter="\t"))
            try:
                locations, features = validate(body, rows)
            except InvalidFixture as e:
                raise InvalidFixture(f"{stem}: {e}") from e
            if filled is not None:
                verify_filled(directory / f"{stem}.docx", filled / f"{stem}.docx",
                              body, rows, stem)
            if trial == 0:
                negative_controls(body, rows)
            counts.update(locations)
            counts.update(features)
            seed_shapes.add(structural_signature(body))
        check(len(seed_shapes) >= 90, f"seed {seed} collapsed: {len(seed_shapes)} shapes")
        all_shapes.update(seed_shapes)
    check(len(all_shapes) >= 270, f"campaign shapes collapsed: {len(all_shapes)}")
    pairs = sum(counts[k] for k in ("body", "normal-table", "reversed-table"))
    check(min(counts[k] for k in ("body", "normal-table", "reversed-table")) >= 100, counts)
    print(f"DOCX: {len(stems)} files, {len(all_shapes)} distinct text-free structures, "
          f"{pairs} question/slot pairs, {dict(counts)}; 9 mutations rejected")
    if filled is not None:
        print(f"DOCX post-edit XML: {len(stems)} packages and all {pairs} edits verified; "
              "all unrelated paragraphs and package members retained")


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("directory", type=Path, nargs="?",
                        default=Path("test-output/tender-office-diverse/docx"))
    parser.add_argument("--filled", type=Path,
                        help="also check Zen's test-sentinel edits in this directory")
    args = parser.parse_args()
    main(args.directory, args.filled)
