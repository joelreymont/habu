#!/usr/bin/env python3
"""Independent OOXML package/slot oracle; does not invoke Zen or Habu."""
import argparse
import csv
import hashlib
import io
import posixpath
import re
from collections import Counter, defaultdict
from pathlib import Path
from xml.etree import ElementTree as ET
from zipfile import ZipFile

S = "{http://schemas.openxmlformats.org/spreadsheetml/2006/main}"
R = "{http://schemas.openxmlformats.org/officeDocument/2006/relationships}"
P = "{http://schemas.openxmlformats.org/package/2006/relationships}"
C = "{http://schemas.openxmlformats.org/package/2006/content-types}"
WORKBOOK = "xl/workbook.xml"
RELATIONS = "xl/_rels/workbook.xml.rels"
SHARED = "xl/sharedStrings.xml"
SEEDS = (1287931, 9567713)
TRIALS = 100
A1 = re.compile(r"([A-Z]+)([1-9][0-9]*)\Z")


def require(condition, reason):
    if not condition:
        raise ValueError(reason)


def text_fragments(node):
    return "".join(t.text or "" for t in node.iter(S + "t"))


def discover(parts):
    root_rels = parts["_rels/.rels"]
    workbook_target = [x.attrib["Target"] for x in root_rels if x.attrib["Type"].endswith("/officeDocument")]
    require(workbook_target == [WORKBOOK], "wrong workbook root relationship")
    rels = {x.attrib["Id"]: (x.attrib["Type"], x.attrib["Target"]) for x in parts[RELATIONS]}
    require(len(rels) == len(parts[RELATIONS]), "duplicate workbook relationship")
    overrides = {x.attrib["PartName"].lstrip("/"): x.attrib["ContentType"]
                 for x in parts["[Content_Types].xml"] if x.tag == C + "Override"}
    sheets = {}
    for element in parts[WORKBOOK].findall(f"{S}sheets/{S}sheet"):
        name = element.attrib["name"]
        rtype, target = rels[element.attrib[R + "id"]]
        path = posixpath.normpath(posixpath.join("xl", target))
        require(name not in sheets and path not in sheets.values(), "duplicate worksheet identity")
        require(rtype.endswith("/worksheet") and path in parts, f"missing worksheet: {name} ({path})")
        require(overrides.get(path, "").endswith(".worksheet+xml"), f"missing sheet content type: {path}")
        sheets[name] = path
    require([posixpath.normpath(posixpath.join("xl", target)) for rtype, target in rels.values()
             if rtype.endswith("/sharedStrings")] == [SHARED], "wrong shared strings relationship")
    require(1 <= len(sheets) <= 3, "unexpected worksheet count")
    require(set(parts) == {WORKBOOK, RELATIONS, SHARED, "_rels/.rels", "[Content_Types].xml", *sheets.values()},
            "unexpected or unreferenced package parts")
    return sheets


# Off-slot value witnesses for the reader's scalar type dispatch.
WITNESSES = {
    "A2": ("number-default", "42.5"), "B2": ("number-explicit", "-2"),
    "C2": ("cached-text", "Cached text"), "D2": ("boolean", "1"),
    "E2": ("error", "#DIV/0!"), "F2": ("date", "2026-12-12"),
    "G2": ("blank", None), "H2": ("boolean", "0"),
}
VALUE_KINDS = {"str": "cached-text", "b": "boolean", "e": "error", "d": "date"}


def read_package(package, manifest):
    with ZipFile(package) as archive:
        require(archive.testzip() is None, "ZIP CRC mismatch")
        require(len(set(archive.namelist())) == len(archive.namelist()), "duplicate ZIP entry")
        parts = {name: ET.fromstring(archive.read(name)) for name in archive.namelist()}
    sheets = discover(parts)
    shared = [text_fragments(item) for item in parts[SHARED].findall(S + "si")]
    actual = {}
    shape = []
    coverage = Counter()
    for name, path in sheets.items():
        layout = []
        for row in parts[path].findall(f"{S}sheetData/{S}row"):
            row_index = int(row.attrib["r"])
            row_shape = []
            for cell in row.findall(S + "c"):
                ref = cell.attrib["r"]
                match = A1.fullmatch(ref)
                require(match and int(match[2]) == row_index, f"cell {ref} is not in row {row_index}")
                address = f"{path}#{ref}"
                require(address not in actual, f"duplicate cell {address}")
                kind = cell.attrib.get("t", "n")
                formula = cell.findtext(S + "f")
                if formula is not None:
                    require(kind == "n", f"wrong formula type at {address}")
                    value = (formula, cell.findtext(S + "v"))
                    actual[address] = ("formula", value)
                elif kind == "inlineStr":
                    require(cell.find(S + "is") is not None, f"missing inline value at {address}")
                    actual[address] = ("inline", text_fragments(cell.find(S + "is")))
                elif kind == "s":
                    index = int(cell.findtext(S + "v"))
                    require(0 <= index < len(shared), f"shared string index out of range at {address}")
                    actual[address] = ("shared", shared[index])
                elif kind == "n":
                    value = cell.findtext(S + "v")
                    number_kind = "number-explicit" if "t" in cell.attrib else "number-default"
                    actual[address] = ("blank", None) if value is None else (number_kind, value)
                elif kind in VALUE_KINDS:
                    actual[address] = (VALUE_KINDS[kind], cell.findtext(S + "v"))
                else:
                    raise ValueError(f"wrong cell type at {address}: {kind}")
                row_shape.append((match[1], actual[address][0]))
            layout.append((row_index, tuple(row_shape)))
        rows = [i for i, _ in layout]
        require(rows == sorted(set(rows)), f"unordered or duplicate rows in {name}")
        coverage["shifted"] += rows[1] > 1
        coverage["sparse"] += any(b - a > 1 for a, b in zip(rows[1:], rows[2:]))
        shape.append(tuple(layout))
    expected = {f"{path}#{ref}": pair for path in sheets.values() for ref, pair in WITNESSES.items()}
    for address, pair in expected.items():
        require(actual.get(address) == pair, f"scalar value mismatch at {address}: {pair!r}")
    question_ids = set()
    question_sheets = set()
    question_rows = defaultdict(list)
    for entry in manifest:
        qid = entry["question_id"]
        require(qid not in question_ids, f"repeated question ID {qid}")
        question_ids.add(qid)
        name = entry["sheet"]
        require(name in sheets, f"manifest worksheet not found: {name}")
        question_sheets.add(name)
        locations = {}
        for role in ("question", "slot"):
            address = entry[f"{role}_address"]
            part, ref = address.split("#")
            match = A1.fullmatch(ref)
            require(part == sheets[name] and match, f"{role} address does not belong to {name}: {address}")
            locations[role] = match
            require(address not in expected, f"duplicate expected source coordinate: {address}")
            result = (entry[f"{role}_encoding"], entry[f"{role}_text"])
            require(result == actual.get(address),
                    f"{role} mismatch at {address}: {result!r} != {actual.get(address)!r}")
            expected[address] = result
            coverage[f"{role}-{result[0]}"] += 1
        require(locations["question"][2] == locations["slot"][2], "question and slot rows differ")
        question_rows[name].append((locations["question"][1], locations["slot"][1]))
        address = entry["formula_address"]
        if address:
            row = locations["question"][2]
            require(address == f"{sheets[name]}#N{row}", f"bad neighboring formula coordinate: {address}")
            qnum = int(qid.split(".")[1])
            result = ("formula", (f"{qnum}+1", str(qnum + 1)))
            require(expected.get(address) is None and actual.get(address) == result,
                    f"formula mismatch at {address}")
            expected[address] = result
            coverage["formula"] += 1
        else:
            coverage["no-formula"] += 1
    require(question_sheets == set(sheets), "sheet missing from independent pairing oracle")
    require(actual == expected, "unaccounted worksheet cells")
    coverage["mixed-columns"] += any(len(set(columns)) > 1 for columns in question_rows.values())
    coverage[f"sheets-{len(sheets)}"] += 1
    return tuple(shape), coverage


def load_manifest(path):
    with path.open(newline="", encoding="utf-8") as handle:
        return list(csv.DictReader(handle, delimiter="\t"))


def expected_stems():
    return {f"xlsx-{seed}-{trial}" for seed in SEEDS for trial in range(1, TRIALS + 1)}


def audit_corpus(root, run_mutations):
    manifests = {p.stem: p for p in root.glob("*.tsv")}
    packages = {p.stem: p for p in root.glob("*.xlsx")}
    require(set(manifests) == set(packages) == expected_stems(),
            "XLSX artifacts must have exactly one package and manifest per seed/trial")
    fingerprints = defaultdict(set)
    coverage = defaultdict(Counter)
    total_pairs = 0
    example = None
    hashes = {}
    for stem in sorted(manifests):
        seed = int(stem.split("-")[1])
        package, path = packages[stem], manifests[stem]
        rows = load_manifest(path)
        try:
            fingerprint, flags = read_package(package, rows)
        except (ValueError, KeyError, ET.ParseError) as exc:
            raise ValueError(f"{stem}: {exc}") from exc
        fingerprints[seed].add(fingerprint)
        coverage[seed].update(flags)
        total_pairs += len(rows)
        if flags["sheets-2"] and flags["formula"] and flags["slot-shared"]:
            example = package, rows
        for file in (package, path):
            hashes[file.name] = hashlib.sha256(file.read_bytes()).hexdigest()
    for seed in SEEDS:
        flags = coverage[seed]
        for branch in ("sheets-1", "sheets-2", "sheets-3", "question-shared", "question-inline",
                       "slot-shared", "slot-inline", "formula", "no-formula",
                       "shifted", "sparse", "mixed-columns"):
            require(flags[branch] > 0, f"seed {seed} does not cover {branch}")
        require(len(fingerprints[seed]) >= 95, f"seed {seed} has collapsed worksheet structures")
    if run_mutations:
        require(example is not None, "no case permits the planned verifier mutations")
        verify_mutations(*example)
    counts = {seed: len(keys) for seed, keys in fingerprints.items()}
    unique = len(set.union(*fingerprints.values()))
    require(unique >= 190, "corpus has collapsed cross-seed worksheet structures")
    print(f"Independent XLSX package check: {len(packages)} files, {total_pairs} pairs, "
          f"{unique} text-independent structural fingerprints, per seed {counts}")
    return hashes


def mutate_package(package, mutate):
    target = io.BytesIO()
    with ZipFile(package) as source, ZipFile(target, "w") as output:
        for name in source.namelist():
            changed = mutate(name, source.read(name))
            if changed is not None:
                output.writestr(name, changed)
    target.seek(0)
    return target


def replace_cell(part, ref, update):
    def apply(name, data):
        if name == part:
            root = ET.fromstring(data)
            cell = root.find(f".//{S}c[@r='{ref}']")
            require(cell is not None, f"mutation missed {part}#{ref}")
            update(cell)
            return ET.tostring(root)
        return data
    return apply


def negative(package, rows, explanation, expected_error):
    try:
        read_package(package, rows)
    except ValueError as exc:
        require(expected_error in str(exc), f"{explanation}: unexpected error {exc}")
        return
    raise ValueError(f"oracle accepted mutation: {explanation}")


def verify_mutations(package, rows):
    entry = next(row for row in rows if row["slot_encoding"] == "shared")
    part, ref = entry["slot_address"].split("#")
    # Preserve ZIP integrity and text encoding, but put the actual slot in the wrong column.
    wrong = mutate_package(package, replace_cell(part, ref, lambda cell: cell.set("r", "P" + A1.fullmatch(ref)[2])))
    negative(wrong, rows, "moved slot", "slot mismatch")
    missing = mutate_package(package, lambda name, data: None if name == part else data)
    negative(missing, rows, "removed referenced worksheet", "missing worksheet")

    def flatten(cell):
        cell.set("t", "inlineStr")
        cell.remove(cell.find(S + "v"))
        ET.SubElement(ET.SubElement(cell, S + "is"), S + "t").text = entry["slot_text"]

    collapsed = mutate_package(package, replace_cell(part, ref, flatten))
    negative(collapsed, rows, "shared-to-inline structural collapse with identical visible text", "slot mismatch")
    print("XLSX oracle rejected a moved slot, removed worksheet, and a text-preserving encoding collapse")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("root", type=Path)
    parser.add_argument("--compare", type=Path, help="compare ZIP and TSV bytes against a repeated native run")
    args = parser.parse_args()
    first = audit_corpus(args.root, run_mutations=True)
    if args.compare:
        second = audit_corpus(args.compare, run_mutations=False)
        require(first == second, "same-seed regeneration differs at the byte level")
        print("XLSX determinism: all 400 package/manifest files are byte-identical")


if __name__ == "__main__":
    main()
