# HTML reader data provenance

`bin/hb --load tools/html/generate-main.f` writes `entities.bin` and
`recovery.bin` into `src/lib/html/`, which an install carries, from the two
files here; `tools/html/generate.f` describes their layouts.

`entities.json` is the WHATWG HTML Standard's
[named character references](https://html.spec.whatwg.org/entities.json) as
published there, last modified 2025-11-12, SHA-256
`d741d877ac77c4194c4ad526b5b4a19aef8dfe411ab840a466891cdbb9f362e6`, which the
generator verifies before parsing it. It includes both semicolon-terminated
names and the Standard's legacy names. The Standard is under CC BY 4.0, and
portions of it in source code under the BSD 3-Clause License, by the same
license file as `data/encoding/LICENSE`. `entities.bin` contains only the
names and their Unicode scalar values, not any source code.

`recovery.json` is compatibility data taken from `html40ElementTable`,
`htmlStartClose` and `htmlEndPriority` in libxml2 2.15.4's
[HTMLparser.c](https://github.com/GNOME/libxml2/blob/v2.15.4/HTMLparser.c),
whose license is retained in `src/lib/html/LICENSE-libxml2`. It records the
known tag names, voidness, malformed-end priorities and start-tag auto-closing
pairs. `listing` is named only by `htmlStartClose`. The Habu reader's
implementation does not execute libxml2.
