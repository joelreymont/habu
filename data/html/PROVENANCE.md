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
pairs, without the pairs that name a formatting element, for the reader keeps
those as the HTML Standard does. `listing` is named only by `htmlStartClose`.
The Habu reader's implementation does not execute libxml2.

What `recovery.json` says of formatting elements is from the HTML Standard's
[Parsing HTML documents](https://html.spec.whatwg.org/multipage/parsing.html).
`kind` follows 13.2.4.2 and 13.2.4.3: `formatting` is its formatting elements,
`cell` those that put a marker in the list of active formatting elements,
`block` its other special elements and the tags that `start_close` closes,
`span` aside, `raw` the special elements whose text is raw and the void ones
before which no formatting element is reconstructed, and `ordinary` the rest.
The special elements libxml2 does not know are listed with the priority it
gives an unknown tag. `reconstruct` is the tags outside those rules whose
start reconstructs the formatting elements in 13.2.6.4.7. `table_context` is
the elements 13.2.6.4.9 to 13.2.6.4.14 read blanks straight in, and
`table_part` the starts that clear the stack back to one of them.
