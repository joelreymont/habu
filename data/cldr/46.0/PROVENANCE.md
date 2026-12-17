# CLDR collation data provenance

This directory pins the CLDR 46.0 root collation data, built on UCA and UCD
16.0.0 (each file's header states both), the Unicode version
`data/unicode/16.0.0` pins. The collation generator
(`tools/unicode/collate-generate.f`) reads only `allkeys_CLDR.txt`, CLDR's
root collation in the DUCET format; the conformance test
(`src/lib/collate-conformance-test.f`) reads
`CollationTest_CLDR_NON_IGNORABLE_SHORT.txt`. `LICENSE.txt` records the
Unicode License v3 the release carries.

Each file is taken unchanged from `common/uca/` (or the root, for
`LICENSE`) of `https://unicode.org/Public/cldr/46/cldr-common-46.0.zip`,
SHA-256 `fbce9c2275862ad26668fb34783fe6c339f3d92ddfeb5a10a1775fb58181a15d`.

| File | Archive member | SHA-256 |
|---|---|---|
| `allkeys_CLDR.txt` | `common/uca/allkeys_CLDR.txt` | `4867f8a1569ac9913fe0ca2a4c06937261f0ffe7143e2eb7ecceb212ec0cb90b` |
| `CollationTest_CLDR_NON_IGNORABLE_SHORT.txt` | `common/uca/CollationTest_CLDR_NON_IGNORABLE_SHORT.txt` | `e8f485b9e1377157690077b66c68c8fc21a1662bd867f88905b181df43789873` |
| `LICENSE.txt` | `LICENSE` | `f5062c9a188d81dfe66b56db4182dcf9e4b17c0d9b0d311a8e20b3a1b075c443` |

The generator verifies its inputs' digests before parsing and writes its
table atomically.
