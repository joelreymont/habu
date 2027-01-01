Code-to-Unicode tables in src/lib/pdf-encoding.f derive from the Unicode
Consortium's Adobe StandardEncoding, Symbol and Zapf Dingbats mappings
(Unicode table version 1.0, 2011 July 12):
https://www.unicode.org/Public/MAPPINGS/VENDORS/ADOBE/.
For Zapf Dingbats, the PostScript glyph name is joined with Adobe's later
ITC Zapf Dingbats Glyph List (version 2.0, 2002-09-20):
https://github.com/adobe-type-tools/agl-aglfn/blob/master/zapfdingbats.txt.
When a source code has more than one Unicode alias, use the first as listed
in the Unicode mapping (ordinary space, Greek Delta/Omega/mu, fraction).
Undefined source codes are zero, not guessed Unicode characters.
Original notices are retained in the input files and the generated module.
4bcda13f60f43b79fa403240f3557dc3f8018e80495d61e2b089b2607a372a9d  stdenc.txt
deb78ca840a429311939b9d165890873f71fb23ef223ceeb144a6c6d641a7e52  symbol.txt
f6394e3cb8a447e84a1dad75d4baaf2aa7f45dc104faf369f4720e1a774ef2dc  zapfdingbats.txt
2d8128a7280cdd47d93272f13c580d7f31fb34586ff65eaf29c7457c224974c0  zdingbat.txt
The named glyph Unicode table in src/lib/glyph-names.f additionally uses
Adobe Glyph List v2.0 (2002-09-20) from the same Adobe repository:
https://github.com/adobe-type-tools/agl-aglfn/blob/master/glyphlist.txt.
The ITC Zapf Dingbats glyph names above are kept in a separate sorted table, used only for the actual Zapf Dingbats replacement face.
Original BSD notice is in both source lists and pdf-encoding-NOTICES.txt.
a3b2f61ced9f3644cc0d4ecde5c59df34ca286c689d9484a43a710a81c466789  glyphlist.txt
