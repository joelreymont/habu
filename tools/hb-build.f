\ hb-build.f - the native build command (tools/hb-build-lib.f).
\   bin/hb --load tools/hb-build.f -- [--engine | --repl | --json-errors]
\     [--target name] [--bundle dir] [--names] [--size-report] [--report-json]
\     [--read-back-facts] [--program-version text] [source.f] -o out
\ This tree's hb under --engine, a stripped program, or under --repl hb with the
\ source's files, linked in this process (tools/hb-build-core.f). The source
\ defines a checked global MAIN ( -- ), any other effect rejected, which --repl's
\ hb runs before its REPL; top-level code runs once, at build time.
\ --target names the build's target, a name RTARGET:PLATFORM? takes whose code
\ the linker places; the host's by default.
\ iOS device AOT requires --ios-minos and --ios-sdk, packed hex versions
\ (e.g. 120000 for 18.0.0). The output is unsigned for app packaging.
\ --bundle names the bundle directory, $HOME/.local/opt/habu-bundle by default:
\ for each LIBRARY $ORIGIN/<file> the image declares, the build copies
\ <dir>/<target>/<file>, read through any link, beside -o, and the texts of
\ <dir>/<target>/LICENSES/ in LICENSES/ there, and fails naming that path when
\ it is missing (docs/bootstrap.md "Bundle directory").
\ --program-version stamps the text, of any length, as a program's
\ PROGRAM-ID:VERSION (src/lib/program-id.f); an engine takes none.
\ --names gives a Wasm module a name section naming each word's function.
\ --read-back-facts, after the link, reads every facts text back against the
\ effect it says and fails the build, listing each, if one reads back as another.

require src/lib/error.f
require src/lib/string.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/source.f
require src/lib/codesign.f
require src/lib/json.f
require tools/hb-build-report.f
require tools/hb-build-lib.f

HB-BUILD-CLI:HBB-MAIN
