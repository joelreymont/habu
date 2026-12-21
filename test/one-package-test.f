\ one-package-test.f - each tracked Habu file under src/ and tools/ is one
\ module, by docs/forth.md "Packages": it opens one top-level package named
\ after the file, or sits in a directory named after a package, reopens it and
\ opens one part named after the file (app/core.f reopens APP and opens its
\ part CORE). Each file under test/ opens at most one top-level
\ package, of any name. No other file opens a file's package, but the part
\ files of its directory: a bake holds every file of a package it holds and
\ seals it (docs/forth-card.md "seal-package"), so a package split across files
\ can be sealed without the rest. A file's packages and parts are the names its
\ `package NAME` tokens open, read as the reader reads them (LINT-LEX,
\ src/lib/source-lex.f): a comment, a string or a FIELD's name opens none, a
\ package or part opened again is still one, and a `package` inside an open
\ package opens a part of it, which is that package's. Names compare ignoring
\ case. Two files may also open one package when ALTERNATIVES declares both
\ under checks no target meets together, each loaded only under its own, or
\ FIXTURES declares one of them. The test fails on a file that breaks the rule
\ unless LISTED holds it, with the open dot that plans its split or rename, and
\ RECORDS the packages it opens; on a listed file that opens a package RECORDS
\ does not hold for it, no longer opens one RECORDS holds, now keeps the rule,
\ is not tracked or names a dot that is not open; and on a RECORDS line for a
\ file LISTED does not hold. From the module rule on, the lists only shrink:
\ its directory-prefixed names (SCRAPE-URL) entered them as its baseline. The
\ tracked files are the ones `jj file list` names.

require src/core/exit-status.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fmt.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/source-lex.f
require src/lib/test/assert.f
require src/lib/test/runner.f

package ONE-PACKAGE-TEST
private

\ The files that break the rule today, each with the open dot that plans its
\ split or rename; a file's line goes when it keeps the rule, and no line is
\ added: the lines of the module rule's directory-prefixed names (SCRAPE-URL)
\ were its baseline.
: LISTED ( [ str str -- ] -- ) {: each :}
   s" src/core/checker.f" s" habu-split-src-core-3450a581" each execute
   s" src/habu/layout.f" s" habu-split-src-habu-8ba413fb" each execute
   s" src/habu/habu2.f" s" habu-split-src-habu-61f14653" each execute
   s" src/habu/habu1.f" s" habu-split-src-habu-6a45386d" each execute
   s" src/core/include.f" s" habu-split-src-core-a7aab5d3" each execute
   s" src/core/check-walk.f" s" habu-split-src-core-34df1194" each execute
   s" src/habu/xref.f" s" habu-split-src-habu-82c2468d" each execute
   s" src/lib/fs-mutate-test.f" s" habu-split-src-lib-45c0dfde" each execute
   s" src/core/type-family.f" s" habu-split-src-core-9d9c5509" each execute
   s" src/core/generated-declaration.f" s" habu-split-src-core-9ae5fa18" each execute
   s" src/lib/process.f" s" habu-split-src-lib-89b5d8be" each execute
   s" src/lib/memory-test.f" s" habu-split-src-lib-d500ae1b" each execute
   s" tools/lint/text.f" s" habu-split-tools-lint-fc1ed94d" each execute
   s" src/lib/net/ws-test.f" s" habu-split-src-lib-6b7a9008" each execute
   s" src/lib/net/test-issuer-test.f" s" habu-split-src-lib-a34b2c4a" each execute
   s" src/lib/net/model-test.f" s" habu-split-src-lib-7568dbf8" each execute
   s" src/lib/net/http-test.f" s" habu-split-src-lib-3445b39c" each execute
   s" src/lib/net/curl.f" s" habu-split-src-lib-490c63f4" each execute
   s" src/core/util.f" s" habu-split-src-core-1bb53873" each execute
   s" tools/check-verify-child-lib.f" s" habu-split-tools-check-5b13cea3" each execute
   s" src/os/env-base.f" s" habu-split-src-os-e8f7ab03" each execute
   s" src/lib/zip-lifecycle-test.f" s" habu-split-src-lib-54539ade" each execute
   s" src/lib/sparql/emit-test.f" s" habu-split-src-lib-c67c6fd4" each execute
   s" src/lib/secret/azure-test.f" s" habu-split-src-lib-4e90cac1" each execute
   s" src/lib/secret-test.f" s" habu-split-src-lib-78c6ba54" each execute
   s" src/lib/process-test.f" s" habu-split-src-lib-15c91050" each execute
   s" src/lib/process-reaper.f" s" habu-split-src-lib-3c078ea8" each execute
   s" src/lib/process-env.f" s" habu-split-src-lib-9b01f9aa" each execute
   s" src/lib/process-env-test.f" s" habu-split-src-lib-bd9fb454" each execute
   s" src/lib/process-argv.f" s" habu-split-src-lib-6de522a8" each execute
   s" src/lib/pg-test.f" s" habu-split-src-lib-2f59d334" each execute
   s" src/lib/pg-rows-test.f" s" habu-split-src-lib-9d63ab86" each execute
   s" src/lib/pg-pool-test.f" s" habu-split-src-lib-384cb9b1" each execute
   s" src/lib/net/web-session-test.f" s" habu-split-src-lib-1f1531e9" each execute
   s" src/lib/net/oauth-link-test.f" s" habu-split-src-lib-a0cd288c" each execute
   s" src/lib/net/httpc-test.f" s" habu-split-src-lib-64c479b0" each execute
   s" src/lib/net/curl-test.f" s" habu-split-src-lib-8251f71e" each execute
   s" src/lib/net/bearer-test.f" s" habu-split-src-lib-7e9218bd" each execute
   s" src/lib/log-test.f" s" habu-split-src-lib-e533849f" each execute
   s" src/lib/date-zone.f" s" habu-split-src-lib-33c4b4a1" each execute
   s" src/lib/crypto/evp-test.f" s" habu-split-src-lib-afc42a64" each execute
   s" src/lib/aio-test.f" s" habu-split-src-lib-370a274a" each execute
   s" src/habu/t0-x64.f" s" habu-split-src-habu-7ace0138" each execute
   s" src/habu/t0-wasm.f" s" habu-split-src-habu-aba40e9f" each execute
   s" src/habu/t0-place.f" s" habu-split-src-habu-c269c487" each execute
   s" src/habu/t0-label.f" s" habu-split-src-habu-fd8ef29e" each execute
   s" src/habu/t0-arm64.f" s" habu-split-src-habu-e1be44b5" each execute
   s" src/habu/rt.f" s" habu-split-src-habu-ef77048d" each execute
   s" src/habu/link-kernel.f" s" habu-split-src-habu-70f06557" each execute
   s" src/habu/link-code.f" s" habu-split-src-habu-0e19306d" each execute
   s" src/core/structure-make.f" s" habu-split-src-core-84e60acf" each execute
   s" src/core/structure-decl.f" s" habu-split-src-core-5b2cc304" each execute
   s" src/core/render.f" s" habu-split-src-core-a58549b4" each execute
   s" src/core/generated-declaration-protection.f" s" habu-split-src-core-03e837ac" each execute
   s" src/core/enum-decl.f" s" habu-split-src-core-9461bed5" each execute
   s" src/core/decl-event.f" s" habu-split-src-core-bd91a05e" each execute
   s" src/arch/x86-64/link.f" s" habu-split-src-arch-fe42f275" each execute
   s" src/arch/wasm/link-site.f" s" habu-split-src-arch-48014eb1" each execute
   s" src/arch/wasm/link-routines.f" s" habu-split-src-arch-c2d28c2a" each execute
   s" src/arch/wasm/link-module.f" s" habu-split-src-arch-82cef52a" each execute
   s" src/arch/wasm/link-kernel.f" s" habu-split-src-arch-7406d155" each execute
   s" src/arch/arm64/link.f" s" habu-split-src-arch-bcb952b6" each execute
   s" src/lib/allocator-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/allocator.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/argv-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/byte-buffer.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/byte-edit.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/c2-memory.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/com-dispatch.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/com-object.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/com-typelib.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/com-variant.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/ffi-abi.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/ffi-callback-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/ffi-callback-win-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/ffi-callback.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/float32-buffer-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/float32-buffer.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/float32-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/float32.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/fmath-basis-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/fmath-basis.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/fs-anchored.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/fs-identity.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/fs-mutate.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/fs-rename-noreplace-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/fs-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/genio-core.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/hashmap.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/heap-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/json-read-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/json-write-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/map-core.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/map-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/memory-children.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/memory.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/num-arithmetic-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/num-arithmetic.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/num-types-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/num-types.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/pg-parameter.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/pg-pool.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/pg-rows.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/process-chunks.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/process-command-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/process-command.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/process-cpu-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/process-cpu.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/process-cwd.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/process-fork.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/process-pty-handle-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/process-pty-handle.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/process-pty-io.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/process-tree-fixture.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/process-tree-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/process-tree.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/property.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/signal-children.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/source-lex-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/source-lex.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/span-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/spawn.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/string-option.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/string.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/time-cpu.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/utf8-scalar.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/uuid-random.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/vector-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/vector.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/zip-boundary-fixture.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/zip-count-fixture.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/zip-framing-fixture.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/zip-kind-fixture.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/zip-name-fixture.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/zip-offset-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/zip-raw.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/zip-split-fixture.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/zip-stamp-fixture.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/zip-state.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/zip-test-fixture.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/zip-types.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/array-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/byte-buffer-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/codegen-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/fs-list-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/hashmap-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/os-file.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/os-process.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/os-socket.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/os-task.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/prelude.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/process-argv-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/siphash-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" src/lib/string-test.f" s" habu-name-the-pkgs-8232640f" each execute
   s" tools/chain-run-build.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/check-all-errors-core.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/check-core.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/check-verify-child.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/check-verify-core.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/code-dump-arm.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/code-dump-core.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/code-dump-x64.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/code-owner-main.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/com-bind-lib.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/hb-build-lib.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/hb-build-report.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/hb-cli-contracts-test.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/hb-open-failure-test.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/image-size-lib.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/imagedisasm.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/imgdump.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/lsp-core.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/lsp-source-index.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/lsp-test-lib.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/lsp.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/perf-map-core.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/source-discovery-test.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/source-discovery.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/test-issuer.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/tier0-profile.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/xref-test-fixture.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/zed-run-lib.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/zed-run.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/asm-src-test.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/check.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/code-dump.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/com-bind.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/engine-size.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/gate-json-assert-core.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/hb-build.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/imagedisasm-test.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/json-only-core.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/lsp-test.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/perf-map.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/seed-main.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/seed.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/sha256-file-test.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" tools/stdlib-date-test.f" s" habu-name-the-pkgs-cef7c3c7" each execute
   s" src/lib/sparql/emit-aggregate.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/emit-alias.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/emit-arms.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/emit-binding.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/emit-branch-aggregate.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/emit-candidate.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/emit-expression.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/emit-filter.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/emit-fold.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/emit-item.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/emit-narrow.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/emit-parameter.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/emit-plan.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/emit-prune.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/emit-reads.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/emit-table.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/emit-triple.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/emit-union.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/emit-walk.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/emit.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/expression.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/iri.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/lex.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/parse.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/pattern.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/region.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/results.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/segs.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/statement.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/store-test.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/store.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/syntax.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/terms.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/validate.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql/write.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/core/arena-alloc.f" s" habu-name-the-pkgs-6e11bd49" each execute
   s" src/core/arena.f" s" habu-name-the-pkgs-6e11bd49" each execute
   s" src/core/call-window.f" s" habu-name-the-pkgs-6e11bd49" each execute
   s" src/core/check-hook.f" s" habu-name-the-pkgs-6e11bd49" each execute
   s" src/core/checker-owner-extension.f" s" habu-name-the-pkgs-6e11bd49" each execute
   s" src/core/engine-error.f" s" habu-name-the-pkgs-6e11bd49" each execute
   s" src/core/generated-declaration-dictionary.f" s" habu-name-the-pkgs-6e11bd49" each execute
   s" src/core/internal-mark.f" s" habu-name-the-pkgs-6e11bd49" each execute
   s" src/core/layout-buffer.f" s" habu-name-the-pkgs-6e11bd49" each execute
   s" src/core/operand-rows.f" s" habu-name-the-pkgs-6e11bd49" each execute
   s" src/core/path.f" s" habu-name-the-pkgs-6e11bd49" each execute
   s" src/core/prefix-boundary.f" s" habu-name-the-pkgs-6e11bd49" each execute
   s" src/core/sumtype-front.f" s" habu-name-the-pkgs-6e11bd49" each execute
   s" src/core/sumtype.f" s" habu-name-the-pkgs-6e11bd49" each execute
   s" src/core/top-row.f" s" habu-name-the-pkgs-6e11bd49" each execute
   s" src/core/type-schema.f" s" habu-name-the-pkgs-6e11bd49" each execute
   s" src/core/cell.f" s" habu-name-the-pkgs-6e11bd49" each execute
   s" src/core/combinators.f" s" habu-name-the-pkgs-6e11bd49" each execute
   s" src/core/enums.f" s" habu-name-the-pkgs-6e11bd49" each execute
   s" src/core/exec-vector.f" s" habu-name-the-pkgs-6e11bd49" each execute
   s" src/core/int-convert-retire.f" s" habu-name-the-pkgs-6e11bd49" each execute
   s" src/core/sha256.f" s" habu-name-the-pkgs-6e11bd49" each execute
   s" src/core/source-reset.f" s" habu-name-the-pkgs-6e11bd49" each execute
   s" tools/unicode/case-generate.f" s" habu-name-each-habu-ed72c281" each execute
   s" tools/unicode/class-generate.f" s" habu-name-each-habu-ed72c281" each execute
   s" tools/unicode/class-parse.f" s" habu-name-each-habu-ed72c281" each execute
   s" tools/unicode/compose-generate.f" s" habu-name-each-habu-ed72c281" each execute
   s" tools/unicode/decompose-generate.f" s" habu-name-each-habu-ed72c281" each execute
   s" tools/unicode/script-generate.f" s" habu-name-each-habu-ed72c281" each execute
   s" tools/unicode/case-generate-main.f" s" habu-name-each-habu-ed72c281" each execute
   s" tools/unicode/case-verify-main.f" s" habu-name-each-habu-ed72c281" each execute
   s" tools/unicode/class-generate-main.f" s" habu-name-each-habu-ed72c281" each execute
   s" tools/unicode/class-verify-main.f" s" habu-name-each-habu-ed72c281" each execute
   s" tools/unicode/compose-generate-main.f" s" habu-name-each-habu-ed72c281" each execute
   s" tools/unicode/compose-verify-main.f" s" habu-name-each-habu-ed72c281" each execute
   s" tools/unicode/decompose-generate-main.f" s" habu-name-each-habu-ed72c281" each execute
   s" tools/unicode/decompose-verify-main.f" s" habu-name-each-habu-ed72c281" each execute
   s" tools/unicode/script-generate-main.f" s" habu-name-each-habu-ed72c281" each execute
   s" tools/unicode/script-verify-main.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/habu/boot-cells.f" s" habu-name-the-pkgs-d260ec96" each execute
   s" src/habu/boot-x64.f" s" habu-name-the-pkgs-d260ec96" each execute
   s" src/habu/crash-x64.f" s" habu-name-the-pkgs-d260ec96" each execute
   s" src/habu/debug-watch.f" s" habu-name-the-pkgs-d260ec96" each execute
   s" src/habu/driver-io.f" s" habu-name-the-pkgs-d260ec96" each execute
   s" src/habu/intern-table.f" s" habu-name-the-pkgs-d260ec96" each execute
   s" src/habu/kernel-format.f" s" habu-name-the-pkgs-d260ec96" each execute
   s" src/habu/kernel-x64.f" s" habu-name-the-pkgs-d260ec96" each execute
   s" src/habu/link-band.f" s" habu-name-the-pkgs-d260ec96" each execute
   s" src/habu/link-copy.f" s" habu-name-the-pkgs-d260ec96" each execute
   s" src/habu/link-data.f" s" habu-name-the-pkgs-d260ec96" each execute
   s" src/habu/link-map.f" s" habu-name-the-pkgs-d260ec96" each execute
   s" src/habu/main.f" s" habu-name-the-pkgs-d260ec96" each execute
   s" src/habu/primitive-registry.f" s" habu-name-the-pkgs-d260ec96" each execute
   s" src/habu/primitive-source.f" s" habu-name-the-pkgs-d260ec96" each execute
   s" src/habu/prims.f" s" habu-name-the-pkgs-d260ec96" each execute
   s" src/habu/stepper.f" s" habu-name-the-pkgs-d260ec96" each execute
   s" src/habu/t0-emit.f" s" habu-name-the-pkgs-d260ec96" each execute
   s" src/habu/t0.f" s" habu-name-the-pkgs-d260ec96" each execute
   s" src/habu/verify-source.f" s" habu-name-the-pkgs-d260ec96" each execute
   s" src/lib/test/allocator-cases.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/test/counting-allocator.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/test/subject-report.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/test/suite.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/test/xmodem-frame.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/test/assert-test.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/test/assert.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/test/ending.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/test/record.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/test/runner.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/test/subject-child.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/unicode/script-data.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/unicode/visible-data.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/net/event-stream-test.f" s" habu-name-the-pkgs-f6ecb9ad" each execute
   s" src/lib/net/event-stream.f" s" habu-name-the-pkgs-f6ecb9ad" each execute
   s" src/lib/net/http-arena.f" s" habu-name-the-pkgs-f6ecb9ad" each execute
   s" src/lib/net/http-basic.f" s" habu-name-the-pkgs-f6ecb9ad" each execute
   s" src/lib/net/http-request.f" s" habu-name-the-pkgs-f6ecb9ad" each execute
   s" src/lib/net/http-response.f" s" habu-name-the-pkgs-f6ecb9ad" each execute
   s" src/lib/net/http-router.f" s" habu-name-the-pkgs-f6ecb9ad" each execute
   s" src/lib/net/http-static.f" s" habu-name-the-pkgs-f6ecb9ad" each execute
   s" src/lib/net/mcp-routes.f" s" habu-name-the-pkgs-f6ecb9ad" each execute
   s" src/lib/net/test-bearer.f" s" habu-name-the-pkgs-f6ecb9ad" each execute
   s" src/lib/net/ws-frame.f" s" habu-name-the-pkgs-f6ecb9ad" each execute
   s" src/compiler/native/abi.f" s" habu-name-the-pkgs-29ed26cb" each execute
   s" src/compiler/native/callback-stub.f" s" habu-name-the-pkgs-29ed26cb" each execute
   s" src/compiler/native/definition.f" s" habu-name-the-pkgs-29ed26cb" each execute
   s" src/compiler/native/dict.f" s" habu-name-the-pkgs-29ed26cb" each execute
   s" src/compiler/native/emission.f" s" habu-name-the-pkgs-29ed26cb" each execute
   s" src/compiler/native/publish.f" s" habu-name-the-pkgs-29ed26cb" each execute
   s" src/compiler/native/shadow.f" s" habu-name-the-pkgs-29ed26cb" each execute
   s" src/arch/x86-64/asm.f" s" habu-name-the-pkgs-288c8270" each execute
   s" src/arch/x86-64/boot.f" s" habu-name-the-pkgs-288c8270" each execute
   s" src/arch/x86-64/disasm.f" s" habu-name-the-pkgs-288c8270" each execute
   s" src/arch/x86-64/fault.f" s" habu-name-the-pkgs-288c8270" each execute
   s" src/arch/x86-64/float.f" s" habu-name-the-pkgs-288c8270" each execute
   s" src/arch/x86-64/icode.f" s" habu-name-the-pkgs-288c8270" each execute
   s" src/arch/x86-64/kernel.f" s" habu-name-the-pkgs-288c8270" each execute
   s" src/arch/x86-64/rt.f" s" habu-name-the-pkgs-288c8270" each execute
   s" src/arch/x86-64/target.f" s" habu-name-the-pkgs-288c8270" each execute
   s" src/lib/secret/azure.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/secret/dir.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/secret/linux.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/secret/macos-test.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/secret/macos.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/secret/windows-test.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/secret/windows.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/arch/arm64/asm.f" s" habu-name-the-pkgs-6291fba7" each execute
   s" src/arch/arm64/boot.f" s" habu-name-the-pkgs-6291fba7" each execute
   s" src/arch/arm64/disasm.f" s" habu-name-the-pkgs-6291fba7" each execute
   s" src/arch/arm64/icode.f" s" habu-name-the-pkgs-6291fba7" each execute
   s" src/arch/arm64/mnem.f" s" habu-name-the-pkgs-6291fba7" each execute
   s" src/arch/arm64/target.f" s" habu-name-the-pkgs-6291fba7" each execute
   s" src/arch/wasm/code.f" s" habu-name-the-pkgs-a005a4f8" each execute
   s" src/arch/wasm/kernel-map.f" s" habu-name-the-pkgs-a005a4f8" each execute
   s" src/arch/wasm/kernel-words.f" s" habu-name-the-pkgs-a005a4f8" each execute
   s" src/arch/wasm/leb.f" s" habu-name-the-pkgs-a005a4f8" each execute
   s" src/arch/wasm/link.f" s" habu-name-the-pkgs-a005a4f8" each execute
   s" src/arch/wasm/profile.f" s" habu-name-the-pkgs-a005a4f8" each execute
   s" src/arch/wasm/target.f" s" habu-name-the-pkgs-a005a4f8" each execute
   s" src/compiler/binding.f" s" habu-name-the-pkgs-54063011" each execute
   s" src/compiler/digest.f" s" habu-name-the-pkgs-54063011" each execute
   s" src/compiler/fixed-body.f" s" habu-name-the-pkgs-54063011" each execute
   s" src/compiler/numeric-policy.f" s" habu-name-the-pkgs-54063011" each execute
   s" src/compiler/target.f" s" habu-name-the-pkgs-54063011" each execute
   s" src/compiler/workspace.f" s" habu-name-the-pkgs-54063011" each execute
   s" src/lib/xml/names.f" s" habu-name-the-pkgs-edab595c" each execute
   s" src/lib/xml/read.f" s" habu-name-the-pkgs-edab595c" each execute
   s" src/lib/xml/reject.f" s" habu-name-the-pkgs-edab595c" each execute
   s" src/lib/xml/scalar.f" s" habu-name-the-pkgs-edab595c" each execute
   s" src/lib/xml/source.f" s" habu-name-the-pkgs-edab595c" each execute
   s" src/lib/xml/state.f" s" habu-name-the-pkgs-edab595c" each execute
   s" src/lib/xml/write.f" s" habu-name-the-pkgs-edab595c" each execute
   s" src/os/linux-x86-64/boot.f" s" habu-name-the-pkgs-464f3204" each execute
   s" src/os/linux-x86-64/fault-frame.f" s" habu-name-the-pkgs-464f3204" each execute
   s" src/os/linux-x86-64/rows.f" s" habu-name-the-pkgs-464f3204" each execute
   s" src/os/linux-x86-64/kernel.f" s" habu-name-the-pkgs-464f3204" each execute
   s" src/os/linux-x86-64/proc-control.f" s" habu-name-the-pkgs-464f3204" each execute
   s" src/os/linux-x86-64/proc-watch.f" s" habu-name-the-pkgs-464f3204" each execute
   s" src/os/linux-x86-64/sys.f" s" habu-name-the-pkgs-464f3204" each execute
   s" src/lib/json/copy.f" s" habu-name-the-pkgs-dc9f7312" each execute
   s" src/lib/json/equal.f" s" habu-name-the-pkgs-dc9f7312" each execute
   s" src/lib/json/pointer.f" s" habu-name-the-pkgs-dc9f7312" each execute
   s" src/lib/json/read.f" s" habu-name-the-pkgs-dc9f7312" each execute
   s" src/lib/json/value.f" s" habu-name-the-pkgs-dc9f7312" each execute
   s" src/lib/json/write.f" s" habu-name-the-pkgs-dc9f7312" each execute
   s" src/lib/browser/app-test.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/browser/app.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/odata/expand.f" s" habu-name-the-pkgs-51282bd2" each execute
   s" src/lib/odata/filter.f" s" habu-name-the-pkgs-51282bd2" each execute
   s" src/lib/odata/key.f" s" habu-name-the-pkgs-51282bd2" each execute
   s" src/lib/odata/metadata.f" s" habu-name-the-pkgs-51282bd2" each execute
   s" src/lib/odata/response.f" s" habu-name-the-pkgs-51282bd2" each execute
   s" src/os/windows-x86-64/boot.f" s" habu-name-the-pkgs-4115f1bc" each execute
   s" src/os/windows-x86-64/fault-frame.f" s" habu-name-the-pkgs-4115f1bc" each execute
   s" src/os/windows-x86-64/rows.f" s" habu-name-the-pkgs-4115f1bc" each execute
   s" src/os/windows-x86-64/kernel.f" s" habu-name-the-pkgs-4115f1bc" each execute
   s" src/os/windows-x86-64/sys.f" s" habu-name-the-pkgs-4115f1bc" each execute
   s" src/arch/tic6x/asm.f" s" habu-name-the-pkgs-29a03633" each execute
   s" src/arch/tic6x/eabi.f" s" habu-name-the-pkgs-29a03633" each execute
   s" src/arch/tic6x/facts.f" s" habu-name-the-pkgs-29a03633" each execute
   s" src/arch/tic6x/sim.f" s" habu-name-the-pkgs-29a03633" each execute
   s" src/lib/encoding/data.f" s" habu-name-the-pkgs-4f3377dc" each execute
   s" src/lib/encoding/fault.f" s" habu-name-the-pkgs-4f3377dc" each execute
   s" src/lib/encoding/iso-2022-jp-test.f" s" habu-name-the-pkgs-4f3377dc" each execute
   s" src/lib/encoding/iso-2022-jp.f" s" habu-name-the-pkgs-4f3377dc" each execute
   s" tools/encoding/generate.f" s" habu-name-each-habu-ed72c281" each execute
   s" tools/encoding/generate-main.f" s" habu-name-each-habu-ed72c281" each execute
   s" tools/encoding/verify-main.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/html/encoding.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/html/form.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/os-file/posix.f" s" habu-name-the-pkgs-e51d6798" each execute
   s" src/lib/os-file/windows-test.f" s" habu-name-the-pkgs-e51d6798" each execute
   s" src/lib/os-file/windows.f" s" habu-name-the-pkgs-e51d6798" each execute
   s" src/os/linux-aarch64/proc-control.f" s" habu-name-the-pkgs-41f75d14" each execute
   s" src/os/linux-aarch64/proc-watch.f" s" habu-name-the-pkgs-41f75d14" each execute
   s" src/os/linux-aarch64/sys.f" s" habu-name-the-pkgs-41f75d14" each execute
   s" src/os/macos/sign2.f" s" habu-name-the-pkgs-96ac7bd4" each execute
   s" src/os/macos/layout.f" s" habu-name-the-pkgs-96ac7bd4" each execute
   s" src/os/macos/target.f" s" habu-name-the-pkgs-96ac7bd4" each execute
   s" src/os/macos-aarch64/proc-control.f" s" habu-name-the-pkgs-4e9ba8f6" each execute
   s" src/os/macos-aarch64/proc-watch.f" s" habu-name-the-pkgs-4e9ba8f6" each execute
   s" src/os/macos-aarch64/sys.f" s" habu-name-the-pkgs-4e9ba8f6" each execute
   s" src/compiler/target/model.f" s" habu-name-the-pkgs-dfc24857" each execute
   s" src/compiler/target/native-binding.f" s" habu-name-the-pkgs-dfc24857" each execute
   s" src/lib/aio/linux.f" s" habu-name-the-pkgs-70b75943" each execute
   s" src/lib/aio/windows.f" s" habu-name-the-pkgs-70b75943" each execute
   s" src/lib/date-zone/posix.f" s" habu-name-the-pkgs-39445adb" each execute
   s" src/lib/date-zone/windows.f" s" habu-name-the-pkgs-39445adb" each execute
   s" src/lib/os-process/posix.f" s" habu-name-the-pkgs-59f0c02a" each execute
   s" src/lib/os-process/windows.f" s" habu-name-the-pkgs-59f0c02a" each execute
   s" src/lib/os-socket/posix.f" s" habu-name-the-pkgs-aab9b95e" each execute
   s" src/lib/os-socket/windows.f" s" habu-name-the-pkgs-aab9b95e" each execute
   s" src/lib/os-task/posix.f" s" habu-name-the-pkgs-2c52e12d" each execute
   s" src/lib/os-task/windows.f" s" habu-name-the-pkgs-2c52e12d" each execute
   s" src/lib/type/deftype.f" s" habu-name-the-pkgs-1702c0e4" each execute
   s" src/lib/type/extent-role.f" s" habu-name-the-pkgs-1702c0e4" each execute
   s" src/os/linux/sign.f" s" habu-name-the-pkgs-db8c35e8" each execute
   s" src/os/linux/target.f" s" habu-name-the-pkgs-db8c35e8" each execute
   s" src/lib/adt/option.f" s" habu-name-the-pkgs-cb1a6f31" each execute
   s" src/lib/adt/result.f" s" habu-name-the-pkgs-cb1a6f31" each execute
   s" src/os/wasm/layout.f" s" habu-name-the-pkgs-216c1601" each execute
   s" src/os/wasm/target.f" s" habu-name-the-pkgs-216c1601" each execute
   s" src/arch/arm32/asm.f" s" habu-name-the-pkgs-17f7f895" each execute
   s" src/lib/crypto/evp.f" s" habu-name-the-pkgs-72c9f789" each execute
   s" src/lib/power/macos.f" s" habu-name-the-pkgs-e7c284c6" each execute
   s" src/os/fixed-host-layout.f" s" habu-name-the-pkgs-d120d465" each execute
   s" src/os/windows/target.f" s" habu-name-the-pkgs-f566871f" each execute
   s" src/arch/arm64/kernel-object.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/arch/x86-64/kernel-object.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/core/arena-pages.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/habu/debug.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/habu/intern.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/habu/linker.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/aio.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/arena-test.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/argv.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/com.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/date.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/encoding.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/fs.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/html.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/json.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/log.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/map.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/net/bearer.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/net/httpc.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/net/http.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/net/mcp.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/net/web-session.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/net/ws.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/odata.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/pg.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/power.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/secret.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/signal-test.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/sparql-test.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/test/subject.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/time.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/unicode/script.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/unicode/visible.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/uuid.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/xml.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/zip.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/zip-test.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/os/linux/elf.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/os/macos/macho.f" s" habu-name-each-habu-ed72c281" each execute
   s" test/arena.f" s" habu-keep-every-baked-68209378" each execute
   s" test/build-items-definers.f" s" habu-keep-every-baked-68209378" each execute
   s" test/build-items.f" s" habu-keep-every-baked-68209378" each execute
   s" test/c2-field-loan-other.f" s" habu-keep-every-baked-68209378" each execute
   s" test/c2-field-loan-rejections.f" s" habu-keep-every-baked-68209378" each execute
   s" test/c2-init-program.f" s" habu-keep-every-baked-68209378" each execute
   s" test/c2-init-schema.f" s" habu-keep-every-baked-68209378" each execute
   s" test/c2-init-schema-types.f" s" habu-keep-every-baked-68209378" each execute
   s" test/c2-memory-native-boundary.f" s" habu-keep-every-baked-68209378" each execute
   s" test/c2-mut-records.f" s" habu-keep-every-baked-68209378" each execute
   s" test/c2-mut-records-types.f" s" habu-keep-every-baked-68209378" each execute
   s" test/c2-owner-producer-rejections.f" s" habu-keep-every-baked-68209378" each execute
   s" test/c2-owner-producer-throws.f" s" habu-keep-every-baked-68209378" each execute
   s" test/cast-negative-suite.f" s" habu-keep-every-baked-68209378" each execute
   s" test/catch-stale-suite.f" s" habu-keep-every-baked-68209378" each execute
   s" test/catch-success-image-consumer.f" s" habu-keep-every-baked-68209378" each execute
   s" test/catch-success-image-subject.f" s" habu-keep-every-baked-68209378" each execute
   s" test/catch-success-override.f" s" habu-keep-every-baked-68209378" each execute
   s" test/certify-does-definer.f" s" habu-keep-every-baked-68209378" each execute
   s" test/checker-completion.f" s" habu-keep-every-baked-68209378" each execute
   s" test/checker-completion-part.f" s" habu-keep-every-baked-68209378" each execute
   s" test/checker-dead-path-suite.f" s" habu-keep-every-baked-68209378" each execute
   s" test/checker-soundness-suite.f" s" habu-keep-every-baked-68209378" each execute
   s" test/checker-soundness-words.f" s" habu-keep-every-baked-68209378" each execute
   s" test/checker-verify-pkg-scope.f" s" habu-keep-every-baked-68209378" each execute
   s" test/code-dump-x64.f" s" habu-keep-every-baked-68209378" each execute
   s" test/compiler/checker-model-cases.f" s" habu-keep-every-baked-68209378" each execute
   s" test/compiler/checker-model-manifest.f" s" habu-keep-every-baked-68209378" each execute
   s" test/compiler/native-lexical-recovery.f" s" habu-keep-every-baked-68209378" each execute
   s" test/compiler/native-plusloop.f" s" habu-keep-every-baked-68209378" each execute
   s" test/compiler/native-vocab.f" s" habu-keep-every-baked-68209378" each execute
   s" test/compiler/native-wide-mem.f" s" habu-keep-every-baked-68209378" each execute
   s" test/compiler/native-word-binding.f" s" habu-keep-every-baked-68209378" each execute
   s" test/compiler/shadow-kinds-fixture.f" s" habu-keep-every-baked-68209378" each execute
   s" test/compiler/stored-type-param.f" s" habu-keep-every-baked-68209378" each execute
   s" test/compiler/workspace.f" s" habu-keep-every-baked-68209378" each execute
   s" test/compiler/workspace-fill.f" s" habu-keep-every-baked-68209378" each execute
   s" test/deftype-dup-bad.f" s" habu-keep-every-baked-68209378" each execute
   s" test/deftype-suite.f" s" habu-keep-every-baked-68209378" each execute
   s" test/engine-stack-debugger.f" s" habu-keep-every-baked-68209378" each execute
   s" test/engine-stack-lifecycle.f" s" habu-keep-every-baked-68209378" each execute
   s" test/engine-stack-lifecycle-lib.f" s" habu-keep-every-baked-68209378" each execute
   s" test/engine-stack-wide.f" s" habu-keep-every-baked-68209378" each execute
   s" test/engine-suite.f" s" habu-keep-every-baked-68209378" each execute
   s" test/entry-rec.f" s" habu-keep-every-baked-68209378" each execute
   s" test/enum-decl-suite.f" s" habu-keep-every-baked-68209378" each execute
   s" test/ffi-callback-child.f" s" habu-keep-every-baked-68209378" each execute
   s" test/ffi-callback-fixture.f" s" habu-keep-every-baked-68209378" each execute
   s" test/fixtures/error/tail.f" s" habu-keep-every-baked-68209378" each execute
   s" test/fixtures/file-cut/words.f" s" habu-keep-every-baked-68209378" each execute
   s" test/fixtures/file-objects/export-main.f" s" habu-keep-every-baked-68209378" each execute
   s" test/fixtures/file-objects/kept-zip.f" s" habu-keep-every-baked-68209378" each execute
   s" test/fixtures/file-objects/seal-first.f" s" habu-keep-every-baked-68209378" each execute
   s" test/fixtures/locate/alpha.f" s" habu-keep-every-baked-68209378" each execute
   s" test/fixtures/memory-profile/derived-files.f" s" habu-keep-every-baked-68209378" each execute
   s" test/fixtures/memory-profile/files.f" s" habu-keep-every-baked-68209378" each execute
   s" test/fixtures/require-check/fault-private.f" s" habu-keep-every-baked-68209378" each execute
   s" test/fixtures/require-check/using-over.f" s" habu-keep-every-baked-68209378" each execute
   s" test/fixtures/require-check/using-over-name.f" s" habu-keep-every-baked-68209378" each execute
   s" test/gate-stdlib-cases.f" s" habu-keep-every-baked-68209378" each execute
   s" test/gate-stdlib-lib.f" s" habu-keep-every-baked-68209378" each execute
   s" test/heap.f" s" habu-keep-every-baked-68209378" each execute
   s" test/layout-buffer.f" s" habu-keep-every-baked-68209378" each execute
   s" test/layout-valid-active-bad.f" s" habu-keep-every-baked-68209378" each execute
   s" test/layout-valid-guard-base.f" s" habu-keep-every-baked-68209378" each execute
   s" test/layout-valid-root-bad.f" s" habu-keep-every-baked-68209378" each execute
   s" test/linear-suite.f" s" habu-keep-every-baked-68209378" each execute
   s" test/local-spelling-suite.f" s" habu-keep-every-baked-68209378" each execute
   s" test/native-multi-error-recovery.f" s" habu-keep-every-baked-68209378" each execute
   s" test/ndict-binding.f" s" habu-keep-every-baked-68209378" each execute
   s" test/policy/allow-bound.f" s" habu-keep-every-baked-68209378" each execute
   s" test/policy/allow-task-package.f" s" habu-keep-every-baked-68209378" each execute
   s" test/policy/defname-endloc.f" s" habu-keep-every-baked-68209378" each execute
   s" test/policy/own-keyword.f" s" habu-keep-every-baked-68209378" each execute
   s" test/policy/own-p2-keyword.f" s" habu-keep-every-baked-68209378" each execute
   s" test/policy/scoped/src/a.f" s" habu-keep-every-baked-68209378" each execute
   s" test/postpone-define.f" s" habu-keep-every-baked-68209378" each execute
   s" test/postpone-effect.f" s" habu-keep-every-baked-68209378" each execute
   s" test/prof-index.f" s" habu-keep-every-baked-68209378" each execute
   s" test/program-diagnostic-export.f" s" habu-keep-every-baked-68209378" each execute
   s" test/rejection-tasks.f" s" habu-keep-every-baked-68209378" each execute
   s" test/rejection-tasks-race.f" s" habu-keep-every-baked-68209378" each execute
   s" test/signature-nesting.f" s" habu-keep-every-baked-68209378" each execute
   s" test/sparql/server.f" s" habu-keep-every-baked-68209378" each execute
   s" test/stack-guard.f" s" habu-keep-every-baked-68209378" each execute
   s" test/structure-decl-suite.f" s" habu-keep-every-baked-68209378" each execute
   s" test/structure-mutual.f" s" habu-keep-every-baked-68209378" each execute
   s" test/top-row-storage-test.f" s" habu-keep-every-baked-68209378" each execute
   s" test/type-ctor-suite.f" s" habu-keep-every-baked-68209378" each execute
   s" test/type-decl-suite.f" s" habu-keep-every-baked-68209378" each execute
   s" test/type-linear-rec.f" s" habu-keep-every-baked-68209378" each execute
   s" test/type-linear-suite.f" s" habu-keep-every-baked-68209378" each execute
   s" test/type-match-suite.f" s" habu-keep-every-baked-68209378" each execute
   s" test/underdepth-gate.f" s" habu-keep-every-baked-68209378" each execute
   s" test/using-test.f" s" habu-keep-every-baked-68209378" each execute
   s" test/wasm/kernel.f" s" habu-keep-every-baked-68209378" each execute
   s" test/wasm/kernel-reals.f" s" habu-keep-every-baked-68209378" each execute
   s" test/x86-64-boot-harness.f" s" habu-keep-every-baked-68209378" each execute
   s" test/x86-64-emit.f" s" habu-keep-every-baked-68209378" each execute
   s" test/x86-64-emit-rejections.f" s" habu-keep-every-baked-68209378" each execute
   s" test/x86-64-peer-harness.f" s" habu-keep-every-baked-68209378" each execute
   s" test/zip-killed-source.f" s" habu-keep-every-baked-68209378" each execute
   s" test/zip-temp-consumer.f" s" habu-keep-every-baked-68209378" each execute
   s" tools/lsp-check.f" s" habu-name-each-habu-ed72c281" each execute   s" src/lib/browser/event.f" s" habu-name-the-pkgs-91375999" each execute
   s" src/lib/browser/host-test.f" s" habu-name-the-pkgs-91375999" each execute
   s" src/lib/browser/host.f" s" habu-name-the-pkgs-91375999" each execute
   s" src/lib/html/form-test.f" s" habu-name-the-pkgs-5f410fc5" each execute
   s" src/lib/os-file/not-empty.f" s" habu-name-the-pkgs-e51d6798" each execute
   s" src/lib/scrape/address-test.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/scrape/address.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/scrape/mark-test.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/scrape/mark.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/scrape/run-test.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/scrape/run.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/scrape/url-test.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/scrape/url.f" s" habu-name-each-habu-ed72c281" each execute
   s" src/lib/secret/dir-test.f" s" habu-name-the-pkgs-8268aaf4" each execute
   s" src/lib/secret/linux-test.f" s" habu-name-the-pkgs-8268aaf4" each execute
   s" src/lib/sparql/results-test.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/runtime-test.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/test/eval.f" s" habu-name-the-pkgs-d8dbe14a" each execute
   s" src/lib/test/fifo.f" s" habu-name-the-pkgs-d8dbe14a" each execute
   s" src/lib/test/socket.f" s" habu-name-the-pkgs-d8dbe14a" each execute
   s" src/lib/test/stop-child.f" s" habu-name-the-pkgs-d8dbe14a" each execute
   s" src/lib/test/wait.f" s" habu-name-the-pkgs-d8dbe14a" each execute
   s" src/lib/unicode/case-data.f" s" habu-name-the-pkgs-601209b2" each execute
   s" src/lib/unicode/class-data.f" s" habu-name-the-pkgs-601209b2" each execute
   s" src/lib/unicode/class.f" s" habu-name-the-pkgs-601209b2" each execute
   s" src/lib/unicode/collate-data.f" s" habu-name-the-pkgs-601209b2" each execute
   s" src/lib/unicode/compose-data.f" s" habu-name-the-pkgs-601209b2" each execute
   s" src/lib/unicode/decompose-data.f" s" habu-name-the-pkgs-601209b2" each execute
   s" src/lib/unicode/decompose.f" s" habu-name-the-pkgs-601209b2" each execute
   s" src/lib/unicode/line-break-test.f" s" habu-name-the-pkgs-601209b2" each execute
   s" src/lib/unicode/line-break.f" s" habu-name-the-pkgs-601209b2" each execute
   s" src/lib/unicode/simple-fold-data.f" s" habu-name-the-pkgs-601209b2" each execute
   s" src/lib/unicode/table.f" s" habu-name-the-pkgs-601209b2" each execute
   s" tools/encoding/verify.f" s" habu-name-the-pkgs-252d1407" each execute
   s" tools/unicode/case-verify.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/class-verify.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/collate-generate-main.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/collate-generate.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/collate-verify-main.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/compose-verify.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/decompose-verify.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/script-verify.f" s" habu-name-the-pkgs-f41feeae" each execute
   ;

\ The top-level packages each LISTED file opens today, a line each; a line goes
\ when its file no longer opens the package, and no line is added.
: RECORDS ( [ str str -- ] -- ) {: each :}
   s" src/core/checker.f" s" CHECKER-REG" each execute
   s" src/core/checker.f" s" CHECK" each execute
   s" src/core/checker.f" s" CHECKER-EFFECT-AUTHORITY" each execute
   s" src/core/checker.f" s" CHECKER-USE" each execute
   s" src/core/checker.f" s" CHECKER-RESOLVE" each execute
   s" src/core/checker.f" s" CHECKER-QUOT-FRESH" each execute
   s" src/core/checker.f" s" CHECKER-DECL" each execute
   s" src/core/checker.f" s" CHECKER-RESYNC" each execute
   s" src/core/checker.f" s" SRCLOC" each execute
   s" src/core/checker.f" s" CODE-SPACE" each execute
   s" src/core/checker.f" s" XREF" each execute
   s" src/core/checker.f" s" CHECKER-OVERLAY" each execute
   s" src/core/checker.f" s" CHECKER-TAPE" each execute
   s" src/core/checker.f" s" CHECKER-LBUF" each execute
   s" src/core/checker.f" s" CHECKER-ITEMS" each execute
   s" src/core/checker.f" s" CHECKER-PREFLIGHT" each execute
   s" src/habu/layout.f" s" ENGINE-GPR" each execute
   s" src/habu/layout.f" s" ENGINE-FPR" each execute
   s" src/habu/layout.f" s" CODE-BAND" each execute
   s" src/habu/layout.f" s" DKIND" each execute
   s" src/habu/layout.f" s" BREAKPOINT" each execute
   s" src/habu/layout.f" s" EVAL-FRAME" each execute
   s" src/habu/layout.f" s" SRCLOC" each execute
   s" src/habu/layout.f" s" HIDX" each execute
   s" src/habu/layout.f" s" REGION-ALIAS" each execute
   s" src/habu/layout.f" s" SIGNAL-ABI" each execute
   s" src/habu/layout.f" s" GENIO-ABI" each execute
   s" src/habu/layout.f" s" ENGINE-MAIN" each execute
   s" src/habu/layout.f" s" PROVIDED-XT" each execute
   s" src/habu/layout.f" s" CHILD-ABI" each execute
   s" src/habu/layout.f" s" TYPE-OP-ABI" each execute
   s" src/habu/layout.f" s" NCOMP-DISPATCH" each execute
   s" src/habu/layout.f" s" BODY-TEXT" each execute
   s" src/habu/layout.f" s" BODY-ITEMS" each execute
   s" src/habu/layout.f" s" BODY-ITEM-KIND" each execute
   s" src/habu/layout.f" s" ITEM-ABI" each execute
   s" src/habu/layout.f" s" BOOT" each execute
   s" src/habu/layout.f" s" DEF-OCC" each execute
   s" src/habu/layout.f" s" USER-BAND" each execute
   s" src/habu/layout.f" s" MEM-ABI" each execute
   s" src/habu/layout.f" s" FMT-ABI" each execute
   s" src/habu/layout.f" s" STRING-ABI" each execute
   s" src/habu/layout.f" s" FFI-ABI" each execute
   s" src/habu/layout.f" s" FS-ABI" each execute
   s" src/habu/layout.f" s" REASON-ABI" each execute
   s" src/habu/layout.f" s" OS-TASK-ABI" each execute
   s" src/habu/layout.f" s" BLOCK-HEAP-ABI" each execute
   s" src/habu/layout.f" s" FS-PATH-ABI" each execute
   s" src/habu/layout.f" s" OS-FILE-ABI" each execute
   s" src/habu/layout.f" s" WRITE-ABI" each execute
   s" src/habu/layout.f" s" PKGSNAP" each execute
   s" src/habu/layout.f" s" RELOC" each execute
   s" src/habu/layout.f" s" APP-ENTRY" each execute
   s" src/habu/layout.f" s" REPLAY-SCOPE" each execute
   s" src/habu/layout.f" s" ENCLOSING" each execute
   s" src/habu/layout.f" s" BODY-SOURCE" each execute
   s" src/habu/habu2.f" s" ENGINE-EMIT" each execute
   s" src/habu/habu2.f" s" RELOC-EMIT" each execute
   s" src/habu/habu2.f" s" BP-CALLER" each execute
   s" src/habu/habu2.f" s" KWDATA" each execute
   s" src/habu/habu2.f" s" DECL-OWNER" each execute
   s" src/habu/habu2.f" s" DEF-TRUST" each execute
   s" src/habu/habu2.f" s" LASTC-TRUST" each execute
   s" src/habu/habu2.f" s" DOESPATCH" each execute
   s" src/habu/habu2.f" s" DEFWRITE" each execute
   s" src/habu/habu2.f" s" DOES-REC" each execute
   s" src/habu/habu2.f" s" LABELS" each execute
   s" src/habu/habu1.f" s" ENGINE-EMIT" each execute
   s" src/habu/habu1.f" s" HIDX-EMIT" each execute
   s" src/habu/habu1.f" s" EM-DEF-OCC" each execute
   s" src/habu/habu1.f" s" WLFIND" each execute
   s" src/habu/habu1.f" s" OVERLAY-EMIT" each execute
   s" src/habu/habu1.f" s" DECL-OWNER" each execute
   s" src/habu/habu1.f" s" LIBC-OS" each execute
   s" src/habu/habu1.f" s" NPUBWIN" each execute
   s" src/core/include.f" s" LOADER" each execute
   s" src/core/include.f" s" REQUIRE-REG" each execute
   s" src/core/include.f" s" SOURCE-INPUT" each execute
   s" src/core/include.f" s" SOURCE-ROOT" each execute
   s" src/core/include.f" s" SOURCE-UNIT" each execute
   s" src/core/include.f" s" SOURCE-EVENT" each execute
   s" src/core/include.f" s" CHECK" each execute
   s" src/core/check-walk.f" s" CHECK" each execute
   s" src/core/check-walk.f" s" CHECKER-DECL-FRAME" each execute
   s" src/core/check-walk.f" s" CHECKER-REG" each execute
   s" src/core/check-walk.f" s" CHECKER-PREFIX" each execute
   s" src/core/check-walk.f" s" CHECKER-PREFLIGHT" each execute
   s" src/habu/xref.f" s" XREF" each execute
   s" src/habu/xref.f" s" GENERATED-DECL-NAME-PREFLIGHT" each execute
   s" src/habu/xref.f" s" DEF-OCC" each execute
   s" src/habu/xref.f" s" CODE-RECLAIM" each execute
   s" src/habu/xref.f" s" CHECKER-RESYNC" each execute
   s" src/lib/fs-mutate-test.f" s" FS-TEST" each execute
   s" src/lib/fs-mutate-test.f" s" FMT-TMPDIR" each execute
   s" src/lib/fs-mutate-test.f" s" FMT-CWD" each execute
   s" src/lib/fs-mutate-test.f" s" FMT-SPECIAL" each execute
   s" src/lib/fs-mutate-test.f" s" FMT-TASKS" each execute
   s" src/lib/fs-mutate-test.f" s" FMT-GROW" each execute
   s" src/lib/fs-mutate-test.f" s" FMT-STUCK" each execute
   s" src/lib/fs-mutate-test.f" s" FMT-RACE" each execute
   s" src/core/type-family.f" s" TFAM" each execute
   s" src/core/type-family.f" s" TYPE-NAME" each execute
   s" src/core/type-family.f" s" TYPE-FIELD" each execute
   s" src/core/type-family.f" s" SCHEMA-REG" each execute
   s" src/core/generated-declaration.f" s" DECL-REJECT" each execute
   s" src/core/generated-declaration.f" s" DECL-REPLAY" each execute
   s" src/core/generated-declaration.f" s" CHECKER-DECL-FRAME" each execute
   s" src/core/generated-declaration.f" s" TYPE-DECL" each execute
   s" src/lib/process.f" s" PCAP" each execute
   s" src/lib/process.f" s" PROCESS" each execute
   s" src/lib/process.f" s" PROC-RAW" each execute
   s" src/lib/memory-test.f" s" MEMT" each execute
   s" src/lib/memory-test.f" s" MEM-FATAL-TEST" each execute
   s" tools/lint/text.f" s" LINT-SLAB" each execute
   s" tools/lint/text.f" s" LINT-SOURCE" each execute
   s" tools/lint/text.f" s" LINT-SPLIT" each execute
   s" src/lib/net/ws-test.f" s" WS" each execute
   s" src/lib/net/ws-test.f" s" HTTP" each execute
   s" src/lib/net/ws-test.f" s" WS-TEST" each execute
   s" src/lib/net/test-issuer-test.f" s" HTTP" each execute
   s" src/lib/net/test-issuer-test.f" s" BEARER" each execute
   s" src/lib/net/test-issuer-test.f" s" TEST-ISSUER-TEST" each execute
   s" src/lib/net/model-test.f" s" MODEL-FIXTURE" each execute
   s" src/lib/net/model-test.f" s" MODEL-PEER" each execute
   s" src/lib/net/model-test.f" s" MODEL-TEST" each execute
   s" src/lib/net/http-test.f" s" HTTP" each execute
   s" src/lib/net/http-test.f" s" HTTP-TEST" each execute
   s" src/lib/net/curl.f" s" CURL" each execute
   s" src/core/util.f" s" CORE-PREFIX" each execute
   s" src/core/util.f" s" ERROR-TEXT" each execute
   s" src/core/util.f" s" KERNEL-SEARCH" each execute
   s" tools/check-verify-child-lib.f" s" CHECK-VERIFY-CHILD" each execute
   s" src/os/env-base.f" s" ENV-BASE" each execute
   s" src/os/env-base.f" s" ENV-INPUT" each execute
   s" src/lib/zip-lifecycle-test.f" s" ZIP-TEST" each execute
   s" src/lib/zip-lifecycle-test.f" s" ZIP" each execute
   s" src/lib/sparql/emit-test.f" s" SPARQL" each execute
   s" src/lib/sparql/emit-test.f" s" SPARQL-EMIT-TEST" each execute
   s" src/lib/secret/azure-test.f" s" SECRET" each execute
   s" src/lib/secret/azure-test.f" s" SECRET-AZURE-TEST" each execute
   s" src/lib/secret-test.f" s" SECRET" each execute
   s" src/lib/secret-test.f" s" SECRET-E2E" each execute
   s" src/lib/process-test.f" s" OUTCOME" each execute
   s" src/lib/process-test.f" s" ENDING" each execute
   s" src/lib/process-reaper.f" s" PROCESS" each execute
   s" src/lib/process-env.f" s" PROC-ENV-TABLES" each execute
   s" src/lib/process-env.f" s" PROC-RAW" each execute
   s" src/lib/process-env-test.f" s" PET-GROW-BOTH" each execute
   s" src/lib/process-env-test.f" s" PET-MANY" each execute
   s" src/lib/process-argv.f" s" PROC-ARGV-TABLE" each execute
   s" src/lib/process-argv.f" s" PROC-RAW" each execute
   s" src/lib/pg-test.f" s" PG" each execute
   s" src/lib/pg-test.f" s" PG-TEST" each execute
   s" src/lib/pg-rows-test.f" s" PG" each execute
   s" src/lib/pg-rows-test.f" s" PG-TEST" each execute
   s" src/lib/pg-pool-test.f" s" PG" each execute
   s" src/lib/pg-pool-test.f" s" PG-POOL-TEST" each execute
   s" src/lib/net/web-session-test.f" s" WEB-SESSION" each execute
   s" src/lib/net/web-session-test.f" s" WEB-SESSION-TEST" each execute
   s" src/lib/net/oauth-link-test.f" s" WEB-SESSION" each execute
   s" src/lib/net/oauth-link-test.f" s" OAUTH-LINK-TEST" each execute
   s" src/lib/net/httpc-test.f" s" HTTPC" each execute
   s" src/lib/net/httpc-test.f" s" HTTPC-TEST" each execute
   s" src/lib/net/curl-test.f" s" CURL" each execute
   s" src/lib/net/curl-test.f" s" CURL-TEST" each execute
   s" src/lib/net/bearer-test.f" s" BEARER" each execute
   s" src/lib/net/bearer-test.f" s" BEARER-TEST" each execute
   s" src/lib/log-test.f" s" LOG" each execute
   s" src/lib/log-test.f" s" LOG-TEST" each execute
   s" src/lib/date-zone.f" s" DATE" each execute
   s" src/lib/crypto/evp-test.f" s" CRYPTO" each execute
   s" src/lib/crypto/evp-test.f" s" CRYPTO-TEST" each execute
   s" src/lib/aio-test.f" s" AIO" each execute
   s" src/lib/aio-test.f" s" AIO-TEST" each execute
   s" src/habu/t0-x64.f" s" COMP" each execute
   s" src/habu/t0-wasm.f" s" COMP" each execute
   s" src/habu/t0-place.f" s" COMP" each execute
   s" src/habu/t0-label.f" s" COMP" each execute
   s" src/habu/t0-arm64.f" s" COMP" each execute
   s" src/habu/rt.f" s" STACK-GUARD" each execute
   s" src/habu/rt.f" s" RT" each execute
   s" src/habu/link-kernel.f" s" LINKER" each execute
   s" src/habu/link-code.f" s" LINKER" each execute
   s" src/core/structure-make.f" s" TYPE-DECL" each execute
   s" src/core/structure-decl.f" s" TYPE-DECL" each execute
   s" src/core/render.f" s" CHECK" each execute
   s" src/core/generated-declaration-protection.f" s" TYPE-DECL" each execute
   s" src/core/enum-decl.f" s" TYPE-DECL" each execute
   s" src/core/decl-event.f" s" TYPE-DECL" each execute
   s" src/arch/x86-64/link.f" s" LINKER" each execute
   s" src/arch/wasm/link-site.f" s" LINKER" each execute
   s" src/arch/wasm/link-routines.f" s" LINKER" each execute
   s" src/arch/wasm/link-module.f" s" LINKER" each execute
   s" src/arch/wasm/link-kernel.f" s" LINKER" each execute
   s" src/arch/arm64/link.f" s" LINKER" each execute
   s" src/lib/allocator-test.f" s" ALLOC-TEST" each execute
   s" src/lib/allocator.f" s" ALLOC" each execute
   s" src/lib/argv-test.f" s" ARGV" each execute
   s" src/lib/byte-buffer.f" s" BUF" each execute
   s" src/lib/byte-edit.f" s" EDIT" each execute
   s" src/lib/c2-memory.f" s" C2-MEM" each execute
   s" src/lib/com-dispatch.f" s" COM" each execute
   s" src/lib/com-object.f" s" COM" each execute
   s" src/lib/com-typelib.f" s" COM" each execute
   s" src/lib/com-variant.f" s" COM" each execute
   s" src/lib/ffi-abi.f" s" FFI" each execute
   s" src/lib/ffi-callback-test.f" s" FFI-CB-TEST" each execute
   s" src/lib/ffi-callback-win-test.f" s" FFI-CB-WIN-TEST" each execute
   s" src/lib/ffi-callback.f" s" FFI-CB" each execute
   s" src/lib/float32-buffer-test.f" s" F32-BUF-TEST" each execute
   s" src/lib/float32-buffer.f" s" F32-BUF" each execute
   s" src/lib/float32-test.f" s" F32-TEST" each execute
   s" src/lib/float32.f" s" F32" each execute
   s" src/lib/fmath-basis-test.f" s" FBASIS-TEST" each execute
   s" src/lib/fmath-basis.f" s" FBASIS" each execute
   s" src/lib/fs-anchored.f" s" FS" each execute
   s" src/lib/fs-identity.f" s" FS" each execute
   s" src/lib/fs-mutate.f" s" FS" each execute
   s" src/lib/fs-rename-noreplace-test.f" s" FS-NOREPLACE-TEST" each execute
   s" src/lib/fs-test.f" s" FS-TEST-FIFO" each execute
   s" src/lib/genio-core.f" s" GENIO" each execute
   s" src/lib/hashmap.f" s" HM" each execute
   s" src/lib/heap-test.f" s" HEAP-ALLOC-TEST" each execute
   s" src/lib/json-read-test.f" s" JSON-TEST" each execute
   s" src/lib/json-write-test.f" s" JSON-TEST" each execute
   s" src/lib/map-core.f" s" MAP" each execute
   s" src/lib/map-test.f" s" MAP" each execute
   s" src/lib/memory-children.f" s" MEMT" each execute
   s" src/lib/memory.f" s" MEM" each execute
   s" src/lib/num-arithmetic-test.f" s" NUM-ARITH-TEST" each execute
   s" src/lib/num-arithmetic.f" s" NUM" each execute
   s" src/lib/num-types-test.f" s" NUM-TEST" each execute
   s" src/lib/num-types.f" s" NUM" each execute
   s" src/lib/pg-parameter.f" s" PG" each execute
   s" src/lib/pg-pool.f" s" PG" each execute
   s" src/lib/pg-rows.f" s" PG" each execute
   s" src/lib/process-chunks.f" s" PROC-CHUNKS" each execute
   s" src/lib/process-command-test.f" s" CMD-TEST" each execute
   s" src/lib/process-command.f" s" CMD" each execute
   s" src/lib/process-cpu-test.f" s" PROC-CPU-TEST" each execute
   s" src/lib/process-cpu.f" s" PROC-CPU" each execute
   s" src/lib/process-cwd.f" s" PROC-CWD" each execute
   s" src/lib/process-fork.f" s" PROC-FORK" each execute
   s" src/lib/process-pty-handle-test.f" s" PROCESS-PTY" each execute
   s" src/lib/process-pty-handle.f" s" PROCESS-PTY" each execute
   s" src/lib/process-pty-io.f" s" PROCESS-PTY" each execute
   s" src/lib/process-tree-fixture.f" s" PROC-TREE-FIXTURE" each execute
   s" src/lib/process-tree-test.f" s" PROC-TREE-TEST" each execute
   s" src/lib/process-tree.f" s" PROC-TREE" each execute
   s" src/lib/property.f" s" PROP" each execute
   s" src/lib/signal-children.f" s" SIGNAL-TEST" each execute
   s" src/lib/source-lex-test.f" s" LINT-LEX-TEST" each execute
   s" src/lib/source-lex.f" s" LINT-LEX" each execute
   s" src/lib/span-test.f" s" SPANT" each execute
   s" src/lib/spawn.f" s" PROCESS" each execute
   s" src/lib/string-option.f" s" STR" each execute
   s" src/lib/string.f" s" STR" each execute
   s" src/lib/time-cpu.f" s" TIME" each execute
   s" src/lib/utf8-scalar.f" s" UTF8" each execute
   s" src/lib/uuid-random.f" s" UUID" each execute
   s" src/lib/vector-test.f" s" VECT-TYPED" each execute
   s" src/lib/vector.f" s" VEC" each execute
   s" src/lib/zip-boundary-fixture.f" s" ZIP-TEST" each execute
   s" src/lib/zip-count-fixture.f" s" ZIP-TEST" each execute
   s" src/lib/zip-framing-fixture.f" s" ZIP-TEST" each execute
   s" src/lib/zip-kind-fixture.f" s" ZIP-TEST" each execute
   s" src/lib/zip-name-fixture.f" s" ZIP-TEST" each execute
   s" src/lib/zip-offset-test.f" s" ZIP" each execute
   s" src/lib/zip-raw.f" s" ZIP" each execute
   s" src/lib/zip-split-fixture.f" s" ZIP-TEST" each execute
   s" src/lib/zip-stamp-fixture.f" s" ZIP-TEST" each execute
   s" src/lib/zip-state.f" s" ZIP" each execute
   s" src/lib/zip-test-fixture.f" s" ZIP-TEST" each execute
   s" src/lib/zip-types.f" s" ZIP" each execute
   s" tools/chain-run-build.f" s" CHAIN-RUN-CLI" each execute
   s" tools/check-all-errors-core.f" s" CHECK-ALL-ERRORS" each execute
   s" tools/check-core.f" s" LSP-CHECK" each execute
   s" tools/check-verify-child.f" s" CHECK-VERIFY-LOAD" each execute
   s" tools/check-verify-core.f" s" LSP-CHECK" each execute
   s" tools/code-dump-arm.f" s" DUMP-DECODE" each execute
   s" tools/code-dump-core.f" s" CODE-DUMP" each execute
   s" tools/code-dump-x64.f" s" DUMP-DECODE" each execute
   s" tools/code-owner-main.f" s" CODE-OWNER-CLI" each execute
   s" tools/com-bind-lib.f" s" COM-BIND" each execute
   s" tools/hb-build-lib.f" s" HB-BUILD-CLI" each execute
   s" tools/hb-build-report.f" s" HB-BUILD" each execute
   s" tools/hb-cli-contracts-test.f" s" CLI-CONTRACTS" each execute
   s" tools/hb-open-failure-test.f" s" HOF" each execute
   s" tools/image-size-lib.f" s" IMAGE-SIZE" each execute
   s" tools/imagedisasm.f" s" IMAGE-DISASM" each execute
   s" tools/imgdump.f" s" IMAGE-DUMP" each execute
   s" tools/lsp-core.f" s" LSP" each execute
   s" tools/lsp-source-index.f" s" SOURCE-INDEX" each execute
   s" tools/lsp-test-lib.f" s" LSP-TEST" each execute
   s" tools/lsp.f" s" LSP-ENTRY" each execute
   s" tools/perf-map-core.f" s" PERF-MAP" each execute
   s" tools/source-discovery-test.f" s" SD-TEST" each execute
   s" tools/source-discovery.f" s" DISCOVER" each execute
   s" tools/test-issuer.f" s" TEST-ISSUER-TOOL" each execute
   s" tools/tier0-profile.f" s" TIER0-PROF" each execute
   s" tools/xref-test-fixture.f" s" XRT" each execute
   s" tools/zed-run-lib.f" s" ZED" each execute
   s" tools/zed-run.f" s" ZED" each execute
   s" src/lib/sparql/emit-aggregate.f" s" SPARQL" each execute
   s" src/lib/sparql/emit-alias.f" s" SPARQL" each execute
   s" src/lib/sparql/emit-arms.f" s" SPARQL" each execute
   s" src/lib/sparql/emit-binding.f" s" SPARQL" each execute
   s" src/lib/sparql/emit-branch-aggregate.f" s" SPARQL" each execute
   s" src/lib/sparql/emit-candidate.f" s" SPARQL" each execute
   s" src/lib/sparql/emit-expression.f" s" SPARQL" each execute
   s" src/lib/sparql/emit-filter.f" s" SPARQL" each execute
   s" src/lib/sparql/emit-fold.f" s" SPARQL" each execute
   s" src/lib/sparql/emit-item.f" s" SPARQL" each execute
   s" src/lib/sparql/emit-narrow.f" s" SPARQL" each execute
   s" src/lib/sparql/emit-parameter.f" s" SPARQL" each execute
   s" src/lib/sparql/emit-plan.f" s" SPARQL" each execute
   s" src/lib/sparql/emit-prune.f" s" SPARQL" each execute
   s" src/lib/sparql/emit-reads.f" s" SPARQL" each execute
   s" src/lib/sparql/emit-table.f" s" SPARQL" each execute
   s" src/lib/sparql/emit-triple.f" s" SPARQL" each execute
   s" src/lib/sparql/emit-union.f" s" SPARQL" each execute
   s" src/lib/sparql/emit-walk.f" s" SPARQL" each execute
   s" src/lib/sparql/emit.f" s" SPARQL" each execute
   s" src/lib/sparql/expression.f" s" SPARQL" each execute
   s" src/lib/sparql/iri.f" s" SPARQL" each execute
   s" src/lib/sparql/lex.f" s" SPARQL" each execute
   s" src/lib/sparql/parse.f" s" SPARQL" each execute
   s" src/lib/sparql/pattern.f" s" SPARQL" each execute
   s" src/lib/sparql/region.f" s" SPARQL" each execute
   s" src/lib/sparql/results.f" s" SPARQL" each execute
   s" src/lib/sparql/segs.f" s" SPARQL" each execute
   s" src/lib/sparql/statement.f" s" SPARQL" each execute
   s" src/lib/sparql/store-test.f" s" SPARQL" each execute
   s" src/lib/sparql/store.f" s" SPARQL" each execute
   s" src/lib/sparql/syntax.f" s" SPARQL" each execute
   s" src/lib/sparql/terms.f" s" SPARQL" each execute
   s" src/lib/sparql/validate.f" s" SPARQL" each execute
   s" src/lib/sparql/write.f" s" SPARQL" each execute
   s" src/core/arena-alloc.f" s" ARENA-PAGES" each execute
   s" src/core/arena.f" s" ARENA-DECL" each execute
   s" src/core/call-window.f" s" CHECKER-CALLS" each execute
   s" src/core/check-hook.f" s" CHECK" each execute
   s" src/core/checker-owner-extension.f" s" CHECKER-OWNER-EXT" each execute
   s" src/core/engine-error.f" s" DEF-OCC" each execute
   s" src/core/generated-declaration-dictionary.f" s" GENERATED-DECL-DICTIONARY" each execute
   s" src/core/internal-mark.f" s" ENGINE-INTERNAL" each execute
   s" src/core/layout-buffer.f" s" LBUF" each execute
   s" src/core/operand-rows.f" s" CHECK" each execute
   s" src/core/path.f" s" PATH-ROOT" each execute
   s" src/core/prefix-boundary.f" s" CORE-PREFIX" each execute
   s" src/core/sumtype-front.f" s" TYPE-DECL" each execute
   s" src/core/sumtype.f" s" TYPE-DECL" each execute
   s" src/core/top-row.f" s" CHECK" each execute
   s" src/core/type-schema.f" s" SCHEMA-REG" each execute
   s" tools/unicode/case-generate.f" s" UNICODE-CASE-TOOL" each execute
   s" tools/unicode/class-generate.f" s" UNICODE-CLASS-TOOL" each execute
   s" tools/unicode/class-parse.f" s" UNICODE-CLASS-TOOL" each execute
   s" tools/unicode/compose-generate.f" s" UNICODE-COMPOSE-TOOL" each execute
   s" tools/unicode/decompose-generate.f" s" UNICODE-DECOMPOSE-TOOL" each execute
   s" tools/unicode/script-generate.f" s" UNICODE-SCRIPT-TOOL" each execute
   s" src/habu/boot-cells.f" s" BOOT" each execute
   s" src/habu/boot-x64.f" s" X64BOOT" each execute
   s" src/habu/crash-x64.f" s" X64CRASH" each execute
   s" src/habu/debug-watch.f" s" DEBUG" each execute
   s" src/habu/driver-io.f" s" DRIVER" each execute
   s" src/habu/intern-table.f" s" INTERN" each execute
   s" src/habu/kernel-format.f" s" KERNEL-OBJECT" each execute
   s" src/habu/kernel-x64.f" s" X64KERNEL" each execute
   s" src/habu/link-band.f" s" LINKER" each execute
   s" src/habu/link-copy.f" s" LINKER" each execute
   s" src/habu/link-data.f" s" LINKER" each execute
   s" src/habu/link-map.f" s" LINKER" each execute
   s" src/habu/main.f" s" COMMAND-LINE" each execute
   s" src/habu/primitive-registry.f" s" ENGINE-PRIMS" each execute
   s" src/habu/primitive-source.f" s" PRIM-SOURCE" each execute
   s" src/habu/prims.f" s" PRIM-SPEC" each execute
   s" src/habu/stepper.f" s" DEBUG" each execute
   s" src/habu/t0-emit.f" s" COMP" each execute
   s" src/habu/t0.f" s" COMP" each execute
   s" src/habu/verify-source.f" s" VERIFY" each execute
   s" src/lib/test/allocator-cases.f" s" ALLOC-TEST" each execute
   s" src/lib/test/counting-allocator.f" s" ALLOC-TEST" each execute
   s" src/lib/test/subject-report.f" s" SUBJECT" each execute
   s" src/lib/test/suite.f" s" TEST" each execute
   s" src/lib/test/xmodem-frame.f" s" TEST-XMODEM" each execute
   s" src/lib/unicode/script-data.f" s" UNICODE-SCRIPT" each execute
   s" src/lib/unicode/visible-data.f" s" UNICODE-VISIBLE" each execute
   s" src/lib/net/event-stream-test.f" s" SSE-TEST" each execute
   s" src/lib/net/event-stream.f" s" SSE" each execute
   s" src/lib/net/http-arena.f" s" HTTP" each execute
   s" src/lib/net/http-basic.f" s" HTTP" each execute
   s" src/lib/net/http-request.f" s" HTTP" each execute
   s" src/lib/net/http-response.f" s" HTTP" each execute
   s" src/lib/net/http-router.f" s" HTTP" each execute
   s" src/lib/net/http-static.f" s" HTTP" each execute
   s" src/lib/net/mcp-routes.f" s" MCP" each execute
   s" src/lib/net/test-bearer.f" s" BEARER" each execute
   s" src/lib/net/ws-frame.f" s" WS" each execute
   s" src/compiler/native/abi.f" s" NABI" each execute
   s" src/compiler/native/callback-stub.f" s" NCBSTUB" each execute
   s" src/compiler/native/definition.f" s" NDEFINITION" each execute
   s" src/compiler/native/dict.f" s" NDICT" each execute
   s" src/compiler/native/emission.f" s" NEMIT" each execute
   s" src/compiler/native/publish.f" s" NPUB" each execute
   s" src/compiler/native/shadow.f" s" NSHADOW" each execute
   s" src/arch/x86-64/asm.f" s" X64ASM" each execute
   s" src/arch/x86-64/boot.f" s" X64BOOT" each execute
   s" src/arch/x86-64/disasm.f" s" X64DIS" each execute
   s" src/arch/x86-64/fault.f" s" X64BOOT" each execute
   s" src/arch/x86-64/float.f" s" X64FLOAT" each execute
   s" src/arch/x86-64/icode.f" s" X64CODE" each execute
   s" src/arch/x86-64/kernel.f" s" X64KERNEL" each execute
   s" src/arch/x86-64/rt.f" s" X64RT" each execute
   s" src/lib/secret/azure.f" s" SECRET" each execute
   s" src/lib/secret/dir.f" s" SECRET" each execute
   s" src/lib/secret/linux.f" s" SECRET" each execute
   s" src/lib/secret/macos-test.f" s" SECRET-MACOS-E2E" each execute
   s" src/lib/secret/macos.f" s" SECRET" each execute
   s" src/lib/secret/windows-test.f" s" SECRET-WINDOWS-E2E" each execute
   s" src/lib/secret/windows.f" s" SECRET" each execute
   s" src/arch/arm64/asm.f" s" A64ASM" each execute
   s" src/arch/arm64/boot.f" s" A64BOOT" each execute
   s" src/arch/arm64/disasm.f" s" A64DIS" each execute
   s" src/arch/arm64/icode.f" s" A64ICODE" each execute
   s" src/arch/arm64/mnem.f" s" A64ICODE" each execute
   s" src/arch/wasm/code.f" s" WCODE" each execute
   s" src/arch/wasm/kernel-map.f" s" WKMAP" each execute
   s" src/arch/wasm/kernel-words.f" s" WKWORDS" each execute
   s" src/arch/wasm/leb.f" s" WLEB" each execute
   s" src/arch/wasm/link.f" s" WLINK" each execute
   s" src/arch/wasm/profile.f" s" WPROF" each execute
   s" src/compiler/binding.f" s" CBIND" each execute
   s" src/compiler/digest.f" s" CDIGEST" each execute
   s" src/compiler/fixed-body.f" s" COMP" each execute
   s" src/compiler/numeric-policy.f" s" CNUM" each execute
   s" src/compiler/target.f" s" CTARGET" each execute
   s" src/compiler/workspace.f" s" CWORK" each execute
   s" src/lib/xml/names.f" s" XML" each execute
   s" src/lib/xml/read.f" s" XML" each execute
   s" src/lib/xml/reject.f" s" XML" each execute
   s" src/lib/xml/scalar.f" s" XML" each execute
   s" src/lib/xml/source.f" s" XML" each execute
   s" src/lib/xml/state.f" s" XML" each execute
   s" src/lib/xml/write.f" s" XML" each execute
   s" src/os/linux-x86-64/boot.f" s" X64BOOT" each execute
   s" src/os/linux-x86-64/fault-frame.f" s" X64BOOT" each execute
   s" src/os/linux-x86-64/rows.f" s" X64KERNEL" each execute
   s" src/lib/json/copy.f" s" JSON" each execute
   s" src/lib/json/equal.f" s" JSON" each execute
   s" src/lib/json/pointer.f" s" JSON" each execute
   s" src/lib/json/read.f" s" JSON" each execute
   s" src/lib/json/value.f" s" JSON" each execute
   s" src/lib/json/write.f" s" JSON" each execute
   s" src/lib/browser/app-test.f" s" MCP-APP-TEST" each execute
   s" src/lib/browser/app.f" s" MCP-APP" each execute
   s" src/lib/odata/expand.f" s" ODATA" each execute
   s" src/lib/odata/filter.f" s" ODATA" each execute
   s" src/lib/odata/key.f" s" ODATA" each execute
   s" src/lib/odata/metadata.f" s" ODATA" each execute
   s" src/lib/odata/response.f" s" ODATA" each execute
   s" src/os/windows-x86-64/boot.f" s" X64BOOT" each execute
   s" src/os/windows-x86-64/fault-frame.f" s" X64BOOT" each execute
   s" src/os/windows-x86-64/rows.f" s" X64KERNEL" each execute
   s" src/arch/tic6x/asm.f" s" C6XASM" each execute
   s" src/arch/tic6x/eabi.f" s" C6XEABI" each execute
   s" src/arch/tic6x/facts.f" s" C6XFACTS" each execute
   s" src/arch/tic6x/sim.f" s" C6XSIM" each execute
   s" src/lib/encoding/data.f" s" ENCODING" each execute
   s" src/lib/encoding/fault.f" s" ENCODING" each execute
   s" src/lib/encoding/iso-2022-jp-test.f" s" ENCODING" each execute
   s" src/lib/encoding/iso-2022-jp.f" s" ENCODING" each execute
   s" tools/encoding/generate.f" s" ENCODING-TOOL" each execute
   s" src/lib/html/encoding.f" s" HTML" each execute
   s" src/lib/html/form.f" s" HTML" each execute
   s" src/lib/os-file/posix.f" s" OS-FILE" each execute
   s" src/lib/os-file/windows-test.f" s" OS-FILE-WINDOWS-E2E" each execute
   s" src/lib/os-file/windows.f" s" OS-FILE" each execute
   s" src/os/linux-aarch64/proc-control.f" s" ENGINE-EMIT" each execute
   s" src/os/linux-aarch64/proc-watch.f" s" ENGINE-EMIT" each execute
   s" src/os/linux-aarch64/sys.f" s" SYSCALL" each execute
   s" src/os/macos/sign2.f" s" MACHO" each execute
   s" src/os/macos-aarch64/proc-control.f" s" ENGINE-EMIT" each execute
   s" src/os/macos-aarch64/proc-watch.f" s" ENGINE-EMIT" each execute
   s" src/os/macos-aarch64/sys.f" s" SYSCALL" each execute
   s" src/compiler/target/model.f" s" RTARGET" each execute
   s" src/compiler/target/native-binding.f" s" RTARGET" each execute
   s" src/lib/aio/linux.f" s" AIO" each execute
   s" src/lib/aio/windows.f" s" AIO" each execute
   s" src/lib/date-zone/posix.f" s" DATE" each execute
   s" src/lib/date-zone/windows.f" s" DATE" each execute
   s" src/lib/os-process/posix.f" s" OS-PROCESS" each execute
   s" src/lib/os-process/windows.f" s" OS-PROCESS" each execute
   s" src/lib/os-socket/posix.f" s" OS-SOCKET" each execute
   s" src/lib/os-socket/windows.f" s" OS-SOCKET" each execute
   s" src/lib/os-task/posix.f" s" OS-TASK" each execute
   s" src/lib/os-task/windows.f" s" OS-TASK" each execute
   s" src/lib/type/deftype.f" s" VNOM" each execute
   s" src/os/linux/sign.f" s" ELF" each execute
   s" src/arch/arm32/asm.f" s" A32ASM" each execute
   s" src/lib/crypto/evp.f" s" CRYPTO" each execute
   s" src/lib/power/macos.f" s" POWER" each execute
   s" src/arch/arm64/kernel-object.f" s" KERNEL-OBJECT" each execute
   s" src/arch/x86-64/kernel-object.f" s" KERNEL-OBJECT" each execute
   s" src/core/arena-pages.f" s" ARENA-PAGES" each execute
   s" src/habu/debug.f" s" DEBUG" each execute
   s" src/habu/intern.f" s" INTERN" each execute
   s" src/habu/linker.f" s" LINKER" each execute
   s" src/lib/aio.f" s" AIO" each execute
   s" src/lib/arena-test.f" s" ARENA-TEST" each execute
   s" src/lib/argv.f" s" ARGV" each execute
   s" src/lib/com.f" s" COM" each execute
   s" src/lib/date.f" s" DATE" each execute
   s" src/lib/encoding.f" s" ENCODING" each execute
   s" src/lib/fs.f" s" FS" each execute
   s" src/lib/html.f" s" HTML" each execute
   s" src/lib/json.f" s" JSON" each execute
   s" src/lib/log.f" s" LOG" each execute
   s" src/lib/map.f" s" MAP" each execute
   s" src/lib/net/bearer.f" s" BEARER" each execute
   s" src/lib/net/httpc.f" s" HTTPC" each execute
   s" src/lib/net/http.f" s" HTTP" each execute
   s" src/lib/net/mcp.f" s" MCP" each execute
   s" src/lib/net/web-session.f" s" WEB-SESSION" each execute
   s" src/lib/net/ws.f" s" WS" each execute
   s" src/lib/odata.f" s" ODATA" each execute
   s" src/lib/pg.f" s" PG" each execute
   s" src/lib/power.f" s" POWER" each execute
   s" src/lib/secret.f" s" SECRET" each execute
   s" src/lib/signal-test.f" s" SIGNAL-TEST" each execute
   s" src/lib/sparql.f" s" SPARQL" each execute
   s" src/lib/sparql-test.f" s" SPARQL-TEST" each execute
   s" src/lib/test/subject.f" s" SUBJECT" each execute
   s" src/lib/time.f" s" TIME" each execute
   s" src/lib/unicode/script.f" s" UNICODE-SCRIPT" each execute
   s" src/lib/unicode/visible.f" s" UNICODE-VISIBLE" each execute
   s" src/lib/uuid.f" s" UUID" each execute
   s" src/lib/xml.f" s" XML" each execute
   s" src/lib/zip.f" s" ZIP" each execute
   s" src/lib/zip-test.f" s" ZIP-TEST" each execute
   s" src/os/linux/elf.f" s" ELF" each execute
   s" src/os/macos/macho.f" s" MACHO" each execute
   s" test/arena.f" s" ARENA-FIX" each execute
   s" test/arena.f" s" ARENA-CAP" each execute
   s" test/arena.f" s" ARENA-TEST" each execute
   s" test/build-items-definers.f" s" BITEM" each execute
   s" test/build-items.f" s" BITEM-PKG" each execute
   s" test/build-items.f" s" BITEM-OWN" each execute
   s" test/build-items.f" s" BITEM" each execute
   s" test/build-items.f" s" BITEM-BUILD" each execute
   s" test/build-items.f" s" BITEM-LONG-TYPE" each execute
   s" test/build-items.f" s" BITEM-LONG-STORAGE" each execute
   s" test/c2-field-loan-other.f" s" C2-FIELD-LOAN-REJECTIONS" each execute
   s" test/c2-field-loan-rejections.f" s" C2-FIELD-LOAN-REJECTIONS" each execute
   s" test/c2-init-program.f" s" C2IPCAP" each execute
   s" test/c2-init-program.f" s" C2-INIT-PROGRAM" each execute
   s" test/c2-init-schema.f" s" C2-INIT-SCHEMA" each execute
   s" test/c2-init-schema-types.f" s" C2-INIT-SCHEMA" each execute
   s" test/c2-memory-native-boundary.f" s" C2-MEMORY-SHADOW" each execute
   s" test/c2-memory-native-boundary.f" s" C2-MEMORY-ALIAS" each execute
   s" test/c2-memory-native-boundary.f" s" C2-MEMORY-NATIVE-BOUNDARY" each execute
   s" test/c2-mut-records.f" s" MREC" each execute
   s" test/c2-mut-records-types.f" s" MREC" each execute
   s" test/c2-owner-producer-rejections.f" s" C2-OWNER-PRODUCER-REJECTIONS" each execute
   s" test/c2-owner-producer-throws.f" s" C2-OWNER-PRODUCER-REJECTIONS" each execute
   s" test/cast-negative-suite.f" s" CN" each execute
   s" test/cast-negative-suite.f" s" CAST-NEG" each execute
   s" test/cast-negative-suite.f" s" CN-RUN" each execute
   s" test/cast-negative-suite.f" s" CN-ATOM" each execute
   s" test/cast-negative-suite.f" s" CN-AGAIN" each execute
   s" test/cast-negative-suite.f" s" CN-WIDTH" each execute
   s" test/cast-negative-suite.f" s" CN-STORED" each execute
   s" test/cast-negative-suite.f" s" CN-LIN" each execute
   s" test/cast-negative-suite.f" s" CAST-FOREIGN" each execute
   s" test/cast-negative-suite.f" s" CN-HIR" each execute
   s" test/cast-negative-suite.f" s" CN-FO" each execute
   s" test/cast-negative-suite.f" s" CN-FQ" each execute
   s" test/cast-negative-suite.f" s" CN-EN" each execute
   s" test/cast-negative-suite.f" s" CN-EZ" each execute
   s" test/cast-negative-suite.f" s" CN-OQ" each execute
   s" test/cast-negative-suite.f" s" CN-OH" each execute
   s" test/cast-negative-suite.f" s" CN-ENG" each execute
   s" test/cast-negative-suite.f" s" CN-MINT" each execute
   s" test/cast-negative-suite.f" s" CN-VIEW" each execute
   s" test/cast-negative-suite.f" s" CN-SPOOF-A" each execute
   s" test/cast-negative-suite.f" s" CN-VIS-PRI" each execute
   s" test/cast-negative-suite.f" s" CN-VIS-FOREIGN" each execute
   s" test/cast-negative-suite.f" s" CN-VIS-PUB" each execute
   s" test/cast-negative-suite.f" s" CN-EXP-SRC-PKG" each execute
   s" test/cast-negative-suite.f" s" CN-EXP-A" each execute
   s" test/cast-negative-suite.f" s" CN-CAST-TEST" each execute
   s" test/cast-negative-suite.f" s" CN-VRF-LIVE" each execute
   s" test/cast-negative-suite.f" s" CN-CHILD" each execute
   s" test/cast-negative-suite.f" s" CN-STR" each execute
   s" test/catch-stale-suite.f" s" CS-SHADOW" each execute
   s" test/catch-stale-suite.f" s" CATCH-STALE-TEST" each execute
   s" test/catch-success-image-consumer.f" s" CATCH-IMAGE" each execute
   s" test/catch-success-image-subject.f" s" CATCH-IMAGE" each execute
   s" test/catch-success-override.f" s" CATCH-IMAGE" each execute
   s" test/certify-does-definer.f" s" CDD-RESP" each execute
   s" test/certify-does-definer.f" s" CDD-RESX" each execute
   s" test/certify-does-definer.f" s" CDD-WP" each execute
   s" test/certify-does-definer.f" s" CDD-GEN" each execute
   s" test/certify-does-definer.f" s" CDD-GQ4" each execute
   s" test/certify-does-definer.f" s" CDD-QQ" each execute
   s" test/certify-does-definer.f" s" CERTIFY-DOES-DEFINER" each execute
   s" test/checker-completion.f" s" QALD" each execute
   s" test/checker-completion.f" s" NAVL" each execute
   s" test/checker-completion-part.f" s" CMQB" each execute
   s" test/checker-completion-part.f" s" CMQA" each execute
   s" test/checker-dead-path-suite.f" s" DEADPATH-FIX" each execute
   s" test/checker-dead-path-suite.f" s" DEADPATH-SHADOW" each execute
   s" test/checker-dead-path-suite.f" s" DEADPATH-OWN" each execute
   s" test/checker-soundness-suite.f" s" CHECKER-SOUNDNESS" each execute
   s" test/checker-soundness-words.f" s" CHECKER-SOUNDNESS" each execute
   s" test/checker-soundness-words.f" s" CSLN" each execute
   s" test/checker-verify-pkg-scope.f" s" CVPS" each execute
   s" test/checker-verify-pkg-scope.f" s" CVPS-FIRST" each execute
   s" test/checker-verify-pkg-scope.f" s" CVPS-SECOND-PACKAGE-WITH-A-MUCH-LONGER-NAME" each execute
   s" test/checker-verify-pkg-scope.f" s" CVPS-HOST" each execute
   s" test/checker-verify-pkg-scope.f" s" CVPS-NPA" each execute
   s" test/checker-verify-pkg-scope.f" s" CVPS-NPB" each execute
   s" test/checker-verify-pkg-scope.f" s" CVPS-NEST" each execute
   s" test/checker-verify-pkg-scope.f" s" CVPS-SCOPE" each execute
   s" test/code-dump-x64.f" s" CODE-DUMP-X64-TEST" each execute
   s" test/code-dump-x64.f" s" CODE-DUMP-X64-ALIAS" each execute
   s" test/compiler/checker-model-cases.f" s" CHECKER-MODEL-CASES" each execute
   s" test/compiler/checker-model-manifest.f" s" CHECKER-MODEL-MANIFEST-TEST" each execute
   s" test/compiler/checker-model-manifest.f" s" CHECKER-MODEL-CASES" each execute
   s" test/compiler/native-lexical-recovery.f" s" NATIVE-LEXICAL-FIXTURE" each execute
   s" test/compiler/native-lexical-recovery.f" s" NATIVE-LEXICAL-RECOVERY" each execute
   s" test/compiler/native-plusloop.f" s" NPL-FIXTURE" each execute
   s" test/compiler/native-plusloop.f" s" NPL-TEST" each execute
   s" test/compiler/native-vocab.f" s" NVOCAB-FIXTURE" each execute
   s" test/compiler/native-vocab.f" s" NVOCAB-TEST" each execute
   s" test/compiler/native-wide-mem.f" s" NWM" each execute
   s" test/compiler/native-wide-mem.f" s" NWM-SHADOW" each execute
   s" test/compiler/native-word-binding.f" s" NATIVE-BOUND-PUBLIC" each execute
   s" test/compiler/native-word-binding.f" s" NATIVE-BOUND-PRIVATE" each execute
   s" test/compiler/native-word-binding.f" s" NATIVE-BOUND-XOR" each execute
   s" test/compiler/native-word-binding.f" s" NATIVE-BOUND-MIN" each execute
   s" test/compiler/native-word-binding.f" s" NATIVE-WORD-BINDING-TEST" each execute
   s" test/compiler/shadow-kinds-fixture.f" s" KINDS-FIXTURE" each execute
   s" test/compiler/shadow-kinds-fixture.f" s" KINDS-LINEAR" each execute
   s" test/compiler/stored-type-param.f" s" RC-CAST" each execute
   s" test/compiler/stored-type-param.f" s" STORED-OB" each execute
   s" test/compiler/stored-type-param.f" s" STORED" each execute
   s" test/compiler/workspace.f" s" CWKW" each execute
   s" test/compiler/workspace.f" s" CWKC" each execute
   s" test/compiler/workspace.f" s" CWKT" each execute
   s" test/compiler/workspace-fill.f" s" CWKT" each execute
   s" test/deftype-dup-bad.f" s" CAMERA" each execute
   s" test/deftype-suite.f" s" CAMERA" each execute
   s" test/deftype-suite.f" s" FRAME" each execute
   s" test/deftype-suite.f" s" CTORPKG" each execute
   s" test/deftype-suite.f" s" LONGPKG" each execute
   s" test/deftype-suite.f" s" DTQP" each execute
   s" test/engine-stack-debugger.f" s" STACK-LIFECYCLE-TEST" each execute
   s" test/engine-stack-lifecycle.f" s" STACK-LIFECYCLE-TEST" each execute
   s" test/engine-stack-lifecycle-lib.f" s" STACK-LIFECYCLE-TEST" each execute
   s" test/engine-stack-wide.f" s" STACK-LIFECYCLE-TEST" each execute
   s" test/engine-suite.f" s" ENGINE-SUITE" each execute
   s" test/engine-suite.f" s" ES-PRES" each execute
   s" test/engine-suite.f" s" ES-RESO" each execute
   s" test/engine-suite.f" s" ES-RES-REJECT" each execute
   s" test/engine-suite.f" s" TQ" each execute
   s" test/engine-suite.f" s" ES-QL" each execute
   s" test/engine-suite.f" s" ES-OWN" each execute
   s" test/engine-suite.f" s" ES-AMB-A" each execute
   s" test/engine-suite.f" s" ES-AMB-B" each execute
   s" test/engine-suite.f" s" ES-PATH" each execute
   s" test/engine-suite.f" s" ES-SWL" each execute
   s" test/engine-suite.f" s" ES-SWL-NS" each execute
   s" test/engine-suite.f" s" ES-ALIGN-TEST" each execute
   s" test/entry-rec.f" s" ENTRY-REC-SOURCE" each execute
   s" test/entry-rec.f" s" ENTRY-REC-TEST" each execute
   s" test/enum-decl-suite.f" s" other-enum-name-test" each execute
   s" test/enum-decl-suite.f" s" enum-name-test" each execute
   s" test/enum-decl-suite.f" s" enum-ctor-test" each execute
   s" test/enum-decl-suite.f" s" enum-tag-test" each execute
   s" test/enum-decl-suite.f" s" enum-tag-other" each execute
   s" test/enum-decl-suite.f" s" ENUM-ROLLCOLL" each execute
   s" test/enum-decl-suite.f" s" ENUM-ROLLP" each execute
   s" test/enum-decl-suite.f" s" enum-reason-test" each execute
   s" test/enum-decl-suite.f" s" enum-check-test" each execute
   s" test/enum-decl-suite.f" s" enum-control-test" each execute
   s" test/enum-decl-suite.f" s" enum-long-test" each execute
   s" test/enum-decl-suite.f" s" EDLIN" each execute
   s" test/ffi-callback-child.f" s" FFI-CB-TEST" each execute
   s" test/ffi-callback-fixture.f" s" FFI-CB-TEST" each execute
   s" test/fixtures/error/tail.f" s" ERROR-TAIL-A" each execute
   s" test/fixtures/error/tail.f" s" ERROR-TAIL-B" each execute
   s" test/fixtures/file-cut/words.f" s" FILECUT-INNER" each execute
   s" test/fixtures/file-cut/words.f" s" FILECUT" each execute
   s" test/fixtures/file-objects/export-main.f" s" FILE-OBJECTS-EXP-SOURCE" each execute
   s" test/fixtures/file-objects/export-main.f" s" FILE-OBJECTS-EXP" each execute
   s" test/fixtures/file-objects/kept-zip.f" s" ZIP-TEST" each execute
   s" test/fixtures/file-objects/kept-zip.f" s" FILE-OBJECTS-KEPT-ZIP" each execute
   s" test/fixtures/file-objects/seal-first.f" s" FILE-OBJECTS-SEAL-OTHER" each execute
   s" test/fixtures/file-objects/seal-first.f" s" FILE-OBJECTS-SEAL" each execute
   s" test/fixtures/locate/alpha.f" s" LCF-ALPHA" each execute
   s" test/fixtures/locate/alpha.f" s" LCF-BETA" each execute
   s" test/fixtures/memory-profile/derived-files.f" s" MEMORY-PROFILE-DERIVED-A" each execute
   s" test/fixtures/memory-profile/derived-files.f" s" MEMORY-PROFILE-DERIVED-B" each execute
   s" test/fixtures/memory-profile/derived-files.f" s" MEMORY-PROFILE-DERIVED-C" each execute
   s" test/fixtures/memory-profile/derived-files.f" s" MEMORY-PROFILE-DERIVED-D" each execute
   s" test/fixtures/memory-profile/derived-files.f" s" MEMORY-PROFILE-DERIVED-E" each execute
   s" test/fixtures/memory-profile/derived-files.f" s" MEMORY-PROFILE-DERIVED-F" each execute
   s" test/fixtures/memory-profile/derived-files.f" s" MEMORY-PROFILE-DERIVED-G" each execute
   s" test/fixtures/memory-profile/derived-files.f" s" MEMORY-PROFILE-DERIVED-H" each execute
   s" test/fixtures/memory-profile/derived-files.f" s" MEMORY-PROFILE-DERIVED-I" each execute
   s" test/fixtures/memory-profile/derived-files.f" s" MEMORY-PROFILE-DERIVED-J" each execute
   s" test/fixtures/memory-profile/derived-files.f" s" MEMORY-PROFILE-DERIVED-K" each execute
   s" test/fixtures/memory-profile/derived-files.f" s" MEMORY-PROFILE-DERIVED-L" each execute
   s" test/fixtures/memory-profile/derived-files.f" s" MEMORY-PROFILE-DERIVED-M" each execute
   s" test/fixtures/memory-profile/derived-files.f" s" MEMORY-PROFILE-DERIVED-N" each execute
   s" test/fixtures/memory-profile/derived-files.f" s" MEMORY-PROFILE-DERIVED-O" each execute
   s" test/fixtures/memory-profile/derived-files.f" s" MEMORY-PROFILE-DERIVED-P" each execute
   s" test/fixtures/memory-profile/files.f" s" MEMORY-PROFILE-FILES-A" each execute
   s" test/fixtures/memory-profile/files.f" s" MEMORY-PROFILE-FILES-B" each execute
   s" test/fixtures/memory-profile/files.f" s" MEMORY-PROFILE-FILES-C" each execute
   s" test/fixtures/memory-profile/files.f" s" MEMORY-PROFILE-FILES-D" each execute
   s" test/fixtures/memory-profile/files.f" s" MEMORY-PROFILE-FILES-E" each execute
   s" test/fixtures/memory-profile/files.f" s" MEMORY-PROFILE-FILES-F" each execute
   s" test/fixtures/memory-profile/files.f" s" MEMORY-PROFILE-FILES-G" each execute
   s" test/fixtures/memory-profile/files.f" s" MEMORY-PROFILE-FILES-H" each execute
   s" test/fixtures/memory-profile/files.f" s" MEMORY-PROFILE-FILES-I" each execute
   s" test/fixtures/memory-profile/files.f" s" MEMORY-PROFILE-FILES-J" each execute
   s" test/fixtures/memory-profile/files.f" s" MEMORY-PROFILE-FILES-K" each execute
   s" test/fixtures/memory-profile/files.f" s" MEMORY-PROFILE-FILES-L" each execute
   s" test/fixtures/memory-profile/files.f" s" MEMORY-PROFILE-FILES-M" each execute
   s" test/fixtures/memory-profile/files.f" s" MEMORY-PROFILE-FILES-N" each execute
   s" test/fixtures/memory-profile/files.f" s" MEMORY-PROFILE-FILES-O" each execute
   s" test/fixtures/memory-profile/files.f" s" MEMORY-PROFILE-FILES-P" each execute
   s" test/fixtures/require-check/fault-private.f" s" RQC-PL" each execute
   s" test/fixtures/require-check/fault-private.f" s" RQC-CALLER" each execute
   s" test/fixtures/require-check/using-over.f" s" RQC-OVER" each execute
   s" test/fixtures/require-check/using-over-name.f" s" RQC-OVER" each execute
   s" test/gate-stdlib-cases.f" s" STDLIB-GATE" each execute
   s" test/gate-stdlib-lib.f" s" STDLIB-GATE" each execute
   s" test/heap.f" s" HEAP-CAPTURE" each execute
   s" test/heap.f" s" HEAP-TEST" each execute
   s" test/layout-buffer.f" s" LBFW" each execute
   s" test/layout-buffer.f" s" LBFC" each execute
   s" test/layout-valid-active-bad.f" s" LAYOUT-VALID-GUARD" each execute
   s" test/layout-valid-guard-base.f" s" LAYOUT-VALID-GUARD" each execute
   s" test/layout-valid-root-bad.f" s" LAYOUT-VALID-GUARD" each execute
   s" test/linear-suite.f" s" LIN-OWN" each execute
   s" test/linear-suite.f" s" LIN-OTHER" each execute
   s" test/linear-suite.f" s" LIN-RUN" each execute
   s" test/linear-suite.f" s" LIN-VRF" each execute
   s" test/linear-suite.f" s" LIN-CHILD" each execute
   s" test/linear-suite.f" s" LIN-FILES" each execute
   s" test/local-spelling-suite.f" s" LSP-INCIDENT" each execute
   s" test/local-spelling-suite.f" s" LSP-SHADOW" each execute
   s" test/local-spelling-suite.f" s" LSP-SPELLED" each execute
   s" test/local-spelling-suite.f" s" LSP-CHILD" each execute
   s" test/local-spelling-suite.f" s" LSP-CASES" each execute
   s" test/native-multi-error-recovery.f" s" NATIVE-MULTI-RECOVERY" each execute
   s" test/native-multi-error-recovery.f" s" NATIVE-RECOVERY-QUAL" each execute
   s" test/native-multi-error-recovery.f" s" NATIVE-RECOVERY-OTHER" each execute
   s" test/ndict-binding.f" s" NDB-LEFT" each execute
   s" test/ndict-binding.f" s" NDB-RIGHT" each execute
   s" test/ndict-binding.f" s" NDB-IMMEDIATE" each execute
   s" test/ndict-binding.f" s" NDICT-BINDING-TEST" each execute
   s" test/policy/allow-bound.f" s" PBIG" each execute
   s" test/policy/allow-bound.f" s" PFAR" each execute
   s" test/policy/allow-task-package.f" s" PTMAIN" each execute
   s" test/policy/allow-task-package.f" s" PTASK" each execute
   s" test/policy/allow-task-package.f" s" PTKW" each execute
   s" test/policy/defname-endloc.f" s" MINE" each execute
   s" test/policy/own-keyword.f" s" MINE" each execute
   s" test/policy/own-p2-keyword.f" s" MINE" each execute
   s" test/policy/scoped/src/a.f" s" UA" each execute
   s" test/postpone-define.f" s" POSTPONE-DEFINER" each execute
   s" test/postpone-define.f" s" POSTPONE-USER" each execute
   s" test/postpone-define.f" s" POSTPONE-AT" each execute
   s" test/postpone-effect.f" s" POSTPONE-KEEP" each execute
   s" test/postpone-effect.f" s" POSTPONE-CELL" each execute
   s" test/postpone-effect.f" s" POSTPONE-EFFECT" each execute
   s" test/postpone-effect.f" s" POSTPONE-STORE" each execute
   s" test/prof-index.f" s" PROF-INDEX-FIXTURE" each execute
   s" test/prof-index.f" s" PROF-INDEX-TEST" each execute
   s" test/program-diagnostic-export.f" s" XPS" each execute
   s" test/program-diagnostic-export.f" s" XPD" each execute
   s" test/rejection-tasks.f" s" REJECTION-TASKS-TEST" each execute
   s" test/rejection-tasks-race.f" s" REJECTION-TASKS-TEST" each execute
   s" test/signature-nesting.f" s" SIGNATURE-NESTING" each execute
   s" test/signature-nesting.f" s" UNSEEN-NAMES" each execute
   s" test/sparql/server.f" s" SPARQL-TEST" each execute
   s" test/stack-guard.f" s" STACK-LIFECYCLE-TEST" each execute
   s" test/structure-decl-suite.f" s" SDSHARE" each execute
   s" test/structure-decl-suite.f" s" SDPTR" each execute
   s" test/structure-decl-suite.f" s" SDPRIVTEST" each execute
   s" test/structure-decl-suite.f" s" SDPRIVOTHER" each execute
   s" test/structure-decl-suite.f" s" SDPRIVSUM" each execute
   s" test/structure-decl-suite.f" s" SDPARTFAM" each execute
   s" test/structure-decl-suite.f" s" SDPARTEQ" each execute
   s" test/structure-decl-suite.f" s" SDPARTSEAL" each execute
   s" test/structure-decl-suite.f" s" SDRESA" each execute
   s" test/structure-decl-suite.f" s" SDRESB" each execute
   s" test/structure-decl-suite.f" s" SDRESC" each execute
   s" test/structure-decl-suite.f" s" SDRESH-PT" each execute
   s" test/structure-decl-suite.f" s" SDRESH" each execute
   s" test/structure-decl-suite.f" s" SDRESJ" each execute
   s" test/structure-decl-suite.f" s" SDRESI" each execute
   s" test/structure-decl-suite.f" s" SDRESG" each execute
   s" test/structure-decl-suite.f" s" SDRESE" each execute
   s" test/structure-decl-suite.f" s" SDRESF" each execute
   s" test/structure-decl-suite.f" s" SDRESD" each execute
   s" test/structure-decl-suite.f" s" SDRESZ" each execute
   s" test/structure-decl-suite.f" s" SDPRIVROLL" each execute
   s" test/structure-decl-suite.f" s" SDPARENT" each execute
   s" test/structure-decl-suite.f" s" SDVEC" each execute
   s" test/structure-decl-suite.f" s" SDSTARP" each execute
   s" test/structure-decl-suite.f" s" SDSTARQ" each execute
   s" test/structure-decl-suite.f" s" SDSELF" each execute
   s" test/structure-decl-suite.f" s" struct-check-test" each execute
   s" test/structure-decl-suite.f" s" SDLIN" each execute
   s" test/structure-decl-suite.f" s" SDAPRIV" each execute
   s" test/structure-decl-suite.f" s" SDAOTHER" each execute
   s" test/structure-decl-suite.f" s" SDAPRIVDRV" each execute
   s" test/structure-decl-suite.f" s" SDACAPM" each execute
   s" test/structure-decl-suite.f" s" SDACAPR" each execute
   s" test/structure-decl-suite.f" s" SDACAPP" each execute
   s" test/structure-decl-suite.f" s" SDACAPS" each execute
   s" test/structure-decl-suite.f" s" SDOPQ" each execute
   s" test/structure-decl-suite.f" s" SDOPQPRIV" each execute
   s" test/structure-decl-suite.f" s" SDOPQREJ" each execute
   s" test/structure-decl-suite.f" s" SDOPQOTHER" each execute
   s" test/structure-decl-suite.f" s" SDBPA" each execute
   s" test/structure-decl-suite.f" s" SDBIG" each execute
   s" test/structure-decl-suite.f" s" SDCHAIN" each execute
   s" test/structure-mutual.f" s" SMUTUAL-LIN" each execute
   s" test/structure-mutual.f" s" SMUTUAL" each execute
   s" test/top-row-storage-test.f" s" TS-NT" each execute
   s" test/top-row-storage-test.f" s" TOP-ROW-STORAGE-TEST" each execute
   s" test/type-ctor-suite.f" s" zpub" each execute
   s" test/type-ctor-suite.f" s" evx" each execute
   s" test/type-ctor-suite.f" s" verylongpackagename" each execute
   s" test/type-ctor-suite.f" s" zp8" each execute
   s" test/type-ctor-suite.f" s" cnpub" each execute
   s" test/type-ctor-suite.f" s" zppk" each execute
   s" test/type-ctor-suite.f" s" zpsec" each execute
   s" test/type-ctor-suite.f" s" XPAD-ASYM" each execute
   s" test/type-ctor-suite.f" s" XPGLIN" each execute
   s" test/type-ctor-suite.f" s" XPAD-TAGLESS" each execute
   s" test/type-ctor-suite.f" s" NESTED-WIDTH-RT" each execute
   s" test/type-decl-suite.f" s" LOCAL-BIND-CAP-TEST" each execute
   s" test/type-decl-suite.f" s" TDSTORE" each execute
   s" test/type-decl-suite.f" s" tdpa" each execute
   s" test/type-decl-suite.f" s" tdpb" each execute
   s" test/type-decl-suite.f" s" tdqown" each execute
   s" test/type-decl-suite.f" s" tdpt-s" each execute
   s" test/type-decl-suite.f" s" tdpt" each execute
   s" test/type-decl-suite.f" s" tdpr" each execute
   s" test/type-decl-suite.f" s" TDPM" each execute
   s" test/type-decl-suite.f" s" OTHER" each execute
   s" test/type-decl-suite.f" s" tvshad" each execute
   s" test/type-decl-suite.f" s" tvorder" each execute
   s" test/type-decl-suite.f" s" tdgaddr" each execute
   s" test/type-decl-suite.f" s" tvordera" each execute
   s" test/type-decl-suite.f" s" tvorderb" each execute
   s" test/type-decl-suite.f" s" LONG-DECL-TEST" each execute
   s" test/type-decl-suite.f" s" tpol" each execute
   s" test/type-decl-suite.f" s" tdrp" each execute
   s" test/type-decl-suite.f" s" tdqp" each execute
   s" test/type-decl-suite.f" s" tdqc" each execute
   s" test/type-decl-suite.f" s" tdqs" each execute
   s" test/type-decl-suite.f" s" tdpq" each execute
   s" test/type-decl-suite.f" s" TDCP" each execute
   s" test/type-decl-suite.f" s" tdsbo" each execute
   s" test/type-decl-suite.f" s" WIDE-DERIVE-TEST" each execute
   s" test/type-decl-suite.f" s" tdbw" each execute
   s" test/type-decl-suite.f" s" tdbc" each execute
   s" test/type-decl-suite.f" s" tdbx" each execute
   s" test/type-decl-suite.f" s" tdby" each execute
   s" test/type-decl-suite.f" s" tdlrpk" each execute
   s" test/type-decl-suite.f" s" TDLRPKU" each execute
   s" test/type-decl-suite.f" s" tdlrjp" each execute
   s" test/type-decl-suite.f" s" TDWRAP-CAST" each execute
   s" test/type-linear-rec.f" s" TLIN" each execute
   s" test/type-linear-suite.f" s" TLIN" each execute
   s" test/type-match-suite.f" s" TMLIN" each execute
   s" test/type-match-suite.f" s" mscp" each execute
   s" test/type-match-suite.f" s" mpub" each execute
   s" test/type-match-suite.f" s" MAMB-A" each execute
   s" test/type-match-suite.f" s" MAMB-B" each execute
   s" test/underdepth-gate.f" s" UDG-EXEC" each execute
   s" test/underdepth-gate.f" s" UDG-MINIMUM" each execute
   s" test/underdepth-gate.f" s" UDG-PARITY" each execute
   s" test/using-test.f" s" UA" each execute
   s" test/using-test.f" s" UB" each execute
   s" test/using-test.f" s" UC" each execute
   s" test/using-test.f" s" UP" each execute
   s" test/using-test.f" s" UMM" each execute
   s" test/using-test.f" s" USG" each execute
   s" test/using-test.f" s" USING-TEST" each execute
   s" test/using-test.f" s" USH" each execute
   s" test/using-test.f" s" USP" each execute
   s" test/using-test.f" s" UTA" each execute
   s" test/using-test.f" s" UTB" each execute
   s" test/using-test.f" s" UTP" each execute
   s" test/using-test.f" s" UTD" each execute
   s" test/using-test.f" s" UQK" each execute
   s" test/using-test.f" s" URS" each execute
   s" test/using-test.f" s" URA" each execute
   s" test/using-test.f" s" URB" each execute
   s" test/using-test.f" s" URN" each execute
   s" test/using-test.f" s" UNA" each execute
   s" test/using-test.f" s" UNB" each execute
   s" test/wasm/kernel.f" s" WKERNEL-TEST" each execute
   s" test/wasm/kernel-reals.f" s" WKERNEL-TEST" each execute
   s" test/x86-64-boot-harness.f" s" X64HARNESS" each execute
   s" test/x86-64-emit.f" s" X64-EMIT-TEST" each execute
   s" test/x86-64-emit-rejections.f" s" X64-EMIT-TEST" each execute
   s" test/x86-64-peer-harness.f" s" X64HARNESS" each execute
   s" test/zip-killed-source.f" s" ZIP-TEST" each execute
   s" test/zip-temp-consumer.f" s" ZIP-TEST" each execute
   s" tools/lsp-check.f" s" LSP-CHECK" each execute
   s" src/lib/browser/event.f" s" BROWSER-EVENT" each execute
   s" src/lib/browser/host-test.f" s" BROWSER-HOST-TEST" each execute
   s" src/lib/browser/host.f" s" BROWSER-HOST" each execute
   s" src/lib/html/form-test.f" s" HTML-FORM-TEST" each execute
   s" src/lib/os-file/not-empty.f" s" OS-FILE-NOT-EMPTY" each execute
   s" src/lib/scrape/address-test.f" s" SCRAPE-ADDRESS-TEST" each execute
   s" src/lib/scrape/address.f" s" SCRAPE-ADDRESS" each execute
   s" src/lib/scrape/mark-test.f" s" SCRAPE-MARK-TEST" each execute
   s" src/lib/scrape/mark.f" s" SCRAPE-MARK" each execute
   s" src/lib/scrape/run-test.f" s" SCRAPE-RUN-TEST" each execute
   s" src/lib/scrape/run.f" s" SCRAPE-RUN" each execute
   s" src/lib/scrape/url-test.f" s" SCRAPE-URL-TEST" each execute
   s" src/lib/scrape/url.f" s" SCRAPE-URL" each execute
   s" src/lib/secret/dir-test.f" s" SECRET-DIR-TEST" each execute
   s" src/lib/secret/linux-test.f" s" SECRET-LINUX-TEST" each execute
   s" src/lib/sparql/results-test.f" s" SPARQL-RESULTS-TEST" each execute
   s" src/lib/sparql/runtime-test.f" s" SPARQL-RUNTIME-TEST" each execute
   s" src/lib/test/eval.f" s" TEST-EVAL" each execute
   s" src/lib/test/fifo.f" s" TEST-FIFO" each execute
   s" src/lib/test/socket.f" s" TEST-SOCKET" each execute
   s" src/lib/test/stop-child.f" s" TEST-STOP-CHILD" each execute
   s" src/lib/test/wait.f" s" TEST-WAIT" each execute
   s" src/lib/unicode/case-data.f" s" UNICODE-CASE-DATA" each execute
   s" src/lib/unicode/class-data.f" s" UNICODE-CLASS-DATA" each execute
   s" src/lib/unicode/class.f" s" UNICODE-CLASS" each execute
   s" src/lib/unicode/collate-data.f" s" UNICODE-COLLATE-DATA" each execute
   s" src/lib/unicode/compose-data.f" s" UNICODE-COMPOSE-DATA" each execute
   s" src/lib/unicode/decompose-data.f" s" UNICODE-DECOMPOSE-DATA" each execute
   s" src/lib/unicode/decompose.f" s" UNICODE-DECOMPOSE" each execute
   s" src/lib/unicode/line-break-test.f" s" UNICODE-LINE-BREAK-TEST" each execute
   s" src/lib/unicode/line-break.f" s" UNICODE-LINE-BREAK" each execute
   s" src/lib/unicode/simple-fold-data.f" s" UNICODE-SIMPLE-FOLD-DATA" each execute
   s" src/lib/unicode/table.f" s" UNICODE-TABLE" each execute
   s" tools/encoding/verify.f" s" ENCODING-VERIFY" each execute
   s" tools/unicode/case-verify.f" s" UNICODE-CASE-VERIFY" each execute
   s" tools/unicode/class-verify.f" s" UNICODE-CLASS-VERIFY" each execute
   s" tools/unicode/collate-generate-main.f" s" UNICODE-COLLATE-GENERATE-MAIN" each execute
   s" tools/unicode/collate-generate.f" s" UNICODE-COLLATE-GENERATE" each execute
   s" tools/unicode/collate-verify-main.f" s" UNICODE-COLLATE-VERIFY-MAIN" each execute
   s" tools/unicode/compose-verify.f" s" UNICODE-COMPOSE-VERIFY" each execute
   s" tools/unicode/decompose-verify.f" s" UNICODE-DECOMPOSE-VERIFY" each execute
   s" tools/unicode/script-verify.f" s" UNICODE-SCRIPT-VERIFY" each execute
   ;

\ Per-target files that open one package, each with the target check that
\ selects it: the condition before the `[if]` whose true branch requires or
\ includes the file, or that condition and `0=` for its `[else]` branch.
\ Each `require` or `include` of the file stands under its check, or in a file
\ declared here under the same check, and no literal of its path goes to a
\ loader; a file PICKED holds is selected by an `if` instead. The checks of
\ two files that open one package exclude each other: one is the other and
\ `0=`, or both are distinct members of one family EXCLUSIVE? names.
: ALTERNATIVES ( [ str str -- ] -- ) {: each :}
   s" src/lib/os-file/posix.f" s" HB-TARGET-WINDOWS? 0=" each execute
   s" src/lib/os-file/windows.f" s" HB-TARGET-WINDOWS?" each execute
   s" src/lib/os-process/posix.f" s" HB-TARGET-WINDOWS? 0=" each execute
   s" src/lib/os-process/windows.f" s" HB-TARGET-WINDOWS?" each execute
   s" src/lib/os-socket/posix.f" s" HB-TARGET-WINDOWS? 0=" each execute
   s" src/lib/os-socket/windows.f" s" HB-TARGET-WINDOWS?" each execute
   s" src/lib/os-task/posix.f" s" HB-TARGET-WINDOWS? 0=" each execute
   s" src/lib/os-task/windows.f" s" HB-TARGET-WINDOWS?" each execute
   s" tools/code-dump-arm.f" s" HB-TARGET-ARM64?" each execute
   s" tools/code-dump-x64.f" s" HB-TARGET-X86-64?" each execute
   s" src/os/linux-aarch64/sys.f" s" HB-TARGET-LINUX?" each execute
   s" src/os/macos-aarch64/sys.f" s" HB-TARGET-MACOS?" each execute
   s" src/os/linux-aarch64/proc-control.f" s" HB-TARGET-LINUX?" each execute
   s" src/os/macos-aarch64/proc-control.f" s" HB-TARGET-MACOS?" each execute
   s" src/os/linux-aarch64/proc-watch.f" s" HB-TARGET-LINUX?" each execute
   s" src/os/macos-aarch64/proc-watch.f" s" HB-TARGET-MACOS?" each execute
   s" src/arch/arm64/kernel-object.f" s" CTARGET-ARCH:X86-64 ARCH? 0=" each execute
   s" src/arch/x86-64/kernel-object.f" s" CTARGET-ARCH:X86-64 ARCH?" each execute
   ;

\ Alternatives the build picks while it runs, by the target it builds, which no
\ `[if]` can select: each with the file that names its path under the
\ ALTERNATIVES check, the condition before an `if`, or that and `0=` for its
\ `else`. No other file loads it: no `require` or `include` of it, and no
\ literal of its path that `required`, `included`, `REQUIRE-FILE` or
\ `INCLUDE-FILE` takes.
: PICKED ( [ str str -- ] -- ) {: each :}
   s" src/arch/arm64/kernel-object.f" s" tools/hb-build-core.f" each execute
   s" src/arch/x86-64/kernel-object.f" s" tools/hb-build-core.f" each execute
   ;

\ Test fixtures that open a package another file opens, on purpose, each with
\ the rule it tests. A fixture may open several packages.
: FIXTURES ( [ str str -- ] -- ) {: each :}
   s" test/fixtures/file-objects/squat-main.f"
      s" reopening a sealed engine package is E-SEALED-PACKAGE (test/file-objects.f)" each execute
   s" test/fixtures/file-cut/calls.f"
      s" a later file's first use reads reopened words' facts (test/file-cut-test.f)" each execute
   s" test/fixtures/file-objects/reopen.f"
      s" a reopening file mints wordlists out of record order (test/file-objects.f)" each execute
   s" test/fixtures/file-objects/hidden-def.f"
      s" a checked but unlinked reopen keeps its private name (test/file-objects.f)" each execute
   s" test/fixtures/file-objects/hidden-spell.f"
      s" a checked but unlinked reopen keeps its private name (test/file-objects.f)" each execute
   s" test/fixtures/file-objects/retired-undefine.f"
      s" a checked but unlinked reopen retires a package name (test/file-objects.f)" each execute
   s" test/fixtures/file-objects/sealed-seal.f"
      s" a checked but unlinked reopen seals its package (test/file-objects.f)" each execute
   s" test/fixtures/file-objects/seal-second.f"
      s" another file's sealed package rejects a definition (test/file-objects.f)" each execute
   s" test/fixtures/load-rollback-types/good.f"
      s" a caught failed load drops types; retry reopens (test/load-rollback-types.f)" each execute
   s" test/policy/reopen.f"
      s" reopening a pre-seal admitted package is E-POLICY (src/lib/vocabulary-test.f)" each execute
   s" test/policy/reopen-foreign.f"
      s" reopening a pre-seal foreign package is E-POLICY (src/lib/vocabulary-test.f)" each execute
   s" test/reopen-binding.f"
      s" a file that reopens a package binds its bare tails to the package's words" each execute
   s" test/reopen-binding-late.f"
      s" a reopen's tail keeps earlier bare uses on the engine (test/reopen-binding.f)" each execute
   s" test/fixtures/require-check/type-con-pkg.f"
      s" a package family is built inside its reopened package (test/require-check.f)" each execute
   s" test/fixtures/require-check/type-good.f"
      s" a reopen names its type fixtures with type.f required (test/require-check.f)" each execute
   ;

create JJ PATH-CAP allot   variable JJ-U
TYPED-VARIABLE OUT str               \ the tracked files, one path a line
TYPED-VARIABLE WANT str              \ the path or package name a search looks for
TYPED-VARIABLE FOUND str             \ the second field of WANT's line, once HIT
TYPED-VARIABLE AT str                \ the tracked path a dot search found
variable HIT
TYPED-VARIABLE TEXT ^VEC:vector<u8>  \ the file being read
TYPED-VARIABLE MSG ^VEC:vector<u8>   \ a failure's text
TYPED-VARIABLE COND ^VEC:vector<u8>  \ a guard's condition, its words one space apart
TYPED-VARIABLE PATHS ^VEC:vector<str>   \ the tracked .f files
TYPED-VARIABLE FROM ^VEC:vector<n>   \ each file's first name in the NAME- vectors
TYPED-VARIABLE NAMES# ^VEC:vector<n> \ how many top-level packages each file opens, -1 unread
TYPED-VARIABLE POOL ^VEC:vector<u8>  \ the names' bytes, end to end
TYPED-VARIABLE NAME-AT ^VEC:vector<n>   \ a name's offset in POOL
TYPED-VARIABLE NAME-LEN ^VEC:vector<n>  \ a name's length
TYPED-VARIABLE NAME-FILE ^VEC:vector<n> \ the file that opens it
TYPED-VARIABLE PART-FROM ^VEC:vector<n> \ each file's first part in the PART- vectors
TYPED-VARIABLE PARTS# ^VEC:vector<n> \ how many parts each file opens
TYPED-VARIABLE PART-AT ^VEC:vector<n>   \ a part's name's offset in POOL
TYPED-VARIABLE PART-LEN ^VEC:vector<n>  \ its length
TYPED-VARIABLE GUARDS ^VEC:vector<n> \ the open `[if]`s: first condition token,
                                     \ `[if]` token, 1 in the true branch
TYPED-VARIABLE SEEN ^VEC:vector<u8>  \ each picked path its picker names under its
                                     \ check, a line each
TYPED-VARIABLE CUR str               \ the file being read
variable DEPTH                       \ how many packages it has open
variable THIS                        \ the file a verdict is on

: +$ ( str -- ) MSG @ VEC:APPEND ;

\ Appends the text in upper case, as a package name is written.
: UPPER+ ( str -- ) {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ STR:ASCII-UPPER  MSG @ VEC:PUSH c!
   loop ;

: LINE+ ( n -- ) FMT:INT$ +$ ;

: FAIL ( -- )
   MSG @ VEC:BYTES T-ASSERT-DETAIL  MSG @ 0 VEC:RESIZE ;

: SAME-LINE ( str str -- ) {: p:str d:str :}
   p WANT @ STR:= if d FOUND !  true HIT ! then ;

\ LISTED holds the path; FOUND is its dot.
: LISTED? ( str -- bool )
   WANT !  false HIT !  [: SAME-LINE ;] LISTED  HIT @ ;

\ ALTERNATIVES declares the path; FOUND is its check.
: ALTERNATIVE? ( str -- bool )
   WANT !  false HIT !  [: SAME-LINE ;] ALTERNATIVES  HIT @ ;

\ PICKED holds the path; FOUND is the file that picks it.
: PICKED? ( str -- bool )
   WANT !  false HIT !  [: SAME-LINE ;] PICKED  HIT @ ;

\ FIXTURES declares the path; FOUND is the rule it tests.
: FIXTURE? ( str -- bool )
   WANT !  false HIT !  [: SAME-LINE ;] FIXTURES  HIT @ ;

\ ---- each file's top-level packages ------------------------------------------

: PATH@ ( n -- str ) PATHS @ swap VEC:AT @ ;
: COUNT@ ( n -- n ) NAMES# @ swap VEC:AT @ ;
: FROM@ ( n -- n ) FROM @ swap VEC:AT @ ;
: FILE@ ( n -- n ) NAME-FILE @ swap VEC:AT @ ;
: PART-FROM@ ( n -- n ) PART-FROM @ swap VEC:AT @ ;
: PARTS#@ ( n -- n ) PARTS# @ swap VEC:AT @ ;

\ Name r, as the file that opens it spells it.
: NAME$ ( n -- str ) {: r:n :}
   POOL @ VEC:BYTES STR:DATA  NAME-AT @ r VEC:AT @ +
   NAME-LEN @ r VEC:AT @  >str ;

\ Part r's name, as the file that opens it spells it.
: PART$ ( n -- str ) {: r:n :}
   POOL @ VEC:BYTES STR:DATA  PART-AT @ r VEC:AT @ +
   PART-LEN @ r VEC:AT @  >str ;

\ The file with the path, -1 when none is tracked.
: FILE-OF ( str -- n ) {: p:str :}
   PATHS @ VEC:COUNT 0 ?do
      i PATH@ p STR:= if i unloop exit then
   loop -1 ;

\ The name opens a top-level package of the file being read; a name it opened
\ before is the same package.
: NAME+ ( str -- ) {: s:str :}
   NAME-AT @ VEC:COUNT  PATHS @ VEC:COUNT 1- FROM@ ?do
      i NAME$ s STR:=CI if unloop exit then
   loop
   POOL @ VEC:COUNT NAME-AT @ VEC:PUSH !
   s STR:LEN NAME-LEN @ VEC:PUSH !
   PATHS @ VEC:COUNT 1- NAME-FILE @ VEC:PUSH !
   s POOL @ VEC:APPEND ;

\ The name opens a part of the file's top-level package; a part opened before
\ is the same part.
: PART+ ( str -- ) {: s:str :}
   PART-AT @ VEC:COUNT  PATHS @ VEC:COUNT 1- PART-FROM@ ?do
      i PART$ s STR:=CI if unloop exit then
   loop
   POOL @ VEC:COUNT PART-AT @ VEC:PUSH !
   s STR:LEN PART-LEN @ VEC:PUSH !
   s POOL @ VEC:APPEND ;

\ Token k is the word, as the reader runs it.
: WORD? ( n str -- bool ) {: k:n w:str :}
   k LINT-LEX:KIND@ LINT-LEX:WORD <> if false exit then
   k LINT-LEX:OPERAND? if false exit then
   k LINT-LEX:TOKEN w STR:=CI ;

\ `package` reads the next token as its name, as the reader does; outside the
\ file's open packages it opens a top-level one, inside them a part.
: OPEN ( n -- ) {: k:n :}
   k LINT-LEX:OPERAND
   k 1+ LINT-LEX:COUNT >= if exit then
   DEPTH @ 0= if k 1+ LINT-LEX:TOKEN NAME+ then
   DEPTH @ 1 = if k 1+ LINT-LEX:TOKEN PART+ then
   DEPTH @ 1+ DEPTH ! ;

\ ---- the target checks a require stands under -------------------------------

: BRACKET? ( n -- bool ) {: k:n :}
   k s" [if]" WORD?  k s" [else]" WORD? or  k s" [then]" WORD? or
   k s" if" WORD? or  k s" else" WORD? or  k s" then" WORD? or ;

\ The first token of the condition of the `[if]` or `if` at k: the words
\ before it on its line, after any `[if]`, `[else]`, `[then]`, `if`, `else` or
\ `then` there.
: COND-START ( n -- n ) {: k:n :}
   k begin
      dup 0 > if
         dup 1- LINT-LEX:LINE@ k LINT-LEX:LINE@ =
         over 1- LINT-LEX:KIND@ LINT-LEX:WORD = and
         over 1- BRACKET? 0= and
      else false then
   while 1- repeat ;

\ A guard is 4 cells: its condition's first token, its `[if]` or `if` token, 1
\ in the true branch and 0 in the other, and its kind, LOAD-TIME for `[if]`
\ or RUN-TIME for `if`.
0 constant LOAD-TIME
1 constant RUN-TIME

: GUARD+ ( n n -- ) {: k:n kind:n :}
   k COND-START GUARDS @ VEC:PUSH !
   k GUARDS @ VEC:PUSH !
   1 GUARDS @ VEC:PUSH !
   kind GUARDS @ VEC:PUSH ! ;

\ The innermost guard is of the kind.
: TOP? ( n -- bool ) {: kind:n :}
   GUARDS @ VEC:COUNT 4 < if false exit then
   GUARDS @ GUARDS @ VEC:COUNT 1- VEC:AT @ kind = ;

: GUARD-ELSE ( n -- )
   TOP? 0= if exit then
   0 GUARDS @ GUARDS @ VEC:COUNT 2 - VEC:AT ! ;

: GUARD- ( n -- )
   TOP? 0= if exit then
   GUARDS @ GUARDS @ VEC:COUNT 4 - VEC:RESIZE-N ;

\ Guard g's condition, its words one space apart, and ` 0=` in its other
\ branch.
: COND$ ( n -- str ) {: g:n :}
   COND @ 0 VEC:RESIZE
   GUARDS @ g 4 * 1+ VEC:AT @  GUARDS @ g 4 * VEC:AT @ ?do
      COND @ VEC:COUNT 0 > if s"  " COND @ VEC:APPEND then
      i LINT-LEX:TOKEN COND @ VEC:APPEND
   loop
   GUARDS @ g 4 * 2 + VEC:AT @ 0= if s"  0=" COND @ VEC:APPEND then
   COND @ VEC:BYTES ;

\ Some open guard of the kind holds the token under the check.
: GUARDED? ( str n -- bool ) {: c:str kind:n :}
   GUARDS @ VEC:COUNT 4 / 0 ?do
      GUARDS @ i 4 * 3 + VEC:AT @ kind = if
         i COND$ c STR:=CI if true unloop exit then
      then
   loop false ;

: AT-LINE+ ( n -- ) {: k:n :}
   CUR @ +$ s" :" +$ k LINT-LEX:LINE@ LINE+ ;

\ `require` or `include` at k: a declared alternative stands under its check,
\ or in a file declared under the same check; one the build picks while it
\ runs stands nowhere.
: SITE ( n -- ) {: k:n :}
   k LINT-LEX:OPERAND
   k 1+ LINT-LEX:COUNT >= if exit then
   k 1+ LINT-LEX:TOKEN {: q:str :}
   q PICKED? if
      k AT-LINE+ s"  loads " +$ q +$ s" , which " +$ FOUND @ +$
      s"  picks while the build runs, by its target: only that pick loads it" +$ FAIL exit
   then
   q ALTERNATIVE? 0= if exit then
   FOUND @ {: c:str :}
   c LOAD-TIME GUARDED? if exit then
   CUR @ ALTERNATIVE? if FOUND @ c STR:=CI if exit then then
   k AT-LINE+
   s"  loads " +$ q +$ s"  outside its target check " +$ c +$
   s" : ALTERNATIVES declares it for that check alone, so load it under `" +$ c +$
   s"  [if]`" +$ FAIL ;

\ Token k is a word that loads the file the literal before it names.
: LOADER? ( n -- bool ) {: k:n :}
   k LINT-LEX:COUNT >= if false exit then
   k s" required" WORD?  k s" included" WORD? or
   k s" REQUIRE-FILE" WORD? or  k s" INCLUDE-FILE" WORD? or ;

\ A string literal at k that names a declared file: a picked file's picker
\ names it under its check, at run time; no other literal of a declared path
\ goes to a loader, since only `require` and `include` show their target check.
: NAMED ( n -- ) {: k:n :}
   k LINT-LEX:CONTENT {: q:str :}
   q PICKED? {: picked:bool :}
   FOUND @ {: by:str :}
   q ALTERNATIVE? 0= picked 0= and if exit then
   FOUND @ {: c:str :}
   picked CUR @ by STR:= and if
      c RUN-TIME GUARDED? if
         q SEEN @ VEC:APPEND  s\" \n" SEEN @ VEC:APPEND exit
      then
      k AT-LINE+ s"  names " +$ q +$ s"  outside `" +$ c +$
      s" `: the build picks it while it runs, by its target" +$ FAIL exit
   then
   k 1+ LOADER? 0= if exit then
   k AT-LINE+ s"  loads " +$ q +$
   s"  by its path: a declared file loads by `require` or `include`" +$
   s"  under its check, or by its picker alone" +$ FAIL ;

: STEP ( n -- ) {: k:n :}
   k LINT-LEX:KIND@ LINT-LEX:WORD <> if exit then
   k LINT-LEX:OPERAND? if exit then
   k LINT-LEX:LITERAL? if k NAMED exit then
   \ FIELD reads the next token as the field's name: tools/com-bind-lib.f's
   \ `FIELD package str` opens no package.
   k s" FIELD" WORD? if k LINT-LEX:OPERAND exit then
   k s" package" WORD? if k OPEN exit then
   k s" ;package" WORD? if DEPTH @ 1- 0 max DEPTH ! exit then
   k s" [if]" WORD? if k LOAD-TIME GUARD+ exit then
   k s" [else]" WORD? if LOAD-TIME GUARD-ELSE exit then
   k s" [then]" WORD? if LOAD-TIME GUARD- exit then
   k s" if" WORD? if k RUN-TIME GUARD+ exit then
   k s" else" WORD? if RUN-TIME GUARD-ELSE exit then
   k s" then" WORD? if RUN-TIME GUARD- exit then
   k s" require" WORD?  k s" include" WORD? or if k SITE then ;

: WALK ( -- )
   0 DEPTH !  GUARDS @ 0 VEC:RESIZE
   0 begin dup LINT-LEX:COUNT < while
      dup STEP
      1+
   repeat drop ;

: SCANNED ( -- n )
   LINT-LEX:ERROR? if
      CUR @ +$ s"  is no Habu source the lexer reads: it stops at line " +$
      LINT-LEX:ERROR-LINE@ LINE+ FAIL
      -1 exit
   then
   WALK
   NAME-AT @ VEC:COUNT  PATHS @ VEC:COUNT 1- FROM@  - ;

\ Reads the file and records its top-level packages; a failure here is its
\ lexing or a load outside its target check.
: SCAN ( str -- ) {: p:str :}
   p STR:LEN 0= if exit then
   p s" .f" STR:ENDS-WITH? 0= if exit then
   p PATHS @ VEC:PUSH !
   NAME-AT @ VEC:COUNT FROM @ VEC:PUSH !
   PART-AT @ VEC:COUNT PART-FROM @ VEC:PUSH !
   p CUR !  p T-LABEL
   TEXT @ 0 VEC:RESIZE
   p TEXT @ FS:READ-FILE+ 0= if
      p +$ s"  is tracked but cannot be read" +$ FAIL
      -1 NAMES# @ VEC:PUSH !  0 PARTS# @ VEC:PUSH ! exit
   then
   TEXT @ VEC:BYTES LINT-LEX:SOURCE
   [: SCANNED NAMES# @ VEC:PUSH !
      PART-AT @ VEC:COUNT  PATHS @ VEC:COUNT 1- PART-FROM@ -  PARTS# @ VEC:PUSH ! ;]
   [: LINT-LEX:RELEASE ;] finally ;

\ ---- each file's verdict -----------------------------------------------------

\ The byte index after the path's last `/`, 0 when it has none.
: DIR-END ( str -- n ) {: p:str :}
   p STR:LEN
   begin dup 0 > if p STR:DATA over 1- + c@ 47 <> else false then while 1- repeat ;

\ The file's name without its directory and its `.f`: the package it defines.
: STEM ( str -- str ) {: p:str :}
   p DIR-END {: a:n :}
   p STR:DATA a +  p STR:LEN a - 2 -  >str ;

\ The directory holding the file: src/lib/scrape/url.f gives scrape.
: PARENT ( str -- str ) {: p:str :}
   p DIR-END 1- 0 max {: e:n :}
   e begin dup 0 > if p STR:DATA over 1- + c@ 47 <> else false then while 1- repeat {: a:n :}
   p STR:DATA a +  e a -  >str ;

\ Under src/ or tools/, where a file is one module.
: NAMED-TREE? ( str -- bool ) {: p:str :}
   p s" src/" STR:STARTS-WITH?  p s" tools/" STR:STARTS-WITH? or ;

\ File f, under src/ or tools/, sits in a directory named after the package it
\ reopens and opens one part, named after the file: app/core.f opens APP and
\ its part CORE.
: PART-FILE? ( n -- bool ) {: f:n :}
   f PATH@ NAMED-TREE? 0= if false exit then
   f COUNT@ 1 <> if false exit then
   f PARTS#@ 1 <> if false exit then
   f FROM@ NAME$ f PATH@ PARENT STR:=CI 0= if false exit then
   f PART-FROM@ PART$ f PATH@ STEM STR:=CI ;

\ File f keeps the rule: under src/ and tools/ it is one module, opening one
\ top-level package named after the file or being a part file; under test/
\ it opens at most one top-level package, so a file that opens none splits
\ nothing.
: ONE? ( n -- bool ) {: f:n :}
   f PATH@ NAMED-TREE? 0= if f COUNT@ 2 < exit then
   f COUNT@ 1 <> if false exit then
   f FROM@ NAME$ f PATH@ STEM STR:=CI if true exit then
   f PART-FILE? ;

\ Check d is check c and ` 0=`.
: NEGATES? ( str str -- bool ) {: c:str d:str :}
   d STR:LEN  c STR:LEN 3 +  <> if false exit then
   d s"  0=" STR:ENDS-WITH? 0= if false exit then
   d STR:DATA c STR:LEN >str  c STR:=CI ;

\ The check names an operating system; no build targets two.
: OS-CHECK? ( str -- bool ) {: c:str :}
   c s" HB-TARGET-LINUX?" STR:=CI  c s" HB-TARGET-MACOS?" STR:=CI or
   c s" HB-TARGET-WINDOWS?" STR:=CI or ;

\ The check names arm64 or x86-64; no build targets both.
: ARCH-CHECK? ( str -- bool ) {: c:str :}
   c s" HB-TARGET-ARM64?" STR:=CI  c s" HB-TARGET-X86-64?" STR:=CI or ;

\ No target meets checks c and d together: one is the other and ` 0=`, or they
\ are distinct members of one family, the operating systems or the
\ architectures.
: EXCLUSIVE? ( str str -- bool ) {: c:str d:str :}
   c d STR:=CI if false exit then
   c d NEGATES?  d c NEGATES? or if true exit then
   c OS-CHECK? d OS-CHECK? and if true exit then
   c ARCH-CHECK? d ARCH-CHECK? and ;

\ Files f and g may open one package: both are alternatives under checks that
\ exclude each other, or one is a fixture.
: DECLARED? ( n n -- bool ) {: f:n g:n :}
   f PATH@ FIXTURE? if true exit then
   g PATH@ FIXTURE? if true exit then
   f PATH@ ALTERNATIVE? 0= if false exit then
   FOUND @ {: c:str :}
   g PATH@ ALTERNATIVE? 0= if false exit then
   c FOUND @ EXCLUSIVE? ;

\ Files f and g are files of one package by its directory: one is a part file
\ of it, and the other is no part file of the same part.
: PARTED? ( n n -- bool ) {: f:n g:n :}
   f PART-FILE? 0=  g PART-FILE? 0=  and if false exit then
   f PART-FILE? 0=  g PART-FILE? 0=  or if true exit then
   f PATH@ STEM g PATH@ STEM STR:=CI 0= ;

\ Another file that opens file f's one package, undeclared; -1 when none.
: CLASH ( n -- n ) {: f:n :}
   f COUNT@ 1 <> if -1 exit then
   f FROM@ NAME$ {: s:str :}
   NAME-AT @ VEC:COUNT 0 ?do
      i FILE@ f <> if
         i NAME$ s STR:=CI if
            f i FILE@ DECLARED? 0=  f i FILE@ PARTED? 0=  and if
               i FILE@ unloop exit
            then
         then
      then
   loop -1 ;

: FOUND+ ( n -- ) {: f:n :}
   f COUNT@ {: n:n :}
   f FROM@ {: a:n :}
   n 0= if s" opens no package" +$ exit then
   n 1 = if s" opens package " else s" opens packages " then +$
   n 0 ?do
      i 0 > if s" , " +$ then
      a i + NAME$ +$
   loop ;

: BROKEN ( n -- ) {: f:n :}
   f PATH@ {: p:str :}
   p +$ s"  " +$ f FOUND+
   p NAMED-TREE? if
      s" ; a file under src/ or tools/ is one module (docs/forth.md `Packages`):" +$
      s"  it opens one package " +$ p STEM UPPER+
      s" , or reopens " +$ p PARENT UPPER+ s"  and opens its part " +$ p STEM UPPER+
      s" : split it, one module a file, or rename its package" +$
   else
      s" ; a file under test/ opens at most one top-level package: split it, one package a file" +$
   then FAIL ;

: SHARED ( n n -- ) {: f:n g:n :}
   f PATH@ +$ s"  opens package " +$ f FROM@ NAME$ +$
   s" , which " +$ g PATH@ +$
   s"  opens too; one file opens a package unless the other files reopen it as" +$
   s"  parts in its directory, ALTERNATIVES declares them under checks that" +$
   s"  exclude each other, or FIXTURES declares one:" +$
   s"  rename one, or declare them" +$
   FAIL ;

: STILL-LISTED ( str str -- ) {: p:str d:str :}
   p +$ s"  keeps the rule, yet LISTED holds it for dot " +$ d +$
   s" : delete its line and its RECORDS lines" +$ FAIL ;

: RECORDED ( str str -- ) {: p:str s:str :}
   p THIS @ PATH@ STR:= 0= if exit then
   s WANT @ STR:=CI if true HIT ! then ;

\ RECORDS holds the package name for file THIS.
: RECORDED? ( str -- bool )
   WANT !  false HIT !  [: RECORDED ;] RECORDS  HIT @ ;

\ File THIS opens the package name.
: OPENS? ( str -- bool ) {: s:str :}
   THIS @ COUNT@ 0 ?do
      THIS @ FROM@ i + NAME$ s STR:=CI if true unloop exit then
   loop false ;

: GONE ( str str -- ) {: p:str s:str :}
   p THIS @ PATH@ STR:= 0= if exit then
   s OPENS? if exit then
   p +$ s"  no longer opens package " +$ s +$
   s" , which RECORDS holds for it: delete that line" +$ FAIL ;

\ Listed file f opens the packages RECORDS holds for it, no more and no fewer.
: AS-LISTED ( n -- ) {: f:n :}
   f THIS !
   f COUNT@ 0 ?do
      f FROM@ i + NAME$ RECORDED? 0= if
         f PATH@ +$ s"  opens package " +$ f FROM@ i + NAME$ +$
         s" , which RECORDS does not hold for it: a listed file opens no package" +$
         s"  beyond its RECORDS lines, so open it in a file of its own" +$ FAIL
      then
   loop
   [: GONE ;] RECORDS ;

: VERDICT ( n -- ) {: f:n :}
   f PATH@ {: p:str :}
   p T-LABEL  T-NEXT
   f COUNT@ 0< if exit then
   p FIXTURE? if exit then
   f ONE? {: one:bool :}
   p LISTED? if
      FOUND @ {: d:str :}
      one if f CLASH 0< if p d STILL-LISTED exit then then
      f AS-LISTED exit
   then
   one 0= if f BROKEN exit then
   f CLASH {: g:n :}
   g 0< 0= if f g SHARED then ;

\ ---- the lists ---------------------------------------------------------------

: DOT-PATH ( str -- ) {: p:str :}
   p WANT @ STR:ENDS-WITH? if p AT !  true HIT ! then ;

\ The dot's file is tracked and its status is open; AT is its path once HIT.
: DOT-OPEN? ( str -- bool ) {: d:str :}
   COND @ 0 VEC:RESIZE
   s" /" COND @ VEC:APPEND  d COND @ VEC:APPEND  s" .md" COND @ VEC:APPEND
   COND @ VEC:BYTES WANT !  false HIT !
   OUT @ 10 [: DOT-PATH ;] STR:EACH-SPLIT
   HIT @ 0= if false exit then
   TEXT @ 0 VEC:RESIZE
   AT @ TEXT @ FS:READ-FILE+ 0= if false exit then
   TEXT @ VEC:BYTES s\" \nstatus: open\n" STR:CONTAINS? ;

: LISTED-LINE ( str str -- ) {: p:str d:str :}
   p T-LABEL  T-NEXT
   p FILE-OF 0< if
      p +$ s"  is in LISTED, for dot " +$ d +$
      s" , but is no tracked file under src/, tools/ or test/: delete its line" +$ FAIL exit
   then
   d DOT-OPEN? 0= if
      p +$ s"  is in LISTED for " +$ d +$
      s" , which is no open dot: name the open dot that carries its migration" +$ FAIL
   then ;

: RECORDS-LINE ( str str -- ) {: p:str s:str :}
   p T-LABEL  T-NEXT
   p LISTED? if exit then
   p +$ s"  is in RECORDS for package " +$ s +$
   s" , but LISTED does not hold it: delete its line" +$ FAIL ;

\ Its picker names the picked file under its check.
: PICKED-LINE ( str str -- ) {: p:str by:str :}
   p T-LABEL  T-NEXT
   COND @ 0 VEC:RESIZE
   s\" \n" COND @ VEC:APPEND  p COND @ VEC:APPEND  s\" \n" COND @ VEC:APPEND
   SEEN @ VEC:BYTES COND @ VEC:BYTES STR:CONTAINS? if exit then
   p ALTERNATIVE? 0= if
      p +$ s"  is in PICKED, but ALTERNATIVES holds no check for it: declare it there" +$ FAIL exit
   then
   p +$ s"  is in PICKED for " +$ by +$ s" , which names it under no `" +$ FOUND @ +$
   s"  if`: pick it there by the build's target, or delete its line" +$ FAIL ;

\ File f shares a top-level package with another file.
: SHARES? ( n -- bool ) {: f:n :}
   NAME-AT @ VEC:COUNT 0 ?do
      i FILE@ f = if
         NAME-AT @ VEC:COUNT 0 ?do
            i FILE@ j FILE@ <> if
               i NAME$ j NAME$ STR:=CI if true unloop unloop exit then
            then
         loop
      then
   loop false ;

\ Alternative file f opens one package, which another alternative opens under
\ a check that excludes f's.
: PAIRED? ( n str -- bool ) {: f:n c:str :}
   f COUNT@ 1 <> if false exit then
   f FROM@ NAME$ {: s:str :}
   NAME-AT @ VEC:COUNT 0 ?do
      i FILE@ {: g:n :}
      g PATH@ ALTERNATIVE? if
         c FOUND @ EXCLUSIVE? if
            g COUNT@ 1 = if
               g FROM@ NAME$ s STR:=CI if true unloop exit then
            then
         then
      then
   loop false ;

: ALTERNATIVE-LINE ( str str -- ) {: p:str c:str :}
   p T-LABEL  T-NEXT
   p FILE-OF {: f:n :}
   f 0< if
      p +$ s"  is in ALTERNATIVES but is no tracked file: delete its line" +$ FAIL exit
   then
   f c PAIRED? 0= if
      p +$ s"  is in ALTERNATIVES for " +$ c +$
      s" , but opens no one package another alternative opens under a check" +$
      s"  that excludes it: delete its line, or declare the pair under checks" +$
      s"  that exclude each other" +$ FAIL
   then ;

: FIXTURE-LINE ( str str -- ) {: p:str r:str :}
   p T-LABEL  T-NEXT
   p FILE-OF {: f:n :}
   f 0< p s" test/" STR:STARTS-WITH? 0= or if
      p +$ s"  is in FIXTURES but is no tracked file under test/: delete its line" +$ FAIL exit
   then
   f SHARES? 0= if
      p +$ s"  is in FIXTURES for " +$ r +$
      s" , but opens no package another file opens: delete its line" +$ FAIL
   then ;

: JJ$ ( -- str ) JJ JJ-U @ >str ;

\ The tracked .f files under src/, tools/ and test/ and the dots, as jj lists
\ them from the root's last snapshot: taking one would stat the files other
\ tests of the suite write and delete meanwhile, and record them in the
\ working-copy commit.
: TRACKED-LIST ( -- )
   s" jj" JJ FIND-EXECUTABLE MATCH option
      none OF
         s" one-package: jj, which lists the tracked files, is not on PATH"
         EXIT-STATUS:FAILURE die ENDOF
      some OF JJ-U ! ENDOF
   ;MATCH
   PROC-ARGV-RESET
   s" file" PROC-ARGV+  s" list" PROC-ARGV+  s" --ignore-working-copy" PROC-ARGV+
   s" --color" PROC-ARGV+  s" never" PROC-ARGV+
   s\" glob:\"src/**/*.f\"" PROC-ARGV+  s\" glob:\"tools/**/*.f\"" PROC-ARGV+
   s\" glob:\"test/**/*.f\"" PROC-ARGV+  s\" glob:\".dots/**/*.md\"" PROC-ARGV+
   JJ$ GT-RUN
   GT-OUTCOME@ PROCESS:ENDING>RC RC>N 0<> if
      GT-ERR$ type  s" one-package: jj file list failed" EXIT-STATUS:FAILURE die
   then
   GT-OUT$ OUT ! ;

: U8S ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;
: NS ( -- ^VEC:vector<n> ) HEAP:ALLOCATOR 0 [type] n VEC:NEW ;

public

: MAIN ( -- )
   T-RESET
   U8S TEXT !  U8S MSG !  U8S COND !  U8S POOL !
   U8S SEEN !  s\" \n" SEEN @ VEC:APPEND
   HEAP:ALLOCATOR 0 [type] str VEC:NEW PATHS !
   NS FROM !  NS NAMES# !  NS NAME-AT !  NS NAME-LEN !  NS NAME-FILE !  NS GUARDS !
   NS PART-FROM !  NS PARTS# !  NS PART-AT !  NS PART-LEN !
   TRACKED-LIST
   OUT @ 10 [: SCAN ;] STR:EACH-SPLIT
   PATHS @ VEC:COUNT 0 ?do i VERDICT loop
   [: LISTED-LINE ;] LISTED
   [: RECORDS-LINE ;] RECORDS
   [: ALTERNATIVE-LINE ;] ALTERNATIVES
   [: FIXTURE-LINE ;] FIXTURES
   [: PICKED-LINE ;] PICKED
   TEXT @ VEC:DELETE  MSG @ VEC:DELETE  COND @ VEC:DELETE  POOL @ VEC:DELETE  SEEN @ VEC:DELETE
   PATHS @ VEC:DELETE  FROM @ VEC:DELETE  NAMES# @ VEC:DELETE
   NAME-AT @ VEC:DELETE  NAME-LEN @ VEC:DELETE  NAME-FILE @ VEC:DELETE  GUARDS @ VEC:DELETE
   PART-FROM @ VEC:DELETE  PARTS# @ VEC:DELETE  PART-AT @ VEC:DELETE  PART-LEN @ VEC:DELETE
   T-REPORT ;

MAIN

;package
