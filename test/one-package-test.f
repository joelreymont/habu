\ one-package-test.f - each tracked Habu file under src/ and tools/ defines one
\ package, named after the file: src/lib/pg-pool.f defines PG-POOL, compared
\ ignoring case. A file defines the packages its `package NAME` tokens name,
\ read as the reader reads them (LINT-LEX, src/lib/source-lex.f): a comment or a
\ string holds none, and a package opened again is still one. The test fails on
\ a file that defines several, none or another, unless LISTED holds it with the
\ dot that plans its split or rename, and on a listed file that now keeps the
\ rule or is not tracked, so the list only shrinks. The tracked files are the
\ ones `jj file list` names.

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

\ The files that break the rule today, each with the dot that plans its split
\ or rename; a file's line goes when it keeps the rule, and no line is added.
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
   s" src/lib/sparql/syntax-test.f" s" habu-split-src-lib-37adb39f" each execute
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
   s" src/lib/ffi-abi-test.f" s" habu-split-src-lib-b49b299c" each execute
   s" src/lib/error-test.f" s" habu-split-src-lib-02c19c21" each execute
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
   s" src/lib/content-key-test.f" s" habu-name-the-pkgs-8232640f" each execute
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
   s" src/lib/sparql/emit-aggregate.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/emit-alias.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/emit-arms.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/emit-binding.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/emit-branch-aggregate.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/emit-candidate.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/emit-expression.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/emit-filter.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/emit-fold.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/emit-item.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/emit-narrow.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/emit-parameter.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/emit-plan.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/emit-prune.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/emit-reads.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/emit-table.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/emit-triple.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/emit-union.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/emit-walk.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/emit.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/expression.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/iri.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/lex.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/parse.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/pattern.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/region.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/results-test.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/results.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/runtime-test.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/segs.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/statement.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/store-test.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/store.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/syntax.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/terms.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/validate.f" s" habu-name-the-pkgs-9a7b306b" each execute
   s" src/lib/sparql/write.f" s" habu-name-the-pkgs-9a7b306b" each execute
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
   s" tools/unicode/case-generate.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/case-verify.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/class-generate.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/class-parse.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/class-verify.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/compose-generate.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/compose-verify.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/decompose-generate.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/decompose-verify.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/script-generate.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/script-verify.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/case-generate-main.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/case-verify-main.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/class-generate-main.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/class-verify-main.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/compose-generate-main.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/compose-verify-main.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/decompose-generate-main.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/decompose-verify-main.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/script-generate-main.f" s" habu-name-the-pkgs-f41feeae" each execute
   s" tools/unicode/script-verify-main.f" s" habu-name-the-pkgs-f41feeae" each execute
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
   s" src/lib/test/allocator-cases.f" s" habu-name-the-pkgs-d8dbe14a" each execute
   s" src/lib/test/counting-allocator.f" s" habu-name-the-pkgs-d8dbe14a" each execute
   s" src/lib/test/eval.f" s" habu-name-the-pkgs-d8dbe14a" each execute
   s" src/lib/test/fifo.f" s" habu-name-the-pkgs-d8dbe14a" each execute
   s" src/lib/test/subject-report.f" s" habu-name-the-pkgs-d8dbe14a" each execute
   s" src/lib/test/suite.f" s" habu-name-the-pkgs-d8dbe14a" each execute
   s" src/lib/test/wait.f" s" habu-name-the-pkgs-d8dbe14a" each execute
   s" src/lib/test/xmodem-frame.f" s" habu-name-the-pkgs-d8dbe14a" each execute
   s" src/lib/test/assert-test.f" s" habu-name-the-pkgs-d8dbe14a" each execute
   s" src/lib/test/assert.f" s" habu-name-the-pkgs-d8dbe14a" each execute
   s" src/lib/test/ending.f" s" habu-name-the-pkgs-d8dbe14a" each execute
   s" src/lib/test/record.f" s" habu-name-the-pkgs-d8dbe14a" each execute
   s" src/lib/test/runner.f" s" habu-name-the-pkgs-d8dbe14a" each execute
   s" src/lib/test/subject-child.f" s" habu-name-the-pkgs-d8dbe14a" each execute
   s" src/lib/unicode/case-data.f" s" habu-name-the-pkgs-601209b2" each execute
   s" src/lib/unicode/class-data.f" s" habu-name-the-pkgs-601209b2" each execute
   s" src/lib/unicode/class.f" s" habu-name-the-pkgs-601209b2" each execute
   s" src/lib/unicode/compose-data.f" s" habu-name-the-pkgs-601209b2" each execute
   s" src/lib/unicode/decompose-data.f" s" habu-name-the-pkgs-601209b2" each execute
   s" src/lib/unicode/decompose.f" s" habu-name-the-pkgs-601209b2" each execute
   s" src/lib/unicode/line-break-test.f" s" habu-name-the-pkgs-601209b2" each execute
   s" src/lib/unicode/line-break.f" s" habu-name-the-pkgs-601209b2" each execute
   s" src/lib/unicode/script-data.f" s" habu-name-the-pkgs-601209b2" each execute
   s" src/lib/unicode/script.f" s" habu-name-the-pkgs-601209b2" each execute
   s" src/lib/unicode/simple-fold-data.f" s" habu-name-the-pkgs-601209b2" each execute
   s" src/lib/unicode/table.f" s" habu-name-the-pkgs-601209b2" each execute
   s" src/lib/unicode/visible-data.f" s" habu-name-the-pkgs-601209b2" each execute
   s" src/lib/unicode/visible.f" s" habu-name-the-pkgs-601209b2" each execute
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
   s" src/compiler/native/frame.f" s" habu-name-the-pkgs-29ed26cb" each execute
   s" src/compiler/native/machine.f" s" habu-name-the-pkgs-29ed26cb" each execute
   s" src/compiler/native/publish.f" s" habu-name-the-pkgs-29ed26cb" each execute
   s" src/compiler/native/regfile.f" s" habu-name-the-pkgs-29ed26cb" each execute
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
   s" src/lib/secret/azure.f" s" habu-name-the-pkgs-8268aaf4" each execute
   s" src/lib/secret/dir-test.f" s" habu-name-the-pkgs-8268aaf4" each execute
   s" src/lib/secret/dir.f" s" habu-name-the-pkgs-8268aaf4" each execute
   s" src/lib/secret/linux-test.f" s" habu-name-the-pkgs-8268aaf4" each execute
   s" src/lib/secret/linux.f" s" habu-name-the-pkgs-8268aaf4" each execute
   s" src/lib/secret/macos-test.f" s" habu-name-the-pkgs-8268aaf4" each execute
   s" src/lib/secret/macos.f" s" habu-name-the-pkgs-8268aaf4" each execute
   s" src/lib/secret/windows-test.f" s" habu-name-the-pkgs-8268aaf4" each execute
   s" src/lib/secret/windows.f" s" habu-name-the-pkgs-8268aaf4" each execute
   s" src/arch/arm64/asm.f" s" habu-name-the-pkgs-6291fba7" each execute
   s" src/arch/arm64/boot.f" s" habu-name-the-pkgs-6291fba7" each execute
   s" src/arch/arm64/disasm.f" s" habu-name-the-pkgs-6291fba7" each execute
   s" src/arch/arm64/icode.f" s" habu-name-the-pkgs-6291fba7" each execute
   s" src/arch/arm64/machine.f" s" habu-name-the-pkgs-6291fba7" each execute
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
   s" src/compiler/native-effect.f" s" habu-name-the-pkgs-54063011" each execute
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
   s" src/lib/browser/app-test.f" s" habu-name-the-pkgs-91375999" each execute
   s" src/lib/browser/app.f" s" habu-name-the-pkgs-91375999" each execute
   s" src/lib/browser/event.f" s" habu-name-the-pkgs-91375999" each execute
   s" src/lib/browser/host-test.f" s" habu-name-the-pkgs-91375999" each execute
   s" src/lib/browser/host.f" s" habu-name-the-pkgs-91375999" each execute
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
   s" tools/encoding/generate.f" s" habu-name-the-pkgs-252d1407" each execute
   s" tools/encoding/verify.f" s" habu-name-the-pkgs-252d1407" each execute
   s" tools/encoding/generate-main.f" s" habu-name-the-pkgs-252d1407" each execute
   s" tools/encoding/verify-main.f" s" habu-name-the-pkgs-252d1407" each execute
   s" src/lib/html/encoding.f" s" habu-name-the-pkgs-5f410fc5" each execute
   s" src/lib/html/form-test.f" s" habu-name-the-pkgs-5f410fc5" each execute
   s" src/lib/html/form.f" s" habu-name-the-pkgs-5f410fc5" each execute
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
   ;

create JJ PATH-CAP allot   variable JJ-U
TYPED-VARIABLE OUT str            \ the tracked files, one path a line
TYPED-VARIABLE WANT str           \ the path a search looks for
TYPED-VARIABLE DOT str            \ the dot of WANT's line in LISTED, once HIT
variable HIT
TYPED-VARIABLE TEXT ^VEC:vector<u8>   \ the file being read
TYPED-VARIABLE NAMES ^VEC:vector<n>   \ the tokens that name its packages, each once
TYPED-VARIABLE MSG ^VEC:vector<u8>    \ a failure's text

: +$ ( str -- ) MSG @ VEC:APPEND ;

\ Appends the text in upper case, as a package name is written.
: UPPER+ ( str -- ) {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ STR:ASCII-UPPER  MSG @ VEC:PUSH c!
   loop ;

: SAME-LINE ( str str -- ) {: p:str d:str :}
   p WANT @ STR:= if d DOT !  true HIT ! then ;

\ LISTED holds the path; DOT is its dot.
: LISTED? ( str -- bool )
   WANT !  false HIT !
   [: SAME-LINE ;] LISTED
   HIT @ ;

: SAME-PATH ( str -- )
   WANT @ STR:= if true HIT ! then ;

: TRACKED? ( str -- bool )
   WANT !  false HIT !
   OUT @ 10 [: SAME-PATH ;] STR:EACH-SPLIT
   HIT @ ;

\ The byte index after the path's last `/`, 0 when it has none.
: DIR-END ( str -- n ) {: p:str :}
   p STR:LEN
   begin dup 0 > if p STR:DATA over 1- + c@ 47 <> else false then while 1- repeat ;

\ The file's name without its directory and its `.f`: the package it defines.
: STEM ( str -- str ) {: p:str :}
   p DIR-END {: a:n :}
   p STR:DATA a +  p STR:LEN a - 2 -  >str ;

: PACKAGE-AT? ( n -- bool ) {: k:n :}
   k LINT-LEX:KIND@ LINT-LEX:WORD <> if false exit then
   k LINT-LEX:OPERAND? if false exit then
   k LINT-LEX:TOKEN s" package" STR:=CI ;

\ Token k names no package an earlier token in NAMES names.
: NEW-NAME? ( n -- bool ) {: k:n :}
   NAMES @ VEC:COUNT 0 ?do
      NAMES @ i VEC:AT @ LINT-LEX:TOKEN  k LINT-LEX:TOKEN  STR:=CI
      if false unloop exit then
   loop true ;

\ `package` reads the next token as its name, as the reader does.
: NAME+ ( n -- ) {: k:n :}
   k LINT-LEX:OPERAND
   k 1+ LINT-LEX:COUNT >= if exit then
   k 1+ NEW-NAME? if k 1+ NAMES @ VEC:PUSH ! then ;

: PACKAGES ( -- )
   NAMES @ 0 VEC:RESIZE
   0 begin dup LINT-LEX:COUNT < while
      dup PACKAGE-AT? if dup NAME+ then
      1+
   repeat drop ;

: KEPT? ( str -- bool ) {: p:str :}
   NAMES @ VEC:COUNT 1 <> if false exit then
   NAMES @ 0 VEC:AT @ LINT-LEX:TOKEN  p STEM  STR:=CI ;

: FOUND+ ( -- )
   NAMES @ VEC:COUNT {: n:n :}
   n 0= if s" defines no package" +$ exit then
   n 1 = if s" defines package " else s" defines packages " then +$
   n 0 ?do
      i 0 > if s" , " +$ then
      NAMES @ i VEC:AT @ LINT-LEX:TOKEN +$
   loop ;

: FAIL ( -- )
   MSG @ VEC:BYTES T-ASSERT-DETAIL ;

: BROKEN ( str -- ) {: p:str :}
   p +$ s"  " +$ FOUND+
   s" ; a file under src/ or tools/ defines one package, named after the file: split it, one package a file, or name its package " +$
   p STEM UPPER+ FAIL ;

: STILL-LISTED ( str -- ) {: p:str :}
   p +$ s"  defines one package, " +$ p STEM UPPER+
   s" , yet LISTED holds it: delete its line and close dot " +$ DOT @ +$ FAIL ;

: VERDICT ( str -- ) {: p:str :}
   LINT-LEX:ERROR? if
      p +$ s"  is no Habu source the lexer reads: it stops at line " +$
      LINT-LEX:ERROR-LINE@ FMT:INT$ +$ FAIL exit
   then
   p KEPT? {: kept:bool :}
   p LISTED? {: listed:bool :}
   kept if listed if p STILL-LISTED then exit then
   listed 0= if p BROKEN then ;

: CHECK-FILE ( str -- ) {: p:str :}
   p T-LABEL  T-NEXT  MSG @ 0 VEC:RESIZE
   TEXT @ 0 VEC:RESIZE
   p TEXT @ FS:READ-FILE+ 0= if
      p +$ s"  is tracked but cannot be read" +$ FAIL exit
   then
   TEXT @ VEC:BYTES LINT-LEX:SOURCE
   [: PACKAGES p VERDICT ;] [: LINT-LEX:RELEASE ;] finally ;

: EACH-FILE ( str -- ) {: p:str :}
   p STR:LEN 0 > if p CHECK-FILE then ;

: STALE ( str str -- ) {: p:str d:str :}
   p TRACKED? if exit then
   p T-LABEL  T-NEXT  MSG @ 0 VEC:RESIZE
   p +$ s"  is in LISTED, for dot " +$ d +$
   s" , but is no tracked file under src/ or tools/: delete its line" +$ FAIL ;

: JJ$ ( -- str ) JJ JJ-U @ >str ;

\ The tracked .f files under src/ and tools/, as jj lists them from the root.
: TRACKED-LIST ( -- )
   s" jj" JJ FIND-EXECUTABLE MATCH option
      none OF s" one-package: jj, which lists the tracked files, is not on PATH" EXIT-STATUS:FAILURE die ENDOF
      some OF JJ-U ! ENDOF
   ;MATCH
   PROC-ARGV-RESET
   s" file" PROC-ARGV+  s" list" PROC-ARGV+  s" --color" PROC-ARGV+  s" never" PROC-ARGV+
   s\" glob:\"src/**/*.f\"" PROC-ARGV+  s\" glob:\"tools/**/*.f\"" PROC-ARGV+
   JJ$ GT-RUN
   GT-OUTCOME@ PROCESS:ENDING>RC RC>N 0<> if
      GT-ERR$ type  s" one-package: jj file list failed" EXIT-STATUS:FAILURE die
   then
   GT-OUT$ OUT ! ;

public

: MAIN ( -- )
   T-RESET
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW TEXT !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW MSG !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW NAMES !
   TRACKED-LIST
   OUT @ 10 [: EACH-FILE ;] STR:EACH-SPLIT
   [: STALE ;] LISTED
   TEXT @ VEC:DELETE  MSG @ VEC:DELETE  NAMES @ VEC:DELETE
   T-REPORT ;

MAIN

;package
