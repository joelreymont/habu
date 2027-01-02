require src/lib/test/suite.f

STDLIB-GATE:MAIN

using TEST

\ Registry order is start order among ready suites. A suite whose load closure needs
\ an unsettled image waits out of the pool and starts at the first start after
\ its images settle, ahead of every later unstarted suite (src/lib/test/suite.f
\ PENDING). Long suites lead so they do not start late and set the gate's tail.

\ Measure with `/usr/bin/time bin/hb --load <file>`.

\ Each `false [if]` block holds tests that are off until their step: Wasm, then
\ x86-64; the pg suites until a host test server runs again.

SUITE lsp-boundary
   tools/lsp-test.f
   tools/lsp-entry-test.f
;SUITE

SUITE cross-engine-build
   test/cross-engine-build.f
;SUITE

\ RFC 6455 connections on the HTTP server, spoken to by a Habu client over
\ TCP4; compares its transcript whole.
SUITE websocket
   src/lib/net/ws-test.f
;SUITE

\ TEST-WS-PEER, the WebSocket client tests use, against WS on a loopback port.
SUITE test-ws-peer
   src/lib/net/test-ws-peer-test.f
;SUITE

\ The Wasm and browser modules, validated by wasm-tools and run by bun; both on
\ PATH are a suite requirement (docs/bootstrap.md "Requirements").
SUITE wasm-device
   test/wasm/device.f
;SUITE

SUITE xml-owner-consumer
   test/xml-owner-e2e.f
;SUITE

SUITE engine-stack-machine
   test/engine-stack-machine.f
;SUITE

SUITE main-routing
   test/main-routing.f
;SUITE

SUITE check-run
   test/check-run-test.f
;SUITE

SUITE seam-target
   test/seam-target-test.f
;SUITE

SUITE acts
   test/acts-test.f
;SUITE

SUITE aot-shifted-bytes
   test/aot-shifted-bytes.f
;SUITE

SUITE diag-position
   test/diag-position-test.f
;SUITE

SUITE facts-read-back
   test/facts-read-back-test.f
;SUITE

SUITE file-cut
   test/file-cut-test.f
;SUITE

SUITE source-root-exe
   test/source-root-exe-test.f
;SUITE

SUITE require-check
   test/require-check.f
;SUITE

SUITE codesign
   src/lib/codesign-test.f
;SUITE

SUITE checker-redefinition-order
   test/checker-redefinition-order-suite.f
;SUITE

SUITE checker-rollback-signature
   test/checker-rollback-signature-suite.f
;SUITE

SUITE signature-nesting
   test/signature-nesting.f
;SUITE

\ vm.max_map_count is Linux's.
HB-TARGET-LINUX? [if]
SUITE map-limit
   test/map-limit-test.f
   test/map-limit-tables-test.f
;SUITE
[then]

\ Its seccomp filter names x86-64's mmap syscall number.
HB-TARGET-LINUX? HB-TARGET-X86-64? and [if]
SUITE memory-guarded-failure
   test/memory-guarded-failure.f
;SUITE
[then]

SUITE memory-fault
   test/memory-fault.f
;SUITE

SUITE byte-copy
   test/byte-copy-test.f
;SUITE

SUITE imagedisasm-tool
   tools/imagedisasm-test.f
;SUITE

SUITE streaming-sha256
   tools/sha256-file-test.f
;SUITE

SUITE content-key
   src/lib/content-key-test.f
;SUITE

\ Asks the shipped checker each program test/compiler/checker-model-schema.f
\ holds and compares its answer with the verdict recorded there.
SUITE compiler-checker-model-manifest
   test/compiler/checker-model-manifest.f
;SUITE

SUITE linker
   test/linker.f
;SUITE

SUITE windows-x86-64-build
   test/compiler/windows-x86-64-build.f
;SUITE

SUITE build-probe-owner
   test/build-probe-owner.f
;SUITE

HB-TARGET-LINUX? HB-TARGET-X86-64? and [if]
SUITE x86-64-link-run
   test/compiler/x86-64-link-run.f
;SUITE

SUITE code-dump-x64
   test/code-dump-x64.f
;SUITE

\ The engine's own units keep the frame records the profiler's walk reads.
SUITE x86-64-frame-census
   test/x86-64-frame-census.f
;SUITE
[then]

\ The target/policy binding: src/compiler/digest.f, target.f, numeric-policy.f
\ and binding.f through their public words. A suite of its own is reachable by
\ name in the registry, not only inside a fork list.
SUITE compiler-target-resolve
   test/compiler/target-resolve.f
;SUITE

SUITE compiler-target-policy
   test/compiler/target-policy.f
;SUITE

SUITE compiler-workspace
   test/compiler/workspace.f
;SUITE

\ WLEB, tier 0's Wasm LEB128: the shortest and padded forms at their
\ edges, the call and address fields rewritten in place, and the forms Wasm
\ admits.
SUITE wasm-leb
   test/wasm/leb.f
;SUITE

\ WLINK, tier 0's Wasm linker, src/arch/wasm/link.f: a module wasm-tools
\ assembles byte for byte, index and type order, patched call and address
\ fields, the table, data cells and memory pages, W03 and an image past
\ memory32.
SUITE wasm-link
   test/wasm/link.f
;SUITE

\ Some of src/arch/wasm/kernel-words.f's words beside the engine's primitives, on the host.
SUITE wasm-kernel-words
   test/wasm/kernel.f
;SUITE

SUITE compiler-arm32-asm
   test/compiler/arm32-asm.f
;SUITE

SUITE compiler-x86-64-asm
   test/compiler/x86-64-asm.f
;SUITE

\ link-place.f writes stripped programs from one build and runs them, checks
\ that each map names only the words its entry reaches, and rejects a reached
\ word a stripped program cannot run.
SUITE link-place
   test/compiler/link-place.f
;SUITE

\ link-data.f writes two stripped programs from one build and runs them,
\ checking their DATA cells and DP ceiling, and runs the link's rejections.
SUITE link-data
   test/compiler/link-data.f
;SUITE

\ hot-band.f reads the checkout's bin/hb and its map: the words
\ src/habu/hot-words.txt names lie first past the kernel.
SUITE hot-band
   test/hot-band.f
;SUITE

\ link-run.f writes four stripped programs from one build and runs them.
SUITE link-run
   test/compiler/link-run.f
;SUITE

\ The generated program checks incremental outputs, reuse and damaged objects.
SUITE file-objects-min
   test/file-objects-min.f
;SUITE

SUITE file-objects
   test/file-objects.f
;SUITE

\ build-space-test.f builds and runs a program in an hb holding 2 GiB of its
\ own data.
SUITE build-space
   test/build-space-test.f
;SUITE

\ warm-engine.f builds an engine warm after an edit and compares it with a
\ cold build's, and sees a primitive entry whose cells differ from hb's
\ rejected.
SUITE warm-engine
   test/warm-engine.f
;SUITE

SUITE prop
   test/prop-test.f
   test/quotation-facts-test.f
   test/trusted-audit-test.f
;SUITE

SUITE checker-prop
   test/checker-prop-gen.f
   test/checker-prop-suite.f
   test/checker-prop-diff-test.f
;SUITE

\ Tests that compare with arm64 machine code live in test/gate-arm-cases.f;
\ tests for every host stay here.
package STDLIB-GATE
private
: HOST-SUITES ( -- )
   HB-TARGET-ARM64? if s" test/gate-arm-cases.f" included then ;
HOST-SUITES
;package

SUITE compiler-tic6x-asm
   test/compiler/tic6x-asm.f
   test/compiler/tic6x-facts.f
   test/compiler/tic6x-sim.f
   test/compiler/tic6x-eabi.f
;SUITE

SUITE compiler-native-eval-prefix
   test/compiler/native-eval-prefix.f
;SUITE

SUITE prim-parity
   test/prim-parity.f
;SUITE

SUITE prelude-bool
   test/prelude-bool.f
;SUITE

\ The engine's own `.` and `u.` over MIN-N, read back through a genio device,
\ and `.s` and `f.`, read back from fd 1. The parity gate cannot hold these: a
\ printer's answer is text on a device, not a cell a case column can state.
SUITE print-min-int
   test/print-min-int.f
;SUITE

SUITE genio
   src/lib/genio-test.f
;SUITE

SUITE pool
   src/lib/pool-test.f
;SUITE

SUITE queue
   src/lib/queue-test.f
;SUITE

SUITE loop-obligations
   test/loop-obligations.f
;SUITE

SUITE native-quote-forward
   test/native-quote-forward-e2e.f
;SUITE

SUITE compiler-native-hookless-reject
   test/compiler/native-hookless-reject.f
;SUITE

SUITE caught-text-keeps
   test/caught-text-keeps.f
;SUITE

SUITE compiler-native-plusloop
   test/compiler/native-plusloop.f
;SUITE

SUITE compiler-native-rstack-input
   test/compiler/native-rstack-input.f
;SUITE

SUITE finally
   test/finally.f
;SUITE

SUITE quotation-locals
   test/quotation-locals.f
;SUITE

SUITE compiler-native-lexical-recovery
   test/compiler/native-lexical-recovery.f
;SUITE

SUITE compiler-native-local-case
   test/compiler/native-local-case.f
;SUITE

SUITE compiler-native-local-ambiguity
   test/compiler/native-local-ambiguity.f
;SUITE

SUITE compiler-native-product-locals
   test/compiler/native-product-locals.f
;SUITE

SUITE compiler-native-word-binding
   test/compiler/native-word-binding.f
;SUITE

SUITE reopen-binding
   test/reopen-binding.f
;SUITE

SUITE undefine-binding
   test/undefine-binding.f
;SUITE

SUITE compiler-literals
   test/compiler/literals.f
;SUITE

SUITE compiler-divide-literal
   test/compiler/divide-literal.f
;SUITE

SUITE compiler-multiply-literal
   test/compiler/multiply-literal.f
;SUITE

SUITE compiler-field-offset
   test/compiler/field-offset.f
;SUITE

SUITE interpreter-number
   test/interpreter-number.f
;SUITE

SUITE decimal-literals
   test/decimal-literals.f
;SUITE

SUITE compiler-native-eval
   test/compiler/native-eval.f
;SUITE

SUITE compiler-native-wide-mem
   test/compiler/native-wide-mem.f
;SUITE

SUITE compiler-native-vocab
   test/compiler/native-vocab.f
;SUITE

SUITE raw-storage-load-seal
   test/raw-storage-load-seal-test.f
;SUITE

SUITE raw-cell-pointer-rejections
   test/compiler/raw-cell-pointer-rejections.f
;SUITE

SUITE stored-type-param
   test/compiler/stored-type-param.f
;SUITE

SUITE newtype-compare
   test/compiler/newtype-compare.f
;SUITE

SUITE width-type
   test/compiler/width-type.f
;SUITE

SUITE input-underflow-rejections
   test/compiler/input-underflow-rejections.f
;SUITE

SUITE zero-operand-rejections
   test/compiler/zero-operand-rejections.f
;SUITE

SUITE base-pointer-arith-rejections
   test/compiler/base-pointer-arith-rejections.f
;SUITE

SUITE proc-capture-under-signals
   test/proc-capture-signal.f
;SUITE

SUITE proc-pty-io-supervisor-smoke
   test/process-pty-io-smoke.f
;SUITE

SUITE proc-pty-tty-smoke
   test/process-pty-tty-smoke.f
;SUITE

\ CPU tasking over pthread, including shared storage and task-local FFI staging.
SUITE tasking-threads
   src/lib/task-test.f
;SUITE

\ The end cell of main's task-variable area and the children that read it.
SUITE task-area
   test/task-area.f
;SUITE

\ The x86-64 task entry registers each thread's signal stack.
HB-TARGET-LINUX? HB-TARGET-X86-64? and [if]
SUITE task-signal-altstack
   test/task-signal-altstack.f
;SUITE
[then]

SUITE task-prepare-failure
   test/task-prepare-failure.f
;SUITE

\ Readiness, timers and cancellation on each task's queue, over pipes only.
SUITE aio
   src/lib/aio-test.f
;SUITE

\ Process signals on the engine's baked stub and a self-pipe.
SUITE process-signals
   src/lib/signal-test.f
;SUITE

SUITE task-entry
   test/task-entry.f
;SUITE

SUITE string-helpers
   src/lib/string-test.f
;SUITE

SUITE utf8-scalar
   src/lib/utf8-scalar-test.f
;SUITE

SUITE utf8-lossy
   src/lib/utf8-lossy-test.f
;SUITE

SUITE unicode-line-break
   src/lib/unicode/line-break-test.f
;SUITE

SUITE base64
   src/lib/base64-test.f
;SUITE

SUITE base32
   src/lib/base32-test.f
;SUITE

SUITE hex
   src/lib/hex-test.f
;SUITE

SUITE base85
   src/lib/base85-test.f
;SUITE

SUITE uuid
   src/lib/uuid-test.f
;SUITE

SUITE sort
   src/lib/sort-test.f
;SUITE

SUITE utf16-units
   src/lib/utf16-test.f
;SUITE

TEST:SUITE encoding-decode
   src/lib/encoding-test.f
   src/lib/encoding/iso-2022-jp-test.f
TEST:;SUITE

TEST:SUITE be-integers
   src/lib/be-test.f
;SUITE

SUITE file-uri
   src/lib/uri-test.f
;SUITE

\ Exact reads and full writes over pipes; the write cases run under the
\ profiler's SIGALRM storm to force short writes.
SUITE fd
   src/lib/fd-test.f
;SUITE

SUITE content-length
   src/lib/content-length-test.f
;SUITE

SUITE json-rpc
   src/lib/json-rpc-test.f
;SUITE

\ SPARQL's parser, store descriptions, statement texts and result documents;
\ the statements' answers against PostgreSQL run in `pg`.
TEST:SUITE sparql
   src/lib/sparql/syntax-test.f
   src/lib/sparql/store-test.f
   src/lib/sparql/emit-test.f
   src/lib/sparql/results-test.f
TEST:;SUITE

SUITE sparql-term
   src/lib/sparql-term-test.f
;SUITE

TEST:SUITE regex
   src/lib/regex-test.f
;SUITE

SUITE json-schema
   src/lib/json-schema-test.f
;SUITE

SUITE ffi-abi
   src/lib/ffi-abi-test.f
;SUITE

SUITE svg-pdf
   test/svg-pdf-e2e.f
;SUITE

SUITE pdf-source
   test/lzw-gif.f
   test/gif-source.f
   test/tiff-source.f
   test/bmp-source.f
   test/png-write-source.f
   test/metafile-source.f
   test/pdf-source.f
   test/pdf-cid-cff.f
   test/pdf-cid-cmap.f
   test/pdf-indirect.f
   test/pdf-resources.f
   test/pdf-unicode-memory.f
   test/pdf-numeric-stream.f
   test/pdf-stream.f
   test/pdf-halt.f
   test/pdf-encoding.f
;SUITE

SUITE pdf-render
   test/pdf-render.f
   test/pdf-widget.f
   test/png-filter.f
   test/jpeg.f
   test/pdf-visibility.f
;SUITE

SUITE zip
   src/lib/zip-test.f
   src/lib/zip-lifecycle-test.f
   src/lib/zip-offset-test.f
   test/zip-remove-source.f
;SUITE

SUITE zip-temp
   test/zip-temp-e2e.f
;SUITE

SUITE cms
   src/lib/cms-test.f
;SUITE

SUITE cron
   src/lib/cron-test.f
;SUITE

SUITE ffi-cabi
   src/lib/ffi-test.f
;SUITE

\ Raw DEFLATE and CRC-32 through libz, up to a 10 MiB payload.
SUITE zlib
   test/zlib-source.f
;SUITE

\ PNG decoding through libpng16 on PNGs the test assembles.
SUITE png
   src/lib/png-test.f
;SUITE

\ WebP decoding and native raster paint roundtrips through libwebp 7.
SUITE webp
   src/lib/webp-test.f
   test/raster.f
;SUITE

\ HTML pages parsed and selected from through libxml2 16, a buyer's page among
\ them, and the requests their forms make. html-test.f is first: it sets
\ libxml2's allocator before libxml2's first call.
SUITE html
   src/lib/html-test.f
   src/lib/html/form-test.f
   src/lib/html-stream-test.f
;SUITE

\ FONT on the host's installed fonts; HarfBuzz and the fonts are a gate
\ requirement (docs/bootstrap.md "Requirements").
SUITE font-native
   test/font-native.f
   test/font-outline.f
;SUITE

\ C calling back into checked code through libc's qsort and pthread_create, on
\ the calling task and on foreign threads; writes
\ build/ffi-callback-transcript.txt and compares it whole.
SUITE ffi-callback
   src/lib/ffi-callback-test.f
   test/ffi-callback-f32.f
;SUITE

\ More than 129 native C entries, stable pointers through growth, high-entry
\ lifecycle and fallback.
SUITE ffi-callback-growth
   test/ffi-callback-growth.f
;SUITE

\ Off while no host test server runs (Joel 2026-12-16: the zen-test servers
\ stopped for the native cutover; dot habu-run-the-pg-4239df92).
false [if]
\ Package PG and the SPARQL term runtime, in a database the run makes on the
\ host's PostgreSQL server (test/db/pg-cluster.f).
SUITE pg
   test/db/pg-cluster.f
;SUITE

\ What one run's end leaves of another's. Not in pg's image: pg-cluster.f's
\ stop answer there would end harness B but leave A running.
SUITE pg-share
   test/db/pg-share-test.f
;SUITE
[then]

\ Package SQLITE through libsqlite3, on database files in its own temporary
\ directory.
SUITE sqlite
   src/lib/sqlite-test.f
;SUITE

\ Loopback HTTP in one process, and off Windows HTTPS to openssl s_server on
\ loopback, with certificates made at test time; HTTPS requests to public
\ endpoints are opt-in behind HABU_NET_TESTS.
SUITE curl-http
   src/lib/net/curl-test.f
;SUITE

\ Packages SCRAPE-RUN, SCRAPE-ADDRESS, SCRAPE-URL and SCRAPE-MARK: a run and its
\ requests, its addresses, names, references, forms and text marks, against a
\ loopback HTTP server in one process, through libcurl-impersonate's handles.
SUITE scrape-run
   src/lib/scrape/run-test.f
   src/lib/scrape/address-test.f
   src/lib/scrape/url-test.f
   src/lib/scrape/mark-test.f
;SUITE

\ HTTPC's connection lifecycle against a scripted loopback HTTP/1.1 server, and
\ its https origins against openssl s_server on loopback, with certificates
\ made at test time. mbedTLS 4 and openssl are a gate requirement
\ (docs/bootstrap.md "Requirements").
HB-TARGET-LINUX? [if]
SUITE httpc
   src/lib/net/httpc-test.f
;SUITE
[then]

\ HTTPC's name lookup bounded by its deadline, against a nameserver that
\ answers only when told, in namespaces of its own: off on a host that
\ refuses unprivileged user namespaces, where `unshare -rnm` fails.
HB-TARGET-LINUX? [if] LOOKUP-NAMESPACE:AVAILABLE? [if]
SUITE httpc-lookup
   test/httpc-lookup-test.f
;SUITE
[then] [then]

\ TLS client sessions over mbedTLS against openssl s_server on loopback, with
\ certificates made at test time. mbedTLS 4 and openssl are a gate requirement
\ (docs/bootstrap.md "Requirements").
HB-TARGET-LINUX? [if]
SUITE tls
   src/lib/net/tls-test.f
;SUITE
[then]

\ The HTTP/1.1 server on a loopback port, answered by CURL and by raw TCP4;
\ writes a transcript file and compares it whole.
SUITE http
   src/lib/net/http-test.f
;SUITE

\ HTTP:BASIC-CREDENTIALS: RFC 7617's example, each `:` place, the rejections.
SUITE http-basic
   src/lib/net/http-basic-test.f
;SUITE

SUITE http-param
   src/lib/net/http-param-test.f
;SUITE

\ MCP:HANDLE on a loopback port: both eras' handshakes, tools/list and
\ tools/call, and the protocol's rejections, answered to CURL.
SUITE mcp
   src/lib/net/mcp-test.f
   src/lib/net/mcp-part-test.f
;SUITE

\ BEARER:ADMIT? on a loopback port that serves its own key set.
SUITE bearer
   src/lib/net/bearer-test.f
;SUITE

\ MCP:ROUTES on a loopback port: the Origin check, BEARER:CALLER? and the
\ metadata routes.
SUITE mcp-routes
   src/lib/net/mcp-routes-test.f
;SUITE

SUITE odata
   src/lib/odata-test.f
;SUITE

\ SECRET's words with no store bound and over a host store. Its own suite:
\ STORE! holds SECRET's store for the whole process.
SUITE secret
   src/lib/secret-test.f
;SUITE

\ SECRET:DIR-BIND over a directory under TMPDIR. Its own suite: the bind holds
\ SECRET's store for the whole process.
SUITE secret-dir
   src/lib/secret/dir-test.f
;SUITE

\ SECRET:AZURE-BIND against a loopback metadata service and vault. Its own
\ suite: the bind holds SECRET's store for the whole process.
SUITE secret-azure
   src/lib/secret/azure-test.f
;SUITE

\ SECRET:WRITE and SECRET:READ on Linux against a private bus and keyring, with
\ secret-tool. Its own suite: SECRET:LINUX-ITEM! and libsecret's connection
\ hold for the whole process.
HB-TARGET-LINUX? [if]
SUITE secret-linux
   src/lib/secret/linux-test.f
;SUITE
[then]

\ MODEL against an in-process OpenAI- and Ollama-shaped peer on a loopback port.
SUITE model
   src/lib/net/model-test.f
;SUITE

\ The one copy MODEL's open calls hold of each text they share, and the memory
\ of waiting calls. Its own suite: it measures the whole process's memory.
SUITE model-shared
   src/lib/net/model-shared-test.f
;SUITE

\ TEST-ISSUER's routes on a loopback port and tools/test-issuer.f as a child.
SUITE test-issuer
   src/lib/net/test-issuer-test.f
;SUITE

\ WEB-SESSION's sign-in and guards against TEST-ISSUER on a loopback port.
SUITE web-session
   src/lib/net/web-session-test.f
;SUITE

\ OAUTH-LINK's link of a host key against TEST-ISSUER's plain RFC 6749 server
\ on a loopback port.
SUITE oauth-link
   src/lib/net/oauth-link-test.f
;SUITE

\ WEBHOOK's signed calls against openssl s_server on loopback, with
\ certificates made at test time.
HB-TARGET-WINDOWS? 0= [if]
SUITE webhook
   src/lib/net/webhook-test.f
;SUITE
[then]

\ MODEL:CHAT against TEST-MODEL's replies on a loopback port.
SUITE test-model
   src/lib/net/test-model-test.f
;SUITE

\ AGENT's runs against TEST-MODEL's replies on a loopback port.
SUITE agent
   src/lib/net/agent-test.f
;SUITE

\ The HTTP listener short of descriptors or with a broken socket. It lowers
\ RLIMIT_NOFILE and swaps stderr for a pipe; Windows has no such limit.
HB-TARGET-WINDOWS? 0= [if]
SUITE http-accept-starved
   test/http-accept-starved.f
;SUITE
[then]

\ BROWSER-HOST:ROUTES on a loopback port: CURL fetches the browser host's page,
\ each file's content type and bytes.
SUITE browser-host
   src/lib/browser/host-test.f
;SUITE

\ MCP-APP:PAGE+ and CODE+ of a small module: the kept prefix, the escaped
\ title, the page id and app.js's base64 in one UTF-8 page, and CODE+'s same
\ page id and the base64 of the view's files and the module; PAGE-ID$ as the
\ page's id, FILE+'s member, and the rejected title.
SUITE mcp-app
   src/lib/browser/app-test.f
;SUITE

\ STUDIO:KEY-FIT's ground record, planes and pixel for stated scenes, and
\ the matrices it rejects.
SUITE studio
   src/lib/browser/studio-test.f
;SUITE

\ CHROME over Chrome's debugging pipe: a page attached in flat mode and
\ evaluated, a 3 MB reply, the event SEND queued, a CDP error, and nothing of
\ Chrome left after CLOSE; and the WAITS table equal to spec/ChromeTable.tla.
\ Chrome is a suite requirement (docs/bootstrap.md "Requirements").
SUITE chrome
   src/lib/browser/chrome-test.f
;SUITE

\ CLEARANCE:CLEAR against a local server: an open page, the limit starting at
\ the navigation, a challenge cleared once navigator.webdriver reads false
\ and its cookie lines as curl sends them, a service worker's challenge and
\ its request, a navigation a service worker answers, one held to the limit,
\ a checkbox in a challenge's cross-site frame ticked once, cleared when its
\ trusted click clears the challenge and held when it stands, a site that
\ answers nothing, a crash and a refused navigation, and nothing of Chrome
\ left after each; the cases held to the limit step CLEAR's machine to the
\ limit's transition, those with a limit of 0 end in Page.navigate's wait,
\ and every other runs with no limit, so no clock decides a case; and the
\ STAGES table equal to spec/ClearanceTable.tla. Chrome is a suite
\ requirement (docs/bootstrap.md "Requirements").
SUITE clearance
   src/lib/browser/clearance-test.f
;SUITE

SUITE crypto-evp
   src/lib/crypto/evp-test.f
;SUITE

SUITE crypto-jws
   src/lib/crypto/jws-test.f
;SUITE

SUITE crypto-sha1
   src/lib/crypto/sha1-test.f
;SUITE

SUITE crypto-md5
   src/lib/crypto/md5-test.f
;SUITE

SUITE crypto-sha256
   src/lib/crypto/sha256-test.f
;SUITE

SUITE crypto-otp
   src/lib/crypto/otp-test.f
;SUITE

SUITE os-memory
   src/lib/os-memory-test.f
;SUITE

SUITE bignum
   src/lib/bignum-test.f
;SUITE

SUITE int128
   src/lib/int128-test.f
;SUITE

SUITE fmath
   src/lib/fmath-test.f
   src/lib/fmath-basis-test.f
   src/lib/predicates-test.f
;SUITE

SUITE bspline
   src/lib/bspline-test.f
;SUITE

SUITE finite-float-text
   src/lib/f64-text-test.f
;SUITE

SUITE ieee-float32
   src/lib/ieee754-test.f
   src/lib/float32-test.f
   src/lib/float32-buffer-test.f
;SUITE

SUITE fmt-numbers
   src/lib/fmt-test.f
;SUITE

\ State machines DEFINE builds from a table, their checker rejections and size.
SUITE fsm
   src/lib/fsm-test.f
;SUITE

\ A table in a source file rendered as its TLA+ model's Table module.
SUITE test-fsm
   src/lib/test-fsm-test.f
;SUITE

\ Rotations of a 3D affine transform about a line, and points mapped by one.
SUITE affine
   src/lib/affine-test.f
;SUITE

\ The squared distance from a point to a triangle, a line's crossing, and
\ the bound on a surface's interpolation error over one.
SUITE triangle
   src/lib/triangle-test.f
;SUITE

\ Constrained Delaunay triangulations against the properties that define
\ them.
SUITE delaunay
   src/lib/delaunay-test.f
;SUITE

\ Least squares with rank against exact answers and the identities that
\ define the answer.
SUITE linalg
   src/lib/linalg-test.f
;SUITE

\ The stretch of a segment inside an axis-aligned box.
SUITE box
   src/lib/box-test.f
;SUITE

SUITE log
   src/lib/log-test.f
;SUITE

SUITE error
   src/lib/error-test.f
;SUITE

SUITE reason
   src/lib/reason-test.f
;SUITE

SUITE embed
   src/lib/embed-test.f
;SUITE

SUITE hashmap
   src/lib/hashmap-test.f
;SUITE

SUITE siphash
   src/lib/siphash-test.f
;SUITE

SUITE array-helpers
   src/lib/array-test.f
;SUITE

SUITE number-arithmetic
   src/lib/number-arithmetic-test.f
;SUITE

SUITE map-stdlib
   src/lib/map-test.f
;SUITE

SUITE codegen-stdlib
   src/lib/codegen-test.f
;SUITE

SUITE unicode-casefold
   src/lib/unicode-test.f
;SUITE

SUITE unicode-nfc
   src/lib/unicode-nfc-test.f
;SUITE

SUITE collate
   src/lib/collate-test.f
;SUITE

SUITE collate-conformance
   src/lib/collate-conformance-test.f
;SUITE

SUITE unicode-class-exhaustive
   tools/unicode/class-verify-main.f
;SUITE

SUITE unicode-decompose-exhaustive
   tools/unicode/decompose-verify-main.f
;SUITE

SUITE unicode-compose-exhaustive
   tools/unicode/compose-verify-main.f
;SUITE

SUITE unicode-case-exhaustive
   tools/unicode/case-verify-main.f
;SUITE

SUITE unicode-script-exhaustive
   tools/unicode/script-verify-main.f
;SUITE

SUITE unicode-collate-exhaustive
   tools/unicode/collate-verify-main.f
;SUITE

SUITE unicode-table-growth
   tools/unicode/table-growth-test.f
;SUITE

TEST:SUITE encoding-exhaustive
   tools/encoding/verify-main.f
TEST:;SUITE

TEST:SUITE html-tables
   tools/html/generate-test.f
TEST:;SUITE

TEST:SUITE argv-stdlib-mocks
   src/lib/argv-test.f
;SUITE

SUITE test-stdlib
   src/lib/test/assert-test.f
   src/lib/test/mapped-test.f
   src/lib/test/stderr-test.f
   src/lib/test/subject-test.f
   src/lib/test/suite-test.f
;SUITE

SUITE date-helpers
   tools/stdlib-date-test.f
;SUITE

SUITE date-zone
   src/lib/date-zone-test.f
;SUITE

SUITE country
   src/lib/country-test.f
;SUITE

SUITE memory
   src/lib/memory-test.f
   src/lib/arena-test.f
   test/memory-hook.f
   test/memory-profile.f
;SUITE

SUITE tail-pure-fixtures
   src/lib/json-write-test.f
   src/lib/json-read-test.f
   src/lib/json-pointer-test.f
   src/lib/jsonl-test.f
   src/lib/number-test.f
   src/lib/vector-test.f
   src/lib/elf32-test.f
   src/lib/fs-test.f
   tools/asm-src-test.f
   tools/image-bytes-test.f
;SUITE

SUITE tsv
   src/lib/tsv-test.f
;SUITE

SUITE markdown
   src/lib/markdown-test.f
;SUITE

SUITE json-value
   src/lib/json-value-test.f
   src/lib/json-written-test.f
;SUITE

SUITE json-feed
   src/lib/json-feed-test.f
;SUITE

SUITE byte-buffer
   src/lib/byte-buffer-test.f
;SUITE

SUITE xml-byte-edits
   src/lib/xml-test.f
   src/lib/byte-edit-test.f
   src/lib/xml-roundtrip-test.f
   src/lib/xml-source-test.f
;SUITE

SUITE stdlib-source-default
   src/lib/source-test.f
;SUITE

SUITE source-lex
   src/lib/source-lex-test.f
   src/lib/word-docs-test.f
;SUITE

SUITE locate
   test/locate-test.f
;SUITE

SUITE stdlib-process-fixtures
   tools/hb-cli-contracts-test.f
   src/lib/process-test.f
   src/lib/process-command-test.f
   src/lib/power-test.f
;SUITE

SUITE seal
   test/seal.f
;SUITE

SUITE pointer-storage
   test/pointer-storage-test.f
;SUITE

SUITE ptr-elem
   test/ptr-elem-test.f
;SUITE

SUITE typed-storage
   test/typed-storage-test.f
;SUITE

SUITE typed-storage-structural
   test/typed-storage-structural-test.f
;SUITE

SUITE storage-binding
   test/storage-binding-e2e.f
;SUITE

SUITE c2-records-source
   test/c2-records-program.f
   test/c2-records-rejections.f
   test/c2-records-lifecycle.f
   test/c2-records-scopes.f
;SUITE

SUITE c2-view-record-source
   test/c2-view-record-source.f
   test/c2-view-record-rejections.f
;SUITE

SUITE c2-bytes-rejections
   test/c2-bytes-rejections.f
;SUITE

SUITE c2-read-effects
   test/c2-read-effects.f
;SUITE

SUITE c2-mut-view
   test/c2-mut-view.f
;SUITE

SUITE c2-mut-records
   test/c2-mut-records.f
;SUITE

SUITE c2-loan-checker
   test/c2-loan-checker-positive.f
   test/c2-loan-checker-region.f
   test/c2-loan-checker-rejection.f
;SUITE

SUITE c2-memory-runtime
   test/c2-memory-runtime.f
;SUITE

SUITE c2-memory-source
   test/c2-memory-native-boundary.f
   test/c2-memory-program.f
   test/c2-init-program.f
   test/c2-memory-rejections.f
   test/c2-memory-scope-rejections.f
   test/c2-init-rejections.f
   test/c2-owner-producer-program.f
   test/c2-owner-producer-rejections.f
   test/c2-owner-dispose.f
   test/c2-forall-input-rejections.f
   test/c2-memory-entry.f
   test/c2-field-loan-kind.f
   test/c2-field-loan-program.f
   test/c2-field-loan-rejections.f
   test/c2-field-loan-lifecycle.f
;SUITE

SUITE c2-view-record-mut
   test/c2-view-record-mut.f
;SUITE

SUITE certify-does-definer
   test/certify-does-definer.f
;SUITE

SUITE underdepth-gate
   test/underdepth-gate.f
;SUITE

SUITE top-row-storage
   test/top-row-storage-test.f
;SUITE

SUITE xt-effect
   test/xt-effect-test.f
;SUITE

SUITE xt-cell
   test/xt-cell-test.f
;SUITE

SUITE catch-stale
   test/catch-stale-suite.f
;SUITE

SUITE create-axiom
   test/create-axiom-test.f
   test/prim-row-test.f
;SUITE

SUITE ndict-binding
   test/ndict-binding.f
;SUITE

SUITE ndict-units
   test/ndict-units.f
;SUITE

SUITE engine-span-end
   test/engine-span-end.f
;SUITE

SUITE checker-soundness
   test/checker-soundness-suite.f
;SUITE

\ WS2: fast one-rule checker suite
SUITE checker-rules
   test/checker-rules-suite.f
;SUITE

SUITE code-space-bind
   test/code-space-bind-test.f
;SUITE

SUITE checker-reg-bind
   test/checker-reg-bind-test.f
;SUITE

SUITE alias-addr-does
   test/alias-addr-does-test.f
;SUITE

SUITE check-public-api
   test/check-public-api-test.f
;SUITE

SUITE checker-verify-pkg-scope
   test/checker-verify-pkg-scope.f
;SUITE

SUITE checker-dup-record
   test/checker-dup-record.f
;SUITE

SUITE checker-completion
   test/checker-completion.f
;SUITE

SUITE checker-dead-path
   test/checker-dead-path-suite.f
;SUITE

SUITE local-spelling
   test/local-spelling-suite.f
;SUITE

SUITE stdlib-standalone-load
   test/stdlib-standalone-load.f
;SUITE

SUITE definition-name
   test/definition-name.f
;SUITE

SUITE allot-text-cut
   test/allot-text-cut.f
;SUITE

SUITE load-rollback-types
   test/load-rollback-types.f
;SUITE

SUITE catch-frame
   test/catch-frame.f
;SUITE

SUITE engine-stack-wide
   test/engine-stack-wide.f
;SUITE

SUITE engine-stack-lifecycle
   test/engine-stack-lifecycle.f
;SUITE

SUITE engine-stack-debugger
   test/engine-stack-debugger.f
;SUITE

SUITE debugger-resume
   test/debugger-resume.f
;SUITE

SUITE stack-guard
   test/stack-guard.f
;SUITE

SUITE combinators
   test/combinators.f
;SUITE

SUITE int-convert
   test/int-convert.f
;SUITE

SUITE export-keyword-package
   test/export-package.f
;SUITE

SUITE using-import
   test/using-test.f
;SUITE

SUITE postpone-define
   test/postpone-define.f
;SUITE

SUITE entry-rec
   test/entry-rec.f
;SUITE

SUITE postpone-effect
   test/postpone-effect.f
;SUITE

\ Apart from postpone-define, whose file is also a build source: a definition
\ these cases reject gives data space back, which a build rejects.
SUITE postpone-reject
   test/postpone-reject.f
;SUITE

SUITE build-items
   test/build-items.f
;SUITE

\ The design seal: each test/policy case loaded sealed at tier 0, one child per
\ case; each child's line goes to stdout.
SUITE vocabulary
   src/lib/vocabulary-test.f
;SUITE

SUITE engine-private
   test/engine-private-test.f
;SUITE

SUITE package-names-rejection
   test/package-names-test.f
   test/package-names-image-test.f
;SUITE

SUITE load-reject-diag
   test/load-reject-diag-test.f
;SUITE

SUITE dictionary-full
   test/dictionary-full-test.f
;SUITE

SUITE load-argv-contract
   tools/load-argv-test.f
;SUITE

SUITE tmp-path
   test/tmp-path-test.f
;SUITE

SUITE number-types
   src/lib/number-types-test.f
;SUITE

SUITE span
   src/lib/span-test.f
;SUITE

SUITE fs-mutate
   src/lib/fs-mutate-test.f
   src/lib/fs-rename-noreplace-test.f
   src/lib/fs-exchange-test.f
;SUITE

\ Host failures come from an LD_PRELOAD shim of glibc's calls.
HB-TARGET-LINUX? [if]
SUITE fs-atomic-faults
   test/fs-atomic-faults.f
;SUITE
[then]

\ sd_notify(3) is Linux's: the cases bind unix datagram sockets, abstract ones too.
HB-TARGET-LINUX? [if]
SUITE systemd
   src/lib/systemd-test.f
;SUITE
[then]

\ The attribute calls are bound on the Linux kernel only, arm64 and x86-64.
HB-TARGET-LINUX? [if]
SUITE xattr
   src/lib/xattr-test.f
;SUITE
[then]

\ inotify is bound on the Linux kernel only.
HB-TARGET-LINUX? [if]
SUITE inotify
   src/lib/inotify-test.f
;SUITE
[then]

SUITE exit-hook
   test/exit-hook-test.f
;SUITE

SUITE build-out
   src/lib/build-out-test.f
;SUITE

SUITE fs-lock
   src/lib/fs-lock-test.f
;SUITE

\ Library DB, the copy-on-write store: its commit table against spec/Db.tla's,
\ Zen's tests of it, DB:BODY-RANGE's and DB:SERVE's, each E-PATH's stated
\ issue and what a stretch of its file still holds, each on its own private
\ directory, the old room's rule, no file, and the store after a power cut in
\ a commit (off Linux that file does nothing).
SUITE db
   src/lib/db-test.f
   src/lib/db-session-allocation-test.f
   src/lib/db-spill-test.f
   src/lib/db-property-test.f
   src/lib/db-body-range-test.f
   src/lib/db-body-form-test.f
   src/lib/db-put-stream-test.f
   src/lib/db-commit-wake-test.f
   src/lib/db-gc-test.f
   src/lib/db-generated-commit-test.f
   src/lib/db-compaction-test.f
   src/lib/db-dense-compaction-test.f
   src/lib/packed-array-test.f
   src/lib/packed-types-test.f
   src/lib/packed-column-test.f
   src/lib/db-pinned-point-test.f
   src/lib/db-serve-test.f
   src/lib/db-path-reason-test.f
   src/lib/db-page-check-test.f
   src/lib/db-old-test.f
   src/lib/db/room-test.f
   src/lib/db/stretch-test.f
   src/lib/db-crash-test.f
;SUITE

\ DB:SERVE's and DB:ATTACH's processes, and a local writer's spill, killed
\ and failed by strace's injection, and a writer's wait for another
\ process's lock read by strace and /proc, apart from the db suite as strace
\ and /proc are Linux's.
HB-TARGET-LINUX? [if]
SUITE db-serve-kill
   src/lib/db-serve-kill-test.f
   src/lib/db-lock-wait-test.f
;SUITE
[then]

\ DB:AWAIT-COMMIT woken by another process's commit, through inotify, which
\ is Linux's.
HB-TARGET-LINUX? [if]
SUITE db-commit-notice
   src/lib/db-commit-notice-test.f
;SUITE
[then]

SUITE os-cpu
   src/lib/os-cpu-test.f
;SUITE

\ getrlimit(2) and setrlimit(2) are POSIX's: Windows has no process limits.
HB-TARGET-MACOS? HB-TARGET-LINUX? or [if]
SUITE os-limit
   src/lib/os-limit-test.f
;SUITE
[then]

\ statx(2) is Linux's: birth time and subvolume of a file under TMPDIR.
HB-TARGET-LINUX? [if]
SUITE fs-statx
   src/lib/fs-statx-test.f
;SUITE
[then]

\ perf_event_open(2) is Linux's: a thread's instructions on every core PMU.
HB-TARGET-LINUX? [if]
SUITE perf
   src/lib/perf-test.f
;SUITE

SUITE xml-speed
   src/lib/xml-speed-test.f
;SUITE
[then]

SUITE fs-list
   src/lib/fs-list-test.f
   src/lib/fs-cause-test.f
;SUITE

SUITE fs-anchored
   test/fs-anchored-consumer.f
;SUITE

\ Raw serial streams over a pty pair: the loop supplies every wait.
SUITE serial
   src/lib/serial-test.f
;SUITE

\ XMODEM packets: bytes in and bytes out, no line.
SUITE xmodem
   src/lib/xmodem-test.f
;SUITE

\ XMODEM transfers over pty pairs: a task transfers, the main task is the peer.
SUITE serial-xmodem
   src/lib/serial-xmodem-test.f
;SUITE

\ IPv4 stream sockets: a listener task and a client in one process.
SUITE tcp4
   src/lib/net/tcp4-test.f
;SUITE

\ IPv4 datagrams: two loopback sockets in one process.
SUITE udp4
   src/lib/net/udp4-test.f
;SUITE

\ Unix datagrams: sockets at paths and, on Linux, abstract names.
SUITE udp
   src/lib/net/udp-test.f
;SUITE

\ Unix streams: one task binds, connects, accepts and reads its own peer's uid.
SUITE unix
   src/lib/net/unix-test.f
;SUITE

\ The RFC 6455 frame codec: bytes in and bytes out, no socket.
SUITE websocket-frame
   src/lib/net/ws-frame-test.f
;SUITE

\ SSE framing over arbitrary byte chunks, with no network dependency.
SUITE event-stream
   src/lib/net/event-stream-test.f
;SUITE

\ The process buffers are per task: a capturing task and a polling task at once.
SUITE process-tasks
   src/lib/process-task-test.f
;SUITE

SUITE process-argv
   src/lib/process-argv-test.f
;SUITE

SUITE process-cwd
   src/lib/process-cwd-test.f
;SUITE

SUITE process-env
   src/lib/process-env-test.f
   src/lib/process-command-case-test.f
;SUITE

\ A spawn request: arguments, environment, directory and descriptor map, spawned once.
SUITE spawn
   src/lib/spawn-test.f
;SUITE

\ A reaper kills what its pool spawned REAPED when the pool dies or stops it.
SUITE process-reaper
   src/lib/process-reaper-test.f
;SUITE

\ A tree walk the kernel rejects throws rather than reading the rejection as
\ nobody there, and one at a capture's early end leaves the capture its own
\ answer and names the walk's code. A walk ends every process of a tree that
\ spawns while it is stopped, and settles one that sleeps uninterruptibly.
SUITE process-tree
   src/lib/process-tree-test.f
;SUITE

\ One process's own CPU time rises with a spinning child within the wall time,
\ agrees with the kernel's report, and throws for a reaped pid.
SUITE process-cpu
   src/lib/process-cpu-test.f
;SUITE

SUITE hb-open-failure
   tools/hb-open-failure-test.f
;SUITE

SUITE realpath
   test/realpath-test.f
;SUITE

\ A file reserved, mapped read-write, stored through and synced reads back
\ through another descriptor; each failure answers its errno.
SUITE os-file-map
   test/os-file-map-test.f
;SUITE

SUITE source-root
   test/source-root-test.f
;SUITE

SUITE source-root-build
   test/source-root-build-test.f
;SUITE

SUITE deep-cwd
   test/deep-cwd-e2e.f
;SUITE

SUITE include-rejection
   test/include-rejection-e2e.f
;SUITE

SUITE argv-path
   test/argv-path-e2e.f
;SUITE

SUITE whole-source-read
   test/whole-source-read-test.f
;SUITE

SUITE name-length
   test/name-length-test.f
;SUITE

SUITE boot-relocation
   test/boot-relocation-e2e.f
;SUITE

SUITE install-e2e
   test/install-e2e.f
;SUITE

SUITE source-discovery
   tools/source-discovery-test.f
;SUITE

SUITE cast-negative
   test/cast-negative-suite.f
;SUITE

SUITE nominal-pointer
   test/nominal-pointer.f
;SUITE

SUITE pointer-view
   test/pointer-view.f
;SUITE

SUITE linear
   test/linear-suite.f
;SUITE

SUITE deftype
   test/deftype-suite.f
;SUITE

SUITE split-str
   test/split-str-test.f
;SUITE

SUITE closed-source
   test/closed-source-suite.f
;SUITE

SUITE engine
   test/engine-suite.f
   test/code-area-test.f
;SUITE

SUITE program-diagnostics
   test/program-diagnostics-test.f
;SUITE

SUITE diag-json-escape
   test/diag-json-escape.f
;SUITE

SUITE native-gate-debug
   test/gate-debug.f
;SUITE

SUITE profiler-index
   test/prof-index.f
;SUITE

SUITE profiler-rewind
   test/prof-rewind.f
;SUITE

SUITE perf-map-fixtures
   tools/perf-map-test.f
;SUITE

SUITE native-gate-dictionary
   test/gate-dictionary.f
;SUITE

SUITE type-layout-lower-pending
   test/type-layout-lower-pending.f
;SUITE

SUITE wide-typed-local-probe
   test/wide-typed-local-probe.f
;SUITE

SUITE layout-buffer
   test/layout-buffer.f
;SUITE

SUITE dynamic-buffer
   test/dynamic-buffer.f
;SUITE

SUITE arena
   test/arena.f
;SUITE

SUITE allocator
   src/lib/allocator-test.f
;SUITE

SUITE heap
   test/heap.f
   src/lib/heap-test.f
   test/heap-remote.f
;SUITE

SUITE dynamic-buffer-tasks
   test/dynamic-buffer-tasks.f
;SUITE

SUITE rejection-tasks
   test/rejection-tasks.f
;SUITE

SUITE layout-defer
   test/layout-defer.f
;SUITE

SUITE protection-span
   test/protection-span.f
;SUITE

SUITE code-window
   test/code-window.f
;SUITE

SUITE enum-decl
   test/enum-decl-suite.f
;SUITE

SUITE extent-product
   test/extent-product-test.f
;SUITE

\ A bin/hb of other sources stops a run before any suite, and a source changed
\ mid-build rejects the build; with such a bin/hb, --any-engine fails case one.
SUITE engine-sources
   test/engine-sources-test.f
;SUITE

\ hb-build stamps a program's FINGERPRINT and --program-version.
SUITE program-id
   test/program-id-test.f
;SUITE

\ The tools' buffers hold what they are given: zed-run and hb-build's bundle texts.
SUITE tool-buffers
   test/tool-buffers-test.f
;SUITE

\ A capture an overflow or a stop ends early leaves nothing its child started.
\ One that ends on the child's exit ends what still holds its pipes, and leaves
\ what does not.
SUITE capture-tree
   test/capture-tree-test.f
;SUITE

SUITE gate-pool
   test/gate-pool-test.f
;SUITE

SUITE require-cap
   test/require-cap-test.f
;SUITE

SUITE rigid-region
   test/rigid-region-suite.f
   test/rigid-region-inferred-e2e.f
;SUITE

SUITE structure-certify
   test/structure-certify-suite.f
;SUITE

SUITE structure-quotation-rollback
   test/structure-quotation-rollback.f
;SUITE

SUITE structure-decl
   test/structure-decl-suite.f
;SUITE

SUITE structure-mutual
   test/structure-mutual.f
;SUITE

SUITE type-ctor
   test/type-ctor-suite.f
;SUITE

SUITE type-decl
   test/type-decl-suite.f
;SUITE

SUITE c2-init-schema
   test/c2-init-schema.f
;SUITE

SUITE c2-init-accessors
   test/c2-init-accessor-rejections.f
;SUITE

SUITE c2-diagnostics
   test/c2-diagnostics.f
;SUITE

SUITE borrow-mark
   test/borrow-mark.f
;SUITE

SUITE borrow-mark-image
   test/borrow-mark-image-test.f
;SUITE

SUITE type-linear
   test/type-linear-suite.f
;SUITE

SUITE type-match
   test/type-match-suite.f
;SUITE

SUITE repl-line-rollback
   test/repl-line-rollback.f
;SUITE

\ The open-definition PTY fixture starts and reaps one engine child per case.
SUITE repl-open-definition
   test/repl-open-definition.f
;SUITE

SUITE dictionary-zero
   test/dictionary-zero.f
;SUITE

SUITE one-package
   test/one-package-test.f
;SUITE

SUITE spec-cites
   test/spec-cite-test.f
;SUITE

RUN

;using

s" PASS: native tests" type cr
