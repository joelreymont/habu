# Bootstrap

How `hb` builds `hb`, and how a missing or broken `bin/hb` is recovered.

## How hb builds hb

`hb --load tools/hb-build.f -- --engine -o <out>` builds this tree's hb inside
the running hb and writes it, with its `.map`, to `<out>`, and the
[bundle directory](#bundle-directory)'s files for the target beside it, none
for macOS
(tools/hb-build-core.f). The build is a cross-build for the running
machine: the target is data the build writes, never a slice of the
running hb's memory. The text of its start-up files, its kernel and its layout
come from the tree, but which files it loads, and in what order, are the
running hb's, which carries the build command. A kernel build first compiles
the tree's src/arch/arm64/kernel-object.f and makes a kernel object in memory,
which the build then links. A native POSIX installation makes the host's
stripped and engine kernel products once, after freezing the installed source
files. The same installed executable can link these products while their
recorded inputs hold. A mutable source tree, a changed input or a cross-target
build uses the same kernel producer. A copied or restored generation with a
changed executable identity also uses that producer. A missing or damaged
installed product is rejected. The executable installed is the candidate's
bytes; its generation-specific kernel products are produced after copying
and freezing its sources, not copied from the candidate. An engine build takes at most 5 minutes; one
that runs past it has a defect to root-cause, never a longer limit.

Build from the tree's root: a build opens its boot files under the working
directory and rejects one outside the engine root. Builds write their objects
under the out root (src/lib/build-out.f), in a directory named by the
building hb's stamp (src/lib/engine-id.f KEY$), so two hb never share an
object.

No route builds hb without an hb. T0 builds Linux x86-64 with
`--target linux-x86-64`; an ARM host can emit the initial executable, which is
then qualified on x86-64.

## Recovery

A trusted native hb of the same OS and machine (a seed release asset, or a
copy from a trusted checkout) rebuilds `bin/hb` from the checkout:

```sh
HABU_SEED_SHA256=<hex> /path/to/trusted-hb --load tools/seed-main.f \
  -- /path/to/trusted-hb
```

`HABU_SEED_SHA256`, when set, pins the trusted hb's digest. `tools/seed.f`
installs it as `bin/hb`, checks that it runs, and has it build `bin/hb` from
current source with `tools/hb-build.f -- --engine -o bin/hb`. That result is a
candidate, not a qualified target: run the
[convergence check](#convergence-check) from it, then
[qualify](#refresh-binhb) the converged hb before installing it.

The [seed-02d9d4f0](https://github.com/joelreymont/habu/releases/tag/seed-02d9d4f0)
release holds trusted seeds built from commit 02d9d4f0; each rebuilds that
commit's `bin/hb` to its own bytes. Make the machine's seed executable and run
the command above from the checkout's root with its digest:

| Asset | SHA-256 |
|---|---|
| `hb-linux-arm64` | `f19dca9ddde804ba71c7bf738b34e964801e27f23726c4ee032e9d83eac2cc5d` |
| `hb-linux-x86-64` | `6d14e22a861105fa60738430a0b7a24829c86e28f5c0c62a2af3970ce8272df9` |

A trusted hb too old to build the tree needs a [staged host](#staged-hosts).

An ARM host run by QEMU uses `-cpu neoverse-n1`: its 64-byte cache lines match
Habu's cache-maintenance stride. QEMU's default `max` CPU advertises 32-byte
lines, leaving alternate instruction-cache lines unflushed.

## Requirements

The full native suite has additional host requirements. On Linux its PTY
tests need working /dev/ptmx and /dev/pts. The database tests need the
host's PostgreSQL server, version 18 or newer, named by an entry
`[habu-test]` in ~/.pg_service.conf (host, port, a superuser and
`dbname=postgres`), whose pg_hba.conf has, before its other local lines,
`local all /^habu_test_[0-9]+_pw$ scram-sha-256` and after it a line that lets a
role with no password sign in (`local all all trust`); backends started under a
data limit (systemd's `LimitDATA=`), so a runaway statement fails out of memory
alone; and libpq 17 or newer for
native query cancellation. With libpq 16 the test dies
`error[E-FFI-DLSYM]: no C symbol 'PQcancelCreate' in 'libpq.so.5'`. The FONT test needs HarfBuzz 14.2 or newer, libharfbuzz and
libharfbuzz-vector, on the loader path (Ubuntu 24.04 ships 8.3), and on
Linux the Ubuntu font packages test/font-native.f's header names.
The raw PostScript PDF font path also needs HarfBuzz built with FreeType and
libfreetype.so.6 on Linux; its fixtures use the URW Base35 OTF and PFB faces.
Raw PostScript geometry is not yet supported on Windows.
The Wasm device suite needs wasm-tools and bun on PATH.
The SQLite test needs libsqlite3 3.37 or newer on the loader path.
The chrome test needs Google Chrome: google-chrome or google-chrome-stable on PATH, or on macOS Google Chrome in /Applications; or Chrome for Testing as chrome on PATH, on Linux ARM64 Playwright's build.
The chrome test's OPEN-SANDBOXED case and the clearance test run that Chrome
sandboxed: where the host restricts user namespaces (Ubuntu's
`kernel.apparmor_restrict_unprivileged_userns`), an AppArmor profile with
`userns` for its path must allow them.
The PNG test needs libpng16 (libpng16.so.16; on macOS Homebrew libpng's
libpng16.16.dylib) on the loader path.
The WEBP test needs libwebp 7 (libwebp.so.7; on macOS Homebrew webp's
libwebp.7.dylib) on the loader path.
The native raster test also needs Cairo 2 (libcairo.so.2; on macOS
Homebrew cairo) for its low-level image surfaces and paint operations.
The standard PDF faces require fonts-urw-base35 on Linux; the exact OTF files
are used from /usr/share/fonts/opentype/urw-base35. Include
src/lib/pdf-encoding-NOTICES.txt in the application bundle LICENSES directory.
The JPEG row codec needs libjpeg-turbo (Ubuntu's libjpeg-turbo8/libjpeg-dev)
and the small error/scanline ABI shim from tools/native/jpeg-rows.c.
On a Linux build host, build the shim for the host target and place it in
the same application bundle directory as the other origin libraries:

    cc -Wall -Wextra -Werror -fPIC -shared -O2 \
      -Wl,-soname,libhabu-jpeg-rows.so.1 tools/native/jpeg-rows.c -ljpeg \
      -o "$HOME/.local/opt/habu-bundle/linux-aarch64/libhabu-jpeg-rows.so.1"

Use the actual target directory name (linux-aarch64 or linux-x86-64)
rather than infer it from the engine version. Include Habu's MIT/Apache
license texts in the same target's LICENSES directory. The kernel dynamic
linker supplies libjpeg itself; hb-build copies the shim beside an
application that imports it, and the normal engine build/install carries
the host bundle. The codec refuses progressive or multiple-scan JPEGs
rather than allocate a whole-image coefficient store. Read the source
comment for the exact row ownership contract.
The HTML test needs libxml2 2.14 or newer (libxml2.so.16; on macOS Homebrew
libxml2's libxml2.16.dylib) on the loader path (Ubuntu 24.04 ships 2.9).
On Linux the TLS and HTTPC tests need mbedTLS 4 on the loader path
(libmbedtls.so.23, libmbedx509.so.9 and libtfpsacrypto.so.2) and openssl
on PATH for their loopback server; where the distribution ships an older
mbedTLS, build 4.x from source. The curl test needs the same openssl. The
curl and scrape-run tests need on Linux libcurl-impersonate 2.4.2
(libcurl-impersonate.so.4, from
lexiforest/curl-impersonate's release
`libcurl-impersonate-v2.4.2.<arch>-linux-gnu.tar.gz`, whose sha256 is
41ef1eabf946270ba55056f5e1505ce28728fc736371a6d1c8810ad6ad2c8dba on x86_64
and d89411f9dded53b817e6bd2d6e0b5b570487f2be418ecc9d97088404baebc9ae on
aarch64) on the loader path for
CURL:IMPERSONATE-INIT, which throws CURL:E-VERSION unless its curl is 8.23.0,
the version 2.4.2 carries. A program that never calls that word never loads it.

On Windows a program that requires src/lib/net/curl.f opens
`libcurl-x64.dll` from its own directory: libcurl on Windows' own TLS
(Schannel), built by the curl project's recipe, curl-for-win, and pinned by its
digest. A consumer ships the DLL beside its .exe with the licence texts the
[bundle directory](#bundle-directory) keeps for it. The pinned build:

| Item | Value |
|---|---|
| curl | 8.24.0, curl-for-win package 8.24.0_2 |
| curl-for-win commit | `38aaf3f9fb4235793e4ab5810b080ea58bc58f23` |
| Environment | `CW_CONFIG=main-werror-win-x64-ostls-noh3 CW_LLVM_MINGW_DL=1 CW_LLVM_MINGW_ONLY=1 CW_NOGET=libssh2`: Schannel only, no HTTP/3, no libssh2 |
| Toolchain | `llvm-mingw-20261215-ucrt-ubuntu-22.04-aarch64` (clang 23.1.8, mingw-w64 15.0.0) |
| Linked in | zlib-ng 2.3.3, zstd 1.6.0, brotli 1.2.1, libpsl 0.23.3 with the Public Suffix List of 2026-12-08, nghttp2 1.71.0 |
| File | `libcurl-x64.dll`, 1,722,880 bytes |
| SHA-256 | `af1f9d85a771a6932920a21b3d55290b45dab9c86b053f5796dbfea54f53e777` |

To rebuild it on an aarch64 Linux host with the tools curl-for-win's
`_ci-linux-debian.sh` installs (Python's pefile among them), clone
https://github.com/curl/curl-for-win, check out the commit and run
`CW_PKG_NODELETE=1 ./_build.sh` from the clone's root under the environment
above, which keeps the unpacked package; the recipe fetches the toolchain and
the sources. Compare `sha256sum
curl-8.24.0_2-win64-mingw-noh3/bin/libcurl-x64.dll` with the digest; the build is
reproducible: a clean build in another directory gives the same digest.

On Windows a program that requires src/lib/zlib.f opens `zlib1.dll` from its
own directory: upstream zlib built by its own `win32/Makefile.gcc` with the
toolchain curl's DLL pins, and pinned by its digest. A consumer ships the DLL
beside its .exe with the licence texts the
[bundle directory](#bundle-directory) keeps for it. The pinned build:

| Item | Value |
|---|---|
| zlib | 1.4 |
| Source | https://zlib.net/zlib-1.4.tar.xz, sha256 `4f11c512053d7bab8d9e9b89bde3575add3e4c50a383b42ef6cb837035fc5a7c`; check its signature, `zlib-1.4.tar.xz.asc`, against the zlib release key (https://madler.net/madler/pgp.html), fingerprint `5ED46A6721D365587791E2AA783FCD8E58BCAFBA` |
| Toolchain | `llvm-mingw-20261215-ucrt-ubuntu-22.04-aarch64` (clang 23.1.8, mingw-w64 15.0.0), whose release archive's sha256 is `8285046ceb5fb848bcdb8db2bdaef075725453b128ab339f8d4498140dd62eb5` |
| Linked in | the mingw-w64 runtime's DLL startup and compiler-rt's `___chkstk_ms` (its link map) |
| File | `zlib1.dll`, 99,328 bytes |
| SHA-256 | `c5daa0b34923fddade6fc858ac203c8812f2cfd5e8cd639ddc0ec93a004f547e` |

To rebuild it on an aarch64 Linux host, unpack the toolchain and the checked
source and, from the source's root with the toolchain's `bin/` first on PATH,
run

    make -f win32/Makefile.gcc PREFIX=x86_64-w64-mingw32- LDFLAGS=-Wl,--no-insert-timestamp zlib1.dll

and compare `sha256sum zlib1.dll` with the digest. Without
`--no-insert-timestamp` the linker stamps the build's time into the PE and
export headers; with it the build is reproducible: a clean build in another
directory gives the same digest.

On Linux a program that requires src/lib/net/curl.f opens `libcurl.so.4`
from its own directory: upstream curl 8.24.0 built against OpenSSL once, on
one host, and copied, byte-identical, to every host that builds Habu for that
target. The source is https://curl.se/download/curl-8.24.0.tar.xz,
whose sha256 is fc2186817a3966cc99567da5d7284bcd5ed0538d654a634f666ebeeeebe4b174;
check its signature, `curl-8.24.0.tar.xz.asc`, against the curl release key,
fingerprint `27EDEAF22F3ABCEB50DB9A125CC908FDB71E12C2`, before building. From
the unpacked source run

    ./configure --prefix=<dir> --with-openssl --with-nghttp2 --with-libpsl --with-libidn2 --with-zlib --with-brotli --with-zstd --without-libssh --without-libssh2 --disable-ldap --disable-ldaps --disable-static --with-ca-bundle=/etc/ssl/certs/ca-certificates.crt --with-ca-path=/etc/ssl/certs
    make && make install

The configure script fails when OpenSSL, nghttp2, libpsl, brotli or zstd is
missing but only warns for libidn2 and zlib. Check that
`<dir>/bin/curl --version` names `libcurl/8.24.0` with OpenSSL, zlib, brotli,
zstd, libidn2, libpsl and nghttp2. The library links those by their sonames
from the host it runs on, so the build host is one whose sonames every host
of the target has: the `linux-aarch64` build was made on spark against
OpenSSL 3.0.13, since every such host has its libssl.so.3, while a build
against neubau's libssl.so.4 fails to load on spark. The build is not
byte-reproducible: the source digest and the version check, CURL:E-VERSION
at the first CURL:INIT when the library opened is not 8.24.0, are the pin,
and the copy keeps the hosts alike. `<dir>/lib/libcurl.so.4.8.0` goes in the
[bundle directory](#bundle-directory) as `<bundle>/linux-aarch64/libcurl.so.4`
(`linux-x86-64` on an x86-64 host), a link or a copy on the build host and a
copy on every other, and hb-build places it beside each program. A consumer
ships it beside its program with the licence text the bundle directory keeps
for it.

On macOS a program that requires src/lib/net/curl.f opens the system's
libcurl, `VERSIONED-LIBRARY curl 4`, wherever the loader finds it, unpinned
and unchecked, under curl.f's system class, which keeps the rules older
releases need; hb-build places no libcurl beside a macOS program or engine.
No libcurl build for macOS is pinned: none has been built and qualified on a
Mac.

On Linux every test that opens libcurl needs the host target's
`libcurl.so.4` in the bundle directory.

On Linux the secret-linux test needs dbus-daemon, gnome-keyring-daemon,
gdbus and secret-tool on PATH.
On macOS the library tests use Homebrew openssl@3 and libpq;
SVG/PDF checks also need librsvg, qpdf and Poppler.
The FFI test compiles its struct-by-value fixture library with /usr/bin/cc.
Keg-only postgresql@18 needs its bin directory on PATH.

On Windows the library tests open the MinGW-w64 (MSYS2 mingw-w64-x86_64) DLLs
their library files name, which Habu does not ship, from the program's
directory or PATH; the curl test opens the pinned `libcurl-x64.dll` above,
beside hb.exe; the SQLite test opens winsqlite3.dll from System32.

## Bundle directory

A program that declares a library as `LIBRARY $ORIGIN/<file>` opens that file
from its own directory, on every target, and from nowhere else
(src/lib/ffi-abi.f, ORIGIN$). `<file>` is a bare file name: LIBRARY rejects
one that is empty or holds `/` or `\` with E-FFI-SYNTAX. hb-build copies
each such file beside the program it writes, from the bundle directory
`--bundle DIR`, by default `$HOME/.local/opt/habu-bundle`, laid out by
target:

```text
<bundle>/<target>/<file>
```

`<target>` is the name `--target` takes: `linux-aarch64`, `linux-x86-64`,
`macos-aarch64` or `windows-x86-64`. The copy is read through any symbolic
link, so an output directory holds its own files.

A program's build for the running engine's own target, with no `--bundle` and
no `$HOME/.local/opt/habu-bundle/<target>`, takes the directory of the engine
instead, so a tree carried to another host builds with the files its engine's
build placed there. Of the `LICENSES/` beside the engine it takes the texts
its record, described below, names for the target, or every file when there is
no record, as in an installed tree. One directory serves the whole build: a
file it lacks fails the build and is looked for nowhere else.

A build of a program that declares an `$ORIGIN/` library needs the bundle's
file for its target and fails, naming the path, when it is missing, and places
the texts of the bundle's `LICENSES/` in `LICENSES/` beside its output; a build
of a program that declares none never reads the directory. An engine build
(`--engine`) places every file of `<bundle>/<target>/` beside the engine, and
the texts of its `LICENSES/` in `LICENSES/` there, since an engine runs
programs that may open any of them; a bundle with no directory for the target
places nothing, nor does a macOS engine build, since a macOS program opens the
system's libcurl ([Requirements](#requirements)). A bundle `LICENSES/` that is
not a directory of files, a text the record cannot name (`.habu-bundle`, or a
name holding `\` or LF), or, for an engine, an entry that is neither a file nor
`LICENSES/` fails the build before it writes its output.

`LICENSES/` beside the program may hold texts no bundle placed, so the build
keeps a record there, `LICENSES/.habu-bundle`: one line `<target> <name>`,
ended by LF, per text a build for `<target>` placed. A build for target T
removes `LICENSES/<name>`, only a regular file and never what a link
names, when the record has `T <name>`, T's bundle `LICENSES/` lacks `<name>`
and no line of another target names it. It then rewrites T's lines to name the
texts it places, keeping every other target's lines, each that target's claim
until its own next build, and copies the texts. A `LICENSES/` beside the
program that is not a directory, a record that is not a regular file, or a
non-empty record line that is not a target's name, a space and a bare file
name fails the build before it writes the program (tools/hb-build-lib.f,
HBB-RECORD-READ); a destination beside the program or in `LICENSES/` there
that is neither a regular file nor a link fails the build, naming the path,
before it writes the program (HBB-DEST?).
tools/install.f carries the candidate `bin/`'s copies of those files and
texts into the installed tree, so the installed hb opens what its candidate
opened; on macOS it carries none.

Each file is a pinned library's build, made by that library's recipe and
checked against its digest before it goes in:

| File | Target | Recipe |
|---|---|---|
| `libcurl-x64.dll` | `windows-x86-64` | the curl-for-win build under [Requirements](#requirements), its SHA-256 compared |
| `libcurl.so.4` | `linux-aarch64`, `linux-x86-64` | the upstream curl build under [Requirements](#requirements), its source's SHA-256 and signature checked |
| `zlib1.dll` | `windows-x86-64` | the upstream zlib build under [Requirements](#requirements), its source's SHA-256 and signature checked and its SHA-256 compared |

`<bundle>/<target>/LICENSES/` holds the licence texts of exactly the code its
files contain, one file per text, named `<project>-<file>`; hb-build places
them beside each program it builds with a bundle file, and a consumer ships
`LICENSES/` with the files it ships:

| Target | Texts |
|---|---|
| `linux-aarch64`, `linux-x86-64` | curl's `COPYING` from the 8.24.0 source: `libcurl.so.4` links its other libraries from the host |
| `windows-x86-64` | curl's `COPYING`, and those of the code the build links into the DLL statically (its link map): zlib-ng's `LICENSE.md`, brotli's `LICENSE`, zstd's `LICENSE` and `COPYING` (it is dual-licensed), nghttp2's `COPYING`, libpsl's `COPYING`, the Public Suffix List's `LICENSE`, the mingw-w64 runtime's `COPYING.MinGW-w64-runtime.txt`, named `mingw-w64-runtime-COPYING.txt` there, and LLVM's `LICENSE.TXT` for compiler-rt's builtins, the last two from the build's llvm-mingw toolchain; and zlib's `LICENSE` from the 1.4 source, named `zlib-LICENSE`, for `zlib1.dll`, whose link map adds only those last two |

## Convergence check

`tools/chain-run-build.f` builds generation 1 with a host, then each
generation with the one before while the last two differ, each by
`tools/hb-build.f -- --engine`, and passes when two successive generations
are the same image (CODESIGN:SAME-IMAGE?). Even generations go to the second
path and odd ones from 3 to the third, so both hold the converged image when
it passes; one still differing at generation 4 fails it:

    TMPDIR=$TMP bin/hb --load tools/chain-run-build.f -- bin/hb $TMP/g1 $TMP/g2 $TMP/g3 $TMP

Run it for changes to code generation, self-hosting or capture that can affect
successive output. Use a scratch directory outside the checkout for `$TMP`.
Every generation compiles the checkout's source, so
leave the tree unchanged until the tool exits.

A codegen change can first appear in generation two because generation one
was compiled by the old host. Compare successive targets, not an arbitrary
seed and target.

A build lays each run word from hb with hb's facts text (src/habu/linker.f
PROVIDED+), and code that EXPORTs PROVIDED-XT's copy derives its facts from
that text, so a facts change through k copied run words reaches its fixpoint at
generation k+2. The deepest chain is two: VARIABLE-RUN reaches CHILD-RUN's copy
through LBUF:TYPED-VARIABLE-NODE, so a change to CHILD-RUN's facts reaches the
callers of VARIABLE-RUN's copy, such as EFFECT:VARIABLE-OF, only in generation
3, which generation 4 repeats.

## Staged hosts

A change to the kernel, the start-up or the layout lands in one build unless it
raises where DATA starts, or changes the offset or the meaning of a cell tier 0's
code reads (`LOOPSP-CELL`): a build for hb's own target runs the tree's code in
hb's process, over hb's cells. One to what the running hb's compiler does with the
tree's code (code layout, records, wordlist numbering, the address list), a
body that calls a primitive its own change adds, a new primitive-spec atom code
(the running checker replays the tree's primitive entries and dies `checker: unknown
primitive-spec atom`), a built-in type family the tree's source names
(the running checker stops `unknown type`), a top-level `INTRINSIC` in a
package whose copy in the running hb takes no `EXPORT CHECK:INTRINSIC` (a build
runs hb's own word, which src/habu/interpreter.f HOST-WORD? looks up in hb's
copy of the open package, and stops E-UNDEFINED), a new intrinsic id the tree's
source tags a word with (the running checker cannot write that word's facts
text and stops `no facts text says the amended effect of`), a facts-text tag the running checker writes
and the tree no longer reads (the build rejects its own stored signatures,
E-BAD-STORED-SIGNATURE), a type-entry field the tree reads and the running hb
does not write (the running hb writes the image's type entries, and the engine
it builds reads their fields in order with no check, src/core/type-family.f
ER-READ, so it misreads every field from the missing one on), an existing atom code
given a new meaning (the running
checker replays the entries with the old meaning and says nothing), a step value
given a new meaning (the engine replays, by its tree's STEP-NEXT, the steps the
running hb wrote into its records, and faults where they disagree: STEP-BIND's
count of locals became BIND-VALUE's bits), a checker rule
the tree's code needs (the running checker rejects that code), or a tool that
calls a word hb carries (the linker) by a name or effect its own change gives
it, itself or through a file it requires that hb does not carry (a Unicode data
file needing a new UNICODE-TABLE word, required by way of process-command.f), a change to where the image writer puts what the tree's kernel reads,
such as the GOT's offset in the read-write tail (the link writes with the
running hb's writer, src/habu/link-data.f EMIT-IMAGE, while the kernel build
loads the tree's src/os/linux/elf.f), a change that makes compiled code rely
on a register that bodies the running hb lowered do not keep (the loop index
register), a removal of a primitive or grant the running checker's no-return
axioms name (the kernel build's open checks the tree's primitives against the
running hb's src/core/checker.f NORET-AXIOMS and stops at an axiom whose word
the tree lacks), or a change to which files a build loads or their order, needs a
stage: the tool itself runs the words hb carries
(outside a build, `require` of a file hb carries loads nothing), though inside
the build each `require` loads the tree's file (src/habu/linker.f
REQUIRE-FRESH). Build the stage first, from a revision that adds the change but
does not yet need it, with the running hb; then build the tree with that stage:

    jj workspace add --name stage -r <revision> "$TMP/stage"
    (cd "$TMP/stage" && TMPDIR="$TMP" hb --load tools/hb-build.f -- --engine -o "$TMP/stage-hb")
    TMPDIR="$TMP" "$TMP/stage-hb" --load tools/hb-build.f -- --engine -o "$OUT"

A change to the layout of a record's units trailer or of a copy word's steps
(the trailer's shape word, a call step's bytes) has no such revision, and
every builder must have it first, cross-builds included: build the host hb
from the tree twice, or with tools/chain-run-build.f, before building or
cross-building any target engine. The running hb writes every record's
trailer and steps into the image (src/compiler/native/publish.f
SHAPED-TRAILER, src/habu/link-band.f PLACE-UNITS and PLACE-STEPS) and the
tree's code in it reads them (src/compiler/native/dict.f UNIT-SHAPE,
STEP-NEXT), so a target engine an older hb built faults with E-MEMORY-FAULT
in CALL-ENTRY or STARTS? when it compiles a call to one of its own words: a
windows-x86-64 hb.exe so built faults loading src/lib/os-socket.f.

A build runs the code it loads on hb's main thread, so that code's task
variables and REJECTION's, FS's and OS-FILE's blocks are hb's own, at the
distances the build's claims give them below hb's AREA-CELL (src/lib/task.f
USER-NEXT); none of it reaches the image. A variable whose distance in the
build differs from hb's is one of hb's other variables: one a tree inserts,
removes, resizes or reorders before a claim of a file hb carries, a block whose
size the tree changes, and, in a program build, which claims the engine
library's variables in another order than hb's build (tools/hb-build-core.f
APP-BODY against ENGINE-BODY), any variable. A warm build does not replay a
value a file's top level stores in a task variable, so build-time code keeps no
task-variable state past the file that stored it.

A run word a definer calls (`EXPORT PROVIDED-XT:CHILD-RUN`) is hb's in a
build: the open lays its record from the running hb's own word
(src/habu/linker.f PROVIDED+). An hb whose linker has no entry for it lays none,
and the build stops at the first caller with
``E-EXPORT-UNDEFINED: cannot find word `PROVIDED-XT:CHILD-RUN` to export``:
build a stage from a revision that has the entry and no caller. So a new run
word, or one whose effect or facts change, is two commits: the first adds the
word and its entry (src/habu/link-band.f PROVIDED-NAME$ and PROVIDED-PKG$) under
a new name; the second, built with the first's engine, moves the callers.

A primitive moved from the global table into a package's private rows is two
commits that land together: the first adds the private rows beside the global
ones, the second drops the global ones. The first's engine cannot build its own
tree: src/habu/primitive-registry.f OWNED? matches a private row by its name
alone, so the global row's body is filed where no lookup searches and the build
stops `E-UNDEFINED` at the first caller. An hb older than the first builds the
second only through the first's engine, since src/habu/linker.f OWNED+ lays a
private primitive's record from the running hb's private wordlist.

The link rejects a kernel object the running hb cannot read
(src/habu/link-kernel.f READ). A change to the object's format needs a
stage that changes the reader before the tree changes the writer. READ also
rejects an object whose DATA-START is above hb's: the hb building
it sends a build's xt! and ptr-cell! stores into its header to the image only
below its own DATA start (src/habu/habu2.f ROUTE-HEADER).

Every native build types the primitives by the tree's entries, not by the
running hb's: the engine and program builds by the entries the kernel object
carries (src/habu/link-kernel.f STATE-PRIMS), the kernel build by the entries a
short link before it writes from the tree's src/habu/prims.f
(tools/hb-build-core.f PRIMS-BODY), so an entry may change its types in one build
and an engine carries the facts of a primitive its tree adds. A primitive with a
package entry is the exception: the link takes its record from the running hb's
kernel (src/habu/linker.f OWNED+), and a build whose hb lacks the primitive lays
no record for it, so the owner's first use or `EXPORT` of it binds whatever else
of that name is in scope, or is rejected as undefined. Build such a tree with an
hb that holds the primitive. A Wasm build by such an hb gives the owner package
the primitive's private record, so a library that still defines a word of that
name in the package is rejected, E-DUPLICATE-DEFINITION when it loads before
the package's seal and E-SEALED-PACKAGE after it: the commit that adds such a
primitive and the commit that moves its library onto it land together.
The short link checks prims.f and the start-up
files before it against the running hb's entries: a change to an entry those files
call needs a stage. An entry whose cells differ from the running hb's entry of that
name stops the build, since the tree's code runs on hb's body: give the new
cells to a new primitive first, build with it, then move the callers. The running hb's no-return
axioms each name a primitive (src/core/checker.f NORET-AXIOMS): a tree that
drops one needs a stage that drops the axiom first, or the build stops with
`checker: the kernel object has no record for <name>, which a no-return axiom
names`. A word a build runs from hb (src/habu/interpreter.f HOST-WORD?) is
looked up where the tree's binding of it comes from: a tree that moves such a
word to another package or section needs a stage whose hb holds it there, or
the build stops `E-UNDEFINED` at its first use; a moved `nominal-provider` or
`root-mover` runs the tree's copy instead.

A change in one commit that no revision can stage leaves a host whose hb
predates it unable to build the tree: a package renamed together with the owner
entries that name it makes an hb built before the rename reject
src/habu/interpreter.f with `E-UNDEFINED`. Seed that host with an engine a
current host cross-builds for it, such as `hb --load tools/hb-build.f --
--engine --target linux-aarch64 -o "$OUT"` for Linux arm64, copied there with
its `.map` and the bundle files hb-build placed beside it; it then builds the
tree as any trusted hb does. So does a change to a cell tier 0's code reads. A
host with no current peer cross-builds an engine for another target first,
which cross-builds this host's: a cross-build compiles what it runs apart from
what it makes.

## What the engine carries

tools/hb-build-core.f lists the source baked into hb. Loading a baked file by name does not reread edits from disk;
a native rebuild is needed to test those changes. Files outside that closure
load normally from disk. Use the convergence check for changes baked into the
engine.

The engine knows the files it carries by path only (`src/core/include.f`
REQUIRE-REG:ENGINE-PROVIDES?). Once the tree renames one that is not a start-up file, a
tool the previous engine runs that requires the new path loads the file a
second time and stops at its first definition (`E-DUPLICATE-DEFINITION`), and
an engine built from the tree stops at a `require` of the old path. While the
renamed file's bytes equal the old file's, build the first engine in three
steps; edit the file in a later change:
1. Run the previous engine with a one-line file, `s" <new path>" provided`,
   loaded before `tools/hb-build.f -- --engine -o $OUT`. Never install this
   engine: the next one differs from it.
2. On that engine, build again with `tools/hb-build.f -- --engine -o $OUT`.
3. On the step-2 engine, build once more; qualify and install it once
   CODESIGN:SAME-IMAGE? holds between it and the step-2 engine.

A tree that turns a primitive into a word of the same name in a baked file
stops the previous engine the same way: a program it runs that requires that
file loads it from disk and stops at the word (`E-DUPLICATE-DEFINITION`). Run
such programs on a candidate until the install.

A change that renames, splits or deletes a start-up file (one
src/habu/boot-files.f lists) stops the previous engine's build at
`include: cannot open <old path>`, since that engine's own list names the
files. Build the first engine with it from a copy of the tree that also holds
the old file as the previous revision has it, then take steps 2 and 3 in the
tree. Where the tree also requires the renamed file by its new path, point
those requires in the copy at the old path: the previous engine registers the
old path from its own list, and a second path to the same file loads it again
(`E-DUPLICATE-DEFINITION`).

A change that adds a start-up file stops the previous engine's build at
`E-UNDEFINED` for the file's first word used: that engine's own list does not
name the file. Build the first engine from a copy of the tree in which a
start-up file the list does name, loaded where the new one is, holds the new
file's text (moving that file's own text to the end of the one before it) and
no file requires the new one, then take steps 2 and 3 in the tree.

## Refresh `bin/hb`

After `bin/hb` exists, use it as the host for normal native builds. Build a
private hb with `TMPDIR=$TMP $HOST --load tools/hb-build.f -- --engine -o
$OUT` and qualify it: copy it, its `.map` and the bundle files and `LICENSES/`
hb-build placed beside it, as regular files, not symlinks, into `bin/` of a
private copy of its matching tree and run the test suite there
(test/AGENTS.md). The size report reads the `.map` beside the program
(tools/image-names.f), so copy the two together. Promote
the qualified hb to `bin/hb` only after the suite passes, with its `.map` and
the bundle files and `LICENSES/` hb-build placed beside it, by copying it beside
`bin/hb` and renaming it into place: a copy over `bin/hb` keeps the inode whose
code signature the kernel cached, and a later launch can die by SIGKILL, rc 137
(the kernel logs `load code signature error 2 for file "hb"`).

If the checkout's `bin/hb` is missing or too old to load current source, use a
trusted installed native engine as `HOST` and build from the checkout root
with the command above. Build a second target with `$OUT` as `HOST`; if those
bytes differ, build another generation until successive targets match. Keep
each output private, with its paired `.map` file and the bundle files and
`LICENSES/` hb-build placed beside it, and qualify the converged
target before promotion. A stale host can fail to compile an
application against newer source while still compiling the current engine.

## Stable local command

Keep the checkout's `bin/hb` for development and build candidates privately.
The one installed Habu is the tree the link `~/.local/lib/habu` names, with
the link `~/.local/bin/hb`, reading `../lib/habu/bin/hb`, pointing to its
`bin/hb`; the install makes both links, replacing whatever held their names.
A tree the link no longer names lasts only while a process runs it. Update it
by running `bin/hb --load tools/install.f` from the root of the tree that
passed its checks; the tool's header says what it writes. Ordinary
development does not require installation or publication. Where more than one
host installs, the sha256 of every file under each host's
`habu-bundle/<target>` ([Bundle directory](#bundle-directory)) must match
across them before any installs: a difference stops the install until the
bundles are identical.

A shell that changes into `~/.local/lib/habu` stays in the tree of that moment,
and an hb started there, by any name, reads that tree's sources, except a
command (a program file starting `#!`, below), which reads its engine's tree.
Run `./bin/hb` there, never `hb` or `~/.local/lib/habu/bin/hb`, whose engine
may be a newer tree's, and change into the link again before each run:
between runs nothing runs the tree, so an install may remove it.

Build and test candidates in a workspace or a temporary directory. An install
never waits for a client: a client that needs an older Habu keeps its own copy.

Zen's spec checks pin db.f words by hash, so a candidate runs them before
its install: from a Zen workspace at master@origin, with the candidate first
on `PATH` and its z3 named (Zen's docs/development.md, "Running the native
suite"), `hb --load test/run.f scripts/run.f -- --only spec.py`. A
candidate they reject is installed once Zen has re-pinned, as AGENTS.md rules
for every change to what another repository reads from Habu. lean-habu pins
Habu's words too: from a copy of lean-habu at its main,
`HB=<candidate>/bin/hb HABU_REPO=<candidate tree> bash test/check.sh`; a
candidate it rejects waits the same way for lean-habu's re-pin. lean-habu's
main follows Habu's master, so where it has re-pinned for a Habu commit the
candidate lacks, the check runs at lean-habu's last commit before that re-pin,
and the failure at its main lies only in the checks the re-pin changed.

A suite a qualifying host cannot run for something it lacks (perf and
xml-speed on pulsar, whose WSL2 kernel has no CPU counters) is recorded as not
run, with the test's own reason, never as a pass; the test keeps failing there,
and nothing is installed on a host to make it run without Joel.

Libraries loaded from source must match the installed engine. Relative paths
resolve by the source-root rule in [forth.md](forth.md#packages), so an
installed engine runs source-based tools from any directory that is not a Habu
tree:

```sh
~/.local/bin/hb --load /absolute/path/to/etch/etch.f
```

Inside a Habu tree, that tree is the root of a `--load` entry, so the tool
loads that tree's libraries. A tool run as a command, a file whose first line
starts `#!` (such as `#!/usr/bin/env hb`), loads its engine's libraries from
any directory, a Habu tree included.

Restart long-running source-loading tools against the updated installation.

On macOS every build signs its target with the team identity
(src/lib/codesign.f), and an install keeps that signature; a host without the
identity fails the build with `CODESIGN:E-IDENTITY`. The login keychain
partitions an item by its filer's team, so each build reads the items any other
build filed with at most one prompt per identifier.
