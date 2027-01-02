\ boot-files.f - the files every engine loads at startup below the checker, in
\ load order. A build walks this one list for the provide entries and the loads,
\ each phase projecting the files of its parts.
\
\ A record is its part (the boot phase that loads it), its target kind and its
\ path. A file of an OS or architecture kind loads only on that kind's targets,
\ but its path is still part of the list.
package BOOT-FILES
public

\ Target kinds: an OS (LINUX, MACOS, WINDOWS), an architecture (ARM64, X64),
\ or WASM, which is both Wasm's OS and its architecture.
0 constant COMMON
1 constant LINUX
2 constant MACOS
3 constant X64
4 constant WASM
5 constant WINDOWS
6 constant ARM64

\ Parts: one bit each, so a walk selects any set of them.
1 constant CHECKER
2 constant DECL
4 constant CORE
8 constant DYNAMIC
16 constant OWNER
64 constant ARGV
128 constant INTERNAL
256 constant TOPROW
512 constant BASELIB
1024 constant RESTLIB

private

\ A record is three cells - part, kind, path length - then the path bytes,
\ padded to a cell.
: FILE ( n n str -- )
   {: part:n kind:n s:str :}
   part ,  kind ,  s STR:LEN ,
   s STR:LEN 0 ?do s STR:DATA i + c@ c, loop
   align ;


\ FILL lays the records down into FILES. The path literals live in its body: a
\ top-level s" allots its copy at here, so inside FILES each path would land
\ ahead of its own record.
: FILL ( -- )
   CHECKER COMMON s" src/core/exit-status.f" FILE
   CHECKER COMMON s" src/core/util.f" FILE
   CHECKER COMMON s" src/lib/adt/nullable.f" FILE
   CHECKER COMMON s" src/core/cell.f" FILE
   CHECKER COMMON s" src/core/pointer-storage.f" FILE
   CHECKER COMMON s" src/lib/string.f" FILE
   CHECKER COMMON s" src/core/arena-pages.f" FILE
   CHECKER COMMON s" src/core/engine-error.f" FILE
   CHECKER COMMON s" src/core/checker-owner-extension.f" FILE
   CHECKER COMMON s" src/core/checker-owner-abi.f" FILE
   CHECKER COMMON s" src/habu/boot-cells.f" FILE
   CHECKER COMMON s" src/habu/wl.f" FILE
   CHECKER COMMON s" src/habu/created-body-abi.f" FILE
   CHECKER COMMON s" src/habu/prims.f" FILE
   CHECKER COMMON s" src/lib/prelude.f" FILE
   CHECKER COMMON s" src/lib/bignum.f" FILE
   CHECKER COMMON s" src/lib/f64-decimal.f" FILE
   CHECKER COMMON s" src/core/does-clause.f" FILE
   CHECKER LINUX s" src/os/linux/target.f" FILE
   CHECKER MACOS s" src/os/macos/target.f" FILE
   CHECKER WINDOWS s" src/os/windows/target.f" FILE
   CHECKER WASM s" src/os/wasm/target.f" FILE
   CHECKER ARM64 s" src/arch/arm64/target.f" FILE
   CHECKER X64 s" src/arch/x86-64/target.f" FILE
   CHECKER WASM s" src/arch/wasm/target.f" FILE
   CHECKER COMMON s" src/core/path.f" FILE
   CHECKER LINUX s" src/os/fixed-layout.f" FILE
   CHECKER LINUX s" src/os/fixed-host-layout.f" FILE
   CHECKER MACOS s" src/os/macos/layout.f" FILE
   CHECKER WINDOWS s" src/os/fixed-layout.f" FILE
   CHECKER WINDOWS s" src/os/fixed-host-layout.f" FILE
   CHECKER COMMON s" src/habu/stack-abi.f" FILE
   \ WPROF reads STACK-ABI, and layout.f reads the target's DATA-SIZE.
   CHECKER WASM s" src/arch/wasm/profile.f" FILE
   CHECKER WASM s" src/os/wasm/layout.f" FILE
   CHECKER COMMON s" src/habu/layout.f" FILE
   CHECKER COMMON s" src/core/srcloc.f" FILE
   CHECKER COMMON s" src/habu/code.f" FILE
   CHECKER COMMON s" src/habu/fnv.f" FILE
   CHECKER COMMON s" src/core/rejection.f" FILE
   CHECKER COMMON s" src/core/arena-alloc.f" FILE
   CHECKER COMMON s" src/core/numeral.f" FILE
   CHECKER COMMON s" src/habu/intern-table.f" FILE
   CHECKER COMMON s" src/core/exec-vector.f" FILE
   CHECKER COMMON s" src/core/conditional.f" FILE
   CHECKER COMMON s" src/habu/escape.f" FILE
   CHECKER COMMON s" src/core/compile-reads.f" FILE
   CHECKER COMMON s" src/core/requires.f" FILE
   CHECKER COMMON s" src/core/checker-decl.f" FILE
   CHECKER COMMON s" src/core/code-space.f" FILE
   CHECKER COMMON s" src/core/check/base.f" FILE
   CHECKER COMMON s" src/core/check/reg.f" FILE
   CHECKER COMMON s" src/core/check/term.f" FILE
   CHECKER COMMON s" src/core/check/number.f" FILE
   CHECKER COMMON s" src/core/check/nav.f" FILE
   CHECKER COMMON s" src/core/check/tokbuf.f" FILE
   CHECKER COMMON s" src/core/check/rec.f" FILE
   CHECKER COMMON s" src/core/checker.f" FILE
   CHECKER COMMON s" src/core/srcloc/late.f" FILE
   CHECKER COMMON s" src/core/check/preflight.f" FILE
   CHECKER COMMON s" src/core/type-schema.f" FILE
   CHECKER COMMON s" src/core/roles.f" FILE
   CHECKER COMMON s" src/core/bytes.f" FILE
   CHECKER COMMON s" src/core/type-family.f" FILE
   CHECKER COMMON s" src/core/render.f" FILE
   CHECKER COMMON s" src/core/check-walk.f" FILE
   CHECKER COMMON s" src/core/check/install.f" FILE
   CHECKER COMMON s" src/core/sumtype.f" FILE
   CHECKER COMMON s" src/core/effect.f" FILE
   CHECKER COMMON s" src/habu/address-cells.f" FILE
   CHECKER COMMON s" src/core/layout-buffer.f" FILE
   CHECKER COMMON s" src/core/check-hook.f" FILE
   CHECKER COMMON s" src/core/operand-rows.f" FILE
   CHECKER COMMON s" src/core/call-window.f" FILE
   CHECKER COMMON s" src/core/generated-declaration.f" FILE
   DECL COMMON s" src/core/decl-event.f" FILE
   DECL COMMON s" src/core/structure-make.f" FILE
   DECL COMMON s" src/core/structure-decl.f" FILE
   DECL COMMON s" src/core/enum-decl.f" FILE
   DYNAMIC COMMON s" src/core/block-heap.f" FILE
   DYNAMIC COMMON s" src/core/dynamic-storage.f" FILE
   CORE COMMON s" src/os/env-base.f" FILE
   CORE COMMON s" src/core/include.f" FILE
   \ BEGIN-STRUCTURE records its declaration in include.f's SOURCE-ROOT.
   CORE COMMON s" src/core/structures.f" FILE
   CORE COMMON s" src/core/enums.f" FILE
   CORE COMMON s" src/core/combinators.f" FILE
   CORE COMMON s" src/habu/code-span.f" FILE
   CORE COMMON s" src/habu/xref.f" FILE
   CORE COMMON s" src/core/int-convert-retire.f" FILE
   CORE COMMON s" src/core/generated-declaration-dictionary.f" FILE
   CORE COMMON s" src/core/generated-declaration-protection.f" FILE
   CORE COMMON s" src/core/sumtype-front.f" FILE
   OWNER COMMON s" src/core/checker-owner-guard.f" FILE
   ARGV COMMON s" src/os/script-argv.f" FILE
   INTERNAL COMMON s" src/core/internal-mark.f" FILE
   TOPROW COMMON s" src/core/top-row.f" FILE
   BASELIB COMMON s" src/lib/error.f" FILE
   RESTLIB COMMON s" src/lib/span.f" FILE
   RESTLIB COMMON s" src/core/sha256.f" FILE
   RESTLIB COMMON s" src/lib/adt/option.f" FILE
   RESTLIB COMMON s" src/lib/number/types.f" FILE
   RESTLIB COMMON s" src/lib/number/arithmetic.f" FILE
   RESTLIB COMMON s" src/lib/string-option.f" FILE
   RESTLIB COMMON s" src/lib/memory.f" FILE
   RESTLIB COMMON s" src/lib/le.f" FILE
   RESTLIB COMMON s" src/lib/allocator.f" FILE
   RESTLIB COMMON s" src/lib/arena.f" FILE
   RESTLIB COMMON s" src/core/arena.f" FILE
   RESTLIB COMMON s" src/compiler/fixed-body.f" FILE
   RESTLIB COMMON s" src/lib/type/deftype.f" FILE ;


create FILES FILL
here FILES - constant FILES-LEN

\ A record's fields, by its offset in FILES.
: PART@ ( n -- n ) FILES + @ ;
: KIND@ ( n -- n ) FILES + 1 cells + @ ;


: PATH@ ( n -- str )
   {: off:n :}
   FILES off + 3 cells +  FILES off + 2 cells + @ >str ;


\ The offset of the record after the one at off: its path rounded up to a cell.
: NEXT ( n -- n )
   {: off:n :}
   FILES off + 2 cells + @  1 cells 1 - +  1 cells negate and
   off + 3 cells + ;


: VISIT ( n n n [ n n str -- ] -- )
   {: idx:n off:n parts:n cb :}
   off PART@ parts and 0 <> if idx off KIND@ off PATH@ cb execute then ;


public

\ Call cb with ( index kind path ) for each file whose part intersects parts,
\ in table order; index is the file's place in the whole table, from 0.
: EACH ( n [ n n str -- ] -- )
   {: parts:n cb :}
   0 0 begin dup FILES-LEN < while
      over over parts cb VISIT
      NEXT swap 1 + swap
   repeat drop drop ;

;package
