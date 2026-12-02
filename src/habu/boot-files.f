\ boot-files.f - the files every engine loads at startup below the checker, in
\ load order. A build walks this one list for the provide rows and the loads,
\ each phase projecting the rows of its parts.
\
\ A row is its part (the boot phase that loads it), its target kind and its
\ path. A row of an OS or architecture kind loads only on that kind's targets,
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
: ROW ( n n str -- )
   {: part:n kind:n s:str :}
   part ,  kind ,  s STR:LEN ,
   s STR:LEN 0 ?do s STR:DATA i + c@ c, loop
   align ;


\ FILL lays the rows down into ROWS. The path literals live in its body: a
\ top-level s" allots its copy at here, so inside ROWS each path would land
\ ahead of its own record.
: FILL ( -- )
   CHECKER COMMON s" src/core/exit-status.f" ROW
   CHECKER COMMON s" src/core/util.f" ROW
   CHECKER COMMON s" src/core/cell.f" ROW
   CHECKER COMMON s" src/core/pointer-storage.f" ROW
   CHECKER COMMON s" src/lib/string.f" ROW
   CHECKER COMMON s" src/core/arena-pages.f" ROW
   CHECKER COMMON s" src/core/engine-error.f" ROW
   CHECKER COMMON s" src/core/checker-owner-extension.f" ROW
   CHECKER COMMON s" src/core/checker-owner-abi.f" ROW
   CHECKER COMMON s" src/habu/boot-cells.f" ROW
   CHECKER COMMON s" src/habu/wl.f" ROW
   CHECKER COMMON s" src/habu/created-body-abi.f" ROW
   CHECKER COMMON s" src/habu/prims.f" ROW
   CHECKER COMMON s" src/core/does-clause.f" ROW
   CHECKER LINUX s" src/os/linux/target.f" ROW
   CHECKER MACOS s" src/os/macos/target.f" ROW
   CHECKER WINDOWS s" src/os/windows/target.f" ROW
   CHECKER WASM s" src/os/wasm/target.f" ROW
   CHECKER ARM64 s" src/arch/arm64/target.f" ROW
   CHECKER X64 s" src/arch/x86-64/target.f" ROW
   CHECKER WASM s" src/arch/wasm/target.f" ROW
   CHECKER COMMON s" src/core/path.f" ROW
   CHECKER LINUX s" src/os/fixed-layout.f" ROW
   CHECKER LINUX s" src/os/fixed-host-layout.f" ROW
   CHECKER MACOS s" src/os/macos/layout.f" ROW
   CHECKER WINDOWS s" src/os/fixed-layout.f" ROW
   CHECKER WINDOWS s" src/os/fixed-host-layout.f" ROW
   CHECKER COMMON s" src/habu/stack-abi.f" ROW
   \ WPROF reads STACK-ABI, and layout.f reads the target's DATA-SIZE.
   CHECKER WASM s" src/arch/wasm/profile.f" ROW
   CHECKER WASM s" src/os/wasm/layout.f" ROW
   CHECKER COMMON s" src/habu/layout.f" ROW
   CHECKER COMMON s" src/habu/fnv.f" ROW
   CHECKER COMMON s" src/core/rejection.f" ROW
   CHECKER COMMON s" src/core/arena-alloc.f" ROW
   CHECKER COMMON s" src/habu/intern-table.f" ROW
   CHECKER COMMON s" src/core/exec-vector.f" ROW
   CHECKER COMMON s" src/core/conditional.f" ROW
   CHECKER COMMON s" src/habu/escape.f" ROW
   CHECKER COMMON s" src/core/compile-reads.f" ROW
   CHECKER COMMON s" src/core/requires.f" ROW
   CHECKER COMMON s" src/core/checker.f" ROW
   CHECKER COMMON s" src/core/type-schema.f" ROW
   CHECKER COMMON s" src/core/roles.f" ROW
   CHECKER COMMON s" src/core/bytes.f" ROW
   CHECKER COMMON s" src/core/type-family.f" ROW
   CHECKER COMMON s" src/core/render.f" ROW
   CHECKER COMMON s" src/core/check-walk.f" ROW
   CHECKER COMMON s" src/core/sumtype.f" ROW
   CHECKER COMMON s" src/core/effect.f" ROW
   CHECKER COMMON s" src/habu/address-cells.f" ROW
   CHECKER COMMON s" src/core/layout-buffer.f" ROW
   CHECKER COMMON s" src/core/check-hook.f" ROW
   CHECKER COMMON s" src/core/operand-rows.f" ROW
   CHECKER COMMON s" src/core/call-window.f" ROW
   CHECKER COMMON s" src/core/generated-declaration.f" ROW
   DECL COMMON s" src/core/decl-event.f" ROW
   DECL COMMON s" src/core/structure-make.f" ROW
   DECL COMMON s" src/core/structure-decl.f" ROW
   DECL COMMON s" src/core/enum-decl.f" ROW
   DYNAMIC COMMON s" src/core/block-heap.f" ROW
   DYNAMIC COMMON s" src/core/dynamic-storage.f" ROW
   CORE COMMON s" src/os/env-base.f" ROW
   CORE COMMON s" src/core/include.f" ROW
   \ BEGIN-STRUCTURE records its declaration in include.f's SOURCE-ROOT.
   CORE COMMON s" src/core/structures.f" ROW
   CORE COMMON s" src/core/enums.f" ROW
   CORE COMMON s" src/core/combinators.f" ROW
   CORE COMMON s" src/habu/code-span.f" ROW
   CORE COMMON s" src/habu/xref.f" ROW
   CORE COMMON s" src/core/int-convert-retire.f" ROW
   CORE COMMON s" src/core/generated-declaration-dictionary.f" ROW
   CORE COMMON s" src/core/generated-declaration-protection.f" ROW
   CORE COMMON s" src/core/sumtype-front.f" ROW
   OWNER COMMON s" src/core/checker-owner-guard.f" ROW
   ARGV COMMON s" src/os/script-argv.f" ROW
   INTERNAL COMMON s" src/core/internal-mark.f" ROW
   TOPROW COMMON s" src/core/top-row.f" ROW
   BASELIB COMMON s" src/lib/prelude.f" ROW
   BASELIB COMMON s" src/lib/error.f" ROW
   RESTLIB COMMON s" src/lib/span.f" ROW
   RESTLIB COMMON s" src/core/sha256.f" ROW
   RESTLIB COMMON s" src/lib/adt/option.f" ROW
   RESTLIB COMMON s" src/lib/adt/nullable.f" ROW
   RESTLIB COMMON s" src/lib/num-types.f" ROW
   RESTLIB COMMON s" src/lib/num-arithmetic.f" ROW
   RESTLIB COMMON s" src/lib/string-option.f" ROW
   RESTLIB COMMON s" src/lib/memory.f" ROW
   RESTLIB COMMON s" src/lib/le.f" ROW
   RESTLIB COMMON s" src/lib/allocator.f" ROW
   RESTLIB COMMON s" src/lib/arena.f" ROW
   RESTLIB COMMON s" src/core/arena.f" ROW
   RESTLIB COMMON s" src/compiler/fixed-body.f" ROW
   RESTLIB COMMON s" src/lib/type/deftype.f" ROW ;


create ROWS FILL
here ROWS - constant ROWS-LEN

\ A record's fields, by its offset in ROWS.
: PART@ ( n -- n ) ROWS + @ ;
: KIND@ ( n -- n ) ROWS + 1 cells + @ ;


: PATH@ ( n -- str )
   {: off:n :}
   ROWS off + 3 cells +  ROWS off + 2 cells + @ >str ;


\ The offset of the record after the one at off: its path rounded up to a cell.
: NEXT ( n -- n )
   {: off:n :}
   ROWS off + 2 cells + @  1 cells 1 - +  1 cells negate and
   off + 3 cells + ;


: VISIT ( n n n [ n n str -- ] -- )
   {: idx:n off:n parts:n row :}
   off PART@ parts and 0 <> if idx off KIND@ off PATH@ row execute then ;


public

\ Call row with ( index kind path ) for each row whose part intersects parts,
\ in table order; index is the row's place in the whole table, from 0.
: EACH ( n [ n n str -- ] -- )
   {: parts:n row :}
   0 0 begin dup ROWS-LEN < while
      over over parts row VISIT
      NEXT swap 1 + swap
   repeat drop drop ;

;package
