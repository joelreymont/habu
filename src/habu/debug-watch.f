\ debug-watch.f - REPL watch cells shared by stepper.f and debug.f, which with
\ this file make package DEBUG. hb loads it in tools/hb-build-core.f
\ RUNTIME-FILES. The table lives in dictionary data; fixed DATA header cells
\ publish its address and count to the signal-safe breakpoint handler.

require src/core/exit-status.f

package DEBUG
EXPORT BOOT:data-base
EXPORT BOOT:ptr-cell!

8 constant BPW-MAX

\ The table stores DATA pointers, so it is declared storage;
\ its helper prints an address as its distance
\ from zero.
BPW-MAX TYPED-BUFFER BPW-TAB ^n
variable BPW-IDX
variable BPW-LAST

: BPW-PRINT-ADDR ( ^n -- )
   BYTE-VIEW NULL-PTR BYTE-VIEW - . ;

\ The cell holds the table's ADDRESS, so it is reached through `ptr-field`,
\ the declared pointer-cell door, not by reading a plain DATA offset: nothing
\ fetched straight out of a base address is an address. `ptr-cell!` marks it,
\ and while a build writes an hb it stores into that hb's header.
: BPW-BASE! ( -- )
   0 BPW-TAB  data-base BPWBASE-CELL + 0 ptr-field ptr-cell! ;

: BPW-N@ ( -- n )
   data-base BPWN-CELL + @ ;

: BPW-N! ( n -- )
   data-base BPWN-CELL + ! ;

: BPW-SLOT ( n -- ^^n )
   BPW-TAB ;

: BPW-FIND ( ^n -- n )
   {: addr:^ :}
   0 begin dup BPW-N@ < while
      dup BPW-SLOT @ addr = if exit then
      1+
   repeat
   drop -1 ;

public

: BPW-CLEAR ( -- )
   0 BPW-N! ;

: BPW+ ( ^n -- )
   {: addr:^ :}
   addr BPW-FIND 0 >= if exit then
   BPW-N@ BPW-MAX >= if s" bpw: table full" type EXIT-STATUS:FULL throw then
   addr BPW-N@ BPW-SLOT !
   BPW-N@ 1+ BPW-N! ;

: BPW- ( ^n -- )
   BPW-FIND dup 0 < if drop exit then
   BPW-IDX !
   BPW-N@ 1- BPW-LAST !
   BPW-LAST @ BPW-IDX @ <> if BPW-LAST @ BPW-SLOT @ BPW-IDX @ BPW-SLOT ! then
   BPW-LAST @ BPW-N! ;

: BPW. ( -- )
   0 begin dup BPW-N@ < while
      dup BPW-SLOT @ dup BPW-PRINT-ADDR @ .
      1+
   repeat drop ;

: BPW-INSTALL ( -- )
   BPW-BASE!
   BPW-CLEAR ;

BPW-INSTALL

;package
