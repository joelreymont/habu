\ code-dump-core.f - decode the exact live code span of a dictionary word.

HB-TARGET-ARM64? HB-TARGET-X86-64? or ?TARGET
require src/habu/boot-cells.f
require src/habu/code-bytes.f
require src/lib/fmt.f
require src/core/exit-status.f
require src/habu/layout.f

HB-TARGET-X86-64? [if] require tools/code-dump-x64.f [then]
HB-TARGET-ARM64? [if] require tools/code-dump-arm.f [then]

\ CLI: bin/hb --load tools/code-dump.f -- '<program>' WORD
\ Inline: <program> ' WORD CODE-DUMP:DECODE. A record supplies the terminal
\ address; a branch, early return or immediate byte that looks like RET does
\ not. The target's decoder (tools/code-dump-arm.f, tools/code-dump-x64.f)
\ reads one instruction per step.
package CODE-DUMP
private

: REC-FOR ( n -- ^n ) {: xt:n :}
   ndict@ 0 ?do
      i XREF-REC {: rec:^ :}
      rec XREF-RETIRED? 0=
      rec XREF-WORDLIST BOOT:NAMESPACE-WL <> and
      rec XREF-START xt = and if
         rec XREF-CODE-BYTES 0 > if rec unloop exit then
      then
   loop
   s" code-dump: no live record begins at this xt" EXIT-STATUS:NOINPUT die ;

: STEP ( str n -- n ) {: s:str pc:n :}
   pc FMT:.INT s" : " type
   s pc DUMP-DECODE:STEP cr ;

: WALK ( n str -- ) {: xt:n s:str :}
   0 begin dup s STR:LEN < while
      {: offset:n :}
      s STR:DATA offset + s STR:LEN offset - >str xt offset + STEP
      offset +
   repeat drop ;

: USAGE ( -- )
   s" usage: bin/hb --load tools/code-dump.f -- '<program>' WORD" EXIT-STATUS:USAGE die ;

public

: DECODE ( n -- ) {: xt:n :}
   xt REC-FOR XREF-CODE-BYTES {: bytes:n :}
   xt bytes CODE-BYTES:AT STR:DATA {: a:^ :}
   xt a bytes >str WALK ;


\ A name of the current wordlist, else as the source names it (`PKG:WORD` a
\ package's public word), else an owned primitive, which is in no wordlist a
\ source lookup searches.
: FIND-XT ( str -- n ) {: name:str :}
   name get-current XREF-FIND-WL dup MATCH nullable
      none OF drop name XREF-FIND ENDOF
      some OF drop ENDOF
   ;MATCH dup MATCH nullable
      none OF drop name OWNER-API-PRI-WID XREF-FIND-WL ENDOF
      some OF drop ENDOF
   ;MATCH MATCH nullable
      none OF s" code-dump: target word not found" EXIT-STATUS:NOINPUT die ENDOF
      some OF ENDOF
   ;MATCH XREF-START ;

\ Evaluates caller source through the real compiler before lookup. The program
\ defines words and leaves nothing: a text that leaves or takes cells is
\ rejected with a record and 70.
: LOAD-PROGRAM ( str -- )
   evaluate-closed ;

: MAIN ( -- )
   SCRIPT-ARGC 2 <> if USAGE then
   0 SCRIPT-ARGV$ LOAD-PROGRAM
   1 SCRIPT-ARGV$ FIND-XT DECODE ;

: AUTO ( -- )
   SCRIPT-ARGC 0 > if MAIN then ;

;package
