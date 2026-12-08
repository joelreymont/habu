\ arena.f — the ARENA definer.
\
\ `ARENA NAME t` declares two words that make zeroed records of `t` in an arena
\ the caller holds (src/lib/arena.f): NAME-NEW ( ^ARENA:arena -- ^t ) and
\ NAME-NEW-DISPOSE ( ^ARENA:arena [ ^t -- ] -- ^t ), whose action runs
\ once when the arena is reset or released. Each is a typed child whose body
\ calls its routine, NEW or NEW-DISPOSE, with the child's one data cell: the
\ declared type's width in bytes.

package ARENA-DECL

private

: NEW ( ^ARENA:arena ^n -- ^u8 ) @ ARENA:ALLOC drop ;

: NEW-DISPOSE ( ^ARENA:arena [ ^u8 -- ] ^n -- ^u8 )
   @ swap ARENA:ALLOC-DISPOSE drop ;

CAST: AS-ENTRY ( [ R -- S ] -- n )

EXPORT PROVIDED-XT:CHILD-RUN
EXPORT PROVIDED-XT:DEF-SEAL-NAME

\ Makes NAME+SFX of SHAPE over the routine's ENTRY, and lays its width cell.
: MAKE ( str str n n str n -- )
   {: name:str sfx:str shape:n entry:n type:str width:n :}
   name sfx LBUF:LBUF-SUFFIXED shape entry type CHILD-RUN drop
   width , ;

\ Whether neither of NAME's words is taken; a taken one is rejected at NAME.
: FREE? ( str -- bool )
   {: name:str :}
   name s" -NEW" LBUF:LBUF-SUFFIX-OK? dup 0= if exit then drop
   name s" -NEW-DISPOSE" LBUF:LBUF-SUFFIX-OK? ;

EXPORT CHECK:CHECKER-ARENA-INFO
EXPORT CHECK:CHECKER-LBUF-NAME-OK?
EXPORT CHECK:CHECKER-STORAGE-REJECT
EXPORT CHECK:CHECKER-DERIVED-TYPE-REJECT
EXPORT CHECK:INTRINSIC
EXPORT CHECK:INTRINSIC-DECLARATION
EXPORT CHECK:STG-NO-NAME

: RUN ( -- )
   SRCLOC:TOKEN$ >str {: run:str :}
   LBUF:STORAGE-LINE-TOKEN {: name:str :}
   name STR:LEN 0= if
      s" ARENA" run STG-NO-NAME CHECKER-STORAGE-REJECT exit
   then
   run name REJECTION:NOT-A-NAME
   LBUF:STORAGE-PARSE-TYPE {: type:str :}
   name CHECKER-LBUF-NAME-OK? 0= if exit then
   name DEF-SEAL-NAME
   name FREE? 0= if exit then
   type CHECKER-ARENA-INFO 0= if
      drop
      name s" -NEW" s" -NEW-DISPOSE" type
      CHECKER-DERIVED-TYPE-REJECT exit
   then {: width:n :}
   name s" -NEW" CHILD-ABI:ARENA-NEW ['] NEW AS-ENTRY
   type width MAKE
   name s" -NEW-DISPOSE" CHILD-ABI:ARENA-DISPOSE ['] NEW-DISPOSE AS-ENTRY
   type width MAKE ;

global

: ARENA ( -- ) RUN ;
INTRINSIC-DECLARATION INTRINSIC

;package
