\ A task reading a hostile document ends at TASK:HALT, not at the document's
\ end, and gives back what it held. Each reader asks for its own halt at a
\ known place, so no case depends on when a second thread runs.
require src/lib/pdf.f
require src/lib/pdf-text.f
require src/lib/pdf-font.f
require src/lib/pdf-graphics.f
require test/pdf-fixture.f
require src/lib/task.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/cursor.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-list.f
require src/lib/error.f
require src/lib/adt/result.f
require src/lib/test/assert.f

package PDF-HALT-TEST
private
1048576 constant STACK
TYPED-VARIABLE SOURCE str
TYPED-VARIABLE READER [ -- ]
variable ENDED
: STOP ( -- ) TASK:SELF TASK:HALT ;
: BODY ( -- ) READER @ execute 1 ENDED ! ;
: HALTED ( [ -- ] -- )
   {: reader :} reader READER ! 0 ENDED !
   STACK TASK:NEW {: task:^n :}
   ['] BODY task TASK:ACTIVATE
   task TASK:JOIN MATCH result
      ok OF drop false ENDOF err OF E-TASK-NO-RESULT = ENDOF
   ;MATCH TTRUE
   ENDED @ 0 T= task TASK:FREE ;

: EACH-PAGE ( [ ^PDF:index ^PDF:page ^ARENA:arena -- ] ^ARENA:arena -- )
   {: sink a:^ :} SOURCE @ a PDF:INDEX {: ix:^ :}
   ix [: ix swap a sink execute ;] PDF:PAGES-EACH drop ;
: WITH-INDEX ( [ ^PDF:index ^PDF:page ^ARENA:arena -- ] -- )
   {: sink :} ARENA:NEW {: a:^ :}
   [: sink a EACH-PAGE ;] [: a ARENA:RELEASE ;] finally ;
\ Flag 8 is a saved graphics state: a `q`, or the start of a Form.
: PAINTED ( ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- )
   {: path:^ style:^ ctm:PDF-GRAPHICS:matrix flags:n :} flags 8 = if STOP then ;
: PAINT-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena -- )
   drop [: 2drop 0 ;] [: 2drop drop 0.0 ;] [: PAINTED ;] PDF-TEXT:PAGE-EACH ;
: PAINT ( -- ) [: PAINT-PAGE ;] WITH-INDEX ;

: SHOWN ( ^PDF-TEXT:text-state ^PDF-FONT:fonts -- r )
   {: g:^ fonts:^ :} STOP
   fonts g PDF--TEXT-TEXT--STATE:FONT @ PDF-FONT:UNITS 2drop 0.0 ;
: FONT-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena -- )
   {: ix:^ p:^ a:^ :} ix p a PDF-FONT:OPEN {: fonts:^ :}
   [: ix p [: fonts PDF-FONT:RESOLVE ;] [: drop nip fonts SHOWN ;] PDF-TEXT:TEXT-EACH ;]
   [: fonts PDF-FONT:CLOSE ;] finally ;
: OPEN-FONT ( -- ) [: FONT-PAGE ;] WITH-INDEX ;

: SCAN-IN ( ^ARENA:arena -- )
   ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   SOURCE @ c CURSOR:INIT c PDF:TOKEN 2drop ;
: SCAN ( -- )
   STOP ARENA:NEW {: a:^ :} [: a SCAN-IN ;] [: a ARENA:RELEASE ;] finally ;

HB-TARGET-LINUX? [if]
variable DESCRIPTORS
128 BUFFER: STATM
: MAPPED ( -- n )
   s" /proc/self/statm" STATM 128 FS:READ-ALL {: len:n :}
   0 len 0 ?do STATM i + c@ dup 32 = if drop unloop exit then 48 - swap 10 * + loop ;
: HELD ( -- n n )
   0 DESCRIPTORS ! s" /proc/self/fd" [: drop 1 DESCRIPTORS +! ;] FS-LIST:EACH
   MAPPED DESCRIPTORS @ ;
[then]
HB-TARGET-LINUX? 0= [if]
: HELD ( -- n n ) 0 0 ;
[then]
\ The first runs fill the caches a process keeps: a task's stacks and the C
\ allocator's arena. A later one then adds no mapping and no descriptor.
: ENDS ( str [ -- ] -- )
   {: bytes:str reader :} bytes SOURCE !
   4 0 do reader HALTED loop HELD {: pages:n files:n :}
   8 0 do reader HALTED loop HELD files T= pages T= ;

: SPACES ( str n str ^ARENA:arena -- str )
   {: head:str n:n tail:str a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   head v VEC:APPEND n 0 ?do 32 >U8 v VEC:PUSH c! loop tail v VEC:APPEND v VEC:BYTES ;
: FONT-FILE ( -- str )
   HB-TARGET-MACOS? if s" /System/Library/Fonts/Supplemental/Arial.ttf" exit then
   s" /usr/share/fonts/truetype/dejavu/DejaVuSans.ttf" dup FS:FILE? if exit then
   drop s" /usr/share/fonts/TTF/DejaVuSans.ttf" ;
: CASES ( ^ARENA:arena -- )
   {: a:^ :}
   s" q" 262144 s" Q" a SPACES {: body:str :}
   2 0 do s" a page's contents of spaces" T-LABEL
      body s" " 0 i 0 a PDF-FIXTURE:CONTENT-DOCUMENT VEC:BYTES [: PAINT ;] ENDS loop
   s" Forms that each paint the next twice" T-LABEL
   10 a PDF-FIXTURE:FORM-TREE VEC:BYTES [: PAINT ;] ENDS
   s" a compressed embedded font" T-LABEL
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: font:^ :} FONT-FILE font FS:READ-FILE+ TTRUE
   font VEC:BYTES 32 s" /WinAnsiEncoding" s" BT /F1 10 Tf (A) Tj ET" s" " true a
   PDF-FIXTURE:SIMPLE-FONT-DOCUMENT VEC:BYTES [: OPEN-FONT ;] ENDS
   s" one long object" T-LABEL s" " 65536 s" 1" a SPACES [: SCAN ;] ENDS
   T-LABEL-CLEAR ;
: RUN ( -- ) ARENA:NEW {: a:^ :} [: a CASES ;] [: a ARENA:RELEASE ;] finally T-REPORT ;
RUN
;package
