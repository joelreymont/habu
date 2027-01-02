\ lsp-defs.f - the definitions and uses the open documents' last completed checks retained,
\ decoded once per check (DEFS-KEEP) and grouped by the file defining them, for tools/lsp-*.f.
\ A check that did not complete keeps what it read and looked for, no definition and no use,
\ and the one before it stays aside with its definitions.
\ Positions count through the bytes the check read: the checked document's text, an open
\ document's text for a file it holds, else the file on disk. The stamps and strings are the
\ store's own: a caller copies what it needs before the store keeps or drops another check.
\ STORAGE CLASS. PROCESS-GLOBAL: the store belongs to the server's one task.
\
\ A file the check reads again names each of its definitions again: each
\ reading adds a decl, but a record is added once, and a repeated line's
\ strings are dropped but those of its declaration's identity. A line that
\ declares a record's word again at its token, letters compared without case
\ as Habu compares names, is of another reading of the file, which declared
\ another word there: that record, and the line's own when it is new, stands
\ for several words from then on.

require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/span.f
require src/lib/uri.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/adt/option.f
require src/lib/json.f
require src/lib/fs.f
require tools/lsp-docs.f
require tools/lsp-line.f
require tools/lsp-text.f
require src/lib/json/value.f
require src/lib/json/write.f

package LSP-DEFS
using LSP-DOCS
using LSP-TEXT

public

0 constant CLASS-WORD
1 constant CLASS-CONSTANT
2 constant CLASS-STORAGE
3 constant CLASS-EXPORT
4 constant CLASS-CONSTRUCTOR

-2 constant PROBE                        \ the probe's slot, no document's

private

10 constant LF

0 constant VIS-GLOBAL
1 constant VIS-PRIVATE
2 constant VIS-PUBLIC

0 constant ST-UNSEEN                    \ no file visit for this group
1 constant ST-DOCUMENT                  \ bytes supplied by the editor
2 constant ST-DISK                      \ bytes acquired from disk
3 constant ST-UNUSABLE                  \ malformed or conflicting visits
4 constant ST-SUBJECT                   \ subject bytes before their owner is known
5 constant ST-MISSING                   \ no file there where a loader looked
6 constant ST-UNREAD                    \ a file there that the loader did not read
7 constant ST-SETTLED                   \ the same, in two checks running

\ A check's block: the slot of the document checked, its first group,
\ record, byte, use and decl, 1 while its positions are of the document's
\ current text, 1 when the check's verdict was verified, then for a check that
\ did not complete the offset and length in BYTES of the open documents' ids
\ and versions, length 0 for one that did.
0 constant B-SLOT
1 constant B-GROUP
2 constant B-REC
3 constant B-BYTE
4 constant B-USE
5 constant B-DECL
6 constant B-CURRENT
7 constant B-VERIFIED
8 constant B-OPENS
9 constant B-OPENS-U
10 constant BLOCK-CELLS

\ A group: 1 while another group for its file answers in its place, its
\ path's offset and length in BYTES, its URI's JSON string's, its first and
\ last records, 1 when its file is the one its check is of, then its source
\ kind, document supplier and version or disk metadata, and 1 when its check
\ did not complete.
0 constant G-OVER
1 constant G-PATH
2 constant G-PATH-U
3 constant G-URI
4 constant G-URI-U
5 constant G-FIRST
6 constant G-LAST
7 constant G-OWN
8 constant G-STAMP
9 constant G-VERSION
10 constant G-SIZE
11 constant G-MSEC
12 constant G-MNS
13 constant G-CSEC
14 constant G-CNS
15 constant G-SOURCE                    \ document slot supplying the bytes,
16 constant G-ID                        \ opening identity of that slot
17 constant G-MODE                      \ an unread file's mode
18 constant G-PART
19 constant GROUP-CELLS

\ A record: its group's next record, -1 after the last, its class, the line
\ and character its token starts at and ends at, its word's and package's
\ offsets and lengths in BYTES, the bytes its token starts and ends at, its
\ kind's and effect's offsets and lengths in BYTES, and 1 when it stands for
\ several words, then 1 when it is public.
0 constant R-NEXT
1 constant R-CLASS
2 constant R-LINE
3 constant R-CHAR
4 constant R-END-LINE
5 constant R-END-CHAR
6 constant R-WORD
7 constant R-WORD-U
8 constant R-PKG
9 constant R-PKG-U
10 constant R-START
11 constant R-END
12 constant R-KIND
13 constant R-KIND-U
14 constant R-EFF
15 constant R-EFF-U
16 constant R-SEVERAL
17 constant R-PUBLIC
18 constant REC-CELLS

\ A use: the bytes it starts and ends at, its check's group for its
\ declaration's file, the bytes its declaring token starts and ends at, its
\ declaration's identity: its visit, -1 for none, its name's and package's
\ offsets and lengths in BYTES, and its visibility; then its check's group
\ for the file it is in. A binding to a word without a source declaration has
\ group -1 and target bytes zero.
0 constant U-START
1 constant U-END
2 constant U-GROUP
3 constant U-TARGET
4 constant U-TARGET-END
5 constant U-VISIT
6 constant U-NAME
7 constant U-NAME-U
8 constant U-PKG
9 constant U-PKG-U
10 constant U-VIS
11 constant U-IN
12 constant USE-CELLS

\ A decl: its check's group for its declaration's file, the bytes its token
\ starts and ends at, its visit, -1 for none, its name's and package's
\ offsets and lengths in BYTES, and its visibility.
0 constant D-GROUP
1 constant D-START
2 constant D-END
3 constant D-VISIT
4 constant D-NAME
5 constant D-NAME-U
6 constant D-PKG
7 constant D-PKG-U
8 constant D-VIS
9 constant DECL-CELLS

DYNAMIC-BUFFER BLOCKS n                  \ the blocks, oldest first,
variable BLOCK-N
DYNAMIC-BUFFER GROUPS n                  \ their groups,
variable GROUP-N
DYNAMIC-BUFFER RECS n                    \ their records,
variable REC-N
DYNAMIC-BUFFER USES n                    \ their uses,
variable USE-N
DYNAMIC-BUFFER DECLS n                   \ their decls,
variable DECL-N
TYPED-VARIABLE BYTES ^VEC:vector<u8> SCRATCH-ONLY \ and the bytes these name

\ For each path the check looked at in vain, 1 when it is ST-SETTLED, and the
\ number of the next.
TYPED-VARIABLE SETTLED ^VEC:vector<n> SCRATCH-ONLY
variable UNREAD-I

TYPED-VARIABLE FILE-B ^VEC:vector<u8> SCRATCH-ONLY \ the line's file, decoded,
TYPED-VARIABLE IN-B ^VEC:vector<u8> SCRATCH-ONLY \ the file a use line's use is in,
variable CLASS-V                         \ its class,
variable WORD-AT                         \ its word's offset in BYTES,
variable WORD-U
variable PKG-AT                          \ its package's, 1 in PKG-OK when it states one,
variable PKG-U
variable PKG-OK
variable KIND-AT                         \ its kind's,
variable KIND-U
variable EFF-AT                          \ its effect's,
variable EFF-U
variable NAME-AT                         \ its declaration's name's,
variable NAME-U
variable STAMP-V                         \ source kind of this file visit,
variable SOURCE-V                        \ slot supplying document bytes,
variable VERSION-V                       \ the editor version when supplied,
variable SIZE-V                          \ and its disk metadata, when present
variable MSEC-V
variable MNS-V
variable CSEC-V
variable CNS-V
variable META-MASK
create PROBE-PATH PATH-CAP allot
variable PROBE-PATH-U
variable PROBE-SIZE
variable PROBE-MSEC
variable PROBE-MNS
variable PROBE-CSEC
variable PROBE-CNS
variable PROBE-DISK-VALID
variable PROBE-SOURCE                     \ slot of the probe's supplied subject
variable VISIT-V                         \ its declaration's visit, 0 for none,
variable VIS-V                           \ its visibility, -1 for none,
variable START-V                         \ its token's offsets,
variable END-V
variable TARGET-V                        \ a use's declaring token's,
variable TARGET-END-V
variable LINE-AT                         \ and where its strings start in BYTES
variable CUR-G                           \ the group positions count for, -1 for none
PATH-CAP 3 * 7 + constant URI-BYTES    \ file:// and each byte of a path escaped
create URI-BUF URI-BYTES SCRATCH-ALLOT
: URI-SPAN ( -- SPAN:span<u8> ) URI-BUF URI-BYTES SPAN:MAKE ;
TYPED-VARIABLE ESC-OUT ^VEC:vector<u8>
TYPED-VARIABLE ESC-W JSON:writer

: BLOCK@ ( n n -- n )  swap BLOCK-CELLS * + BLOCKS @ ;
: BLOCK! ( n n n -- )  swap BLOCK-CELLS * + BLOCKS ! ;
: GROUP@ ( n n -- n )  swap GROUP-CELLS * + GROUPS @ ;
: GROUP! ( n n n -- )  swap GROUP-CELLS * + GROUPS ! ;
: REC@ ( n n -- n )  swap REC-CELLS * + RECS @ ;
: REC! ( n n n -- )  swap REC-CELLS * + RECS ! ;
: USE@ ( n n -- n )  swap USE-CELLS * + USES @ ;
: USE! ( n n n -- )  swap USE-CELLS * + USES ! ;
: DECL@ ( n n -- n )  swap DECL-CELLS * + DECLS @ ;
: DECL! ( n n n -- )  swap DECL-CELLS * + DECLS ! ;

: BYTES-N ( -- n )  BYTES @ VEC:COUNT ;
: BYTE-AT ( n -- ^u8 )  BYTES @ VEC:BYTES STR:DATA + ;

: AT$ ( n n -- str )
   {: at:n u:n :}
   at BYTE-AT u >str ;

: PATH$ ( n -- str )  dup G-PATH GROUP@ swap G-PATH-U GROUP@ AT$ ;
: FILE$ ( -- str )  FILE-B @ VEC:BYTES ;
: IN$ ( -- str )  IN-B @ VEC:BYTES ;

: BYTES+ ( str -- n )
   BYTES-N {: at:n :}
   BYTES @ VEC:APPEND  at ;

\ The string decoded onto the end of BYTES: its offset and length there.
: STRING>BYTES ( JSON:value -- n n )
   {: v :}
   BYTES-N {: at:n :}
   v BYTES @ JSON:APPEND-STRING
   at  BYTES-N at - ;

: CLASS-OF ( JSON:value -- n )
   {: v :}
   v s" constant" JSON:STRING= if CLASS-CONSTANT exit then
   v s" storage" JSON:STRING= if CLASS-STORAGE exit then
   v s" export" JSON:STRING= if CLASS-EXPORT exit then
   v s" constructor" JSON:STRING= if CLASS-CONSTRUCTOR exit then
   CLASS-WORD ;

: VIS-OF ( JSON:value -- n )
   {: v :}
   v s" global" JSON:STRING= if VIS-GLOBAL exit then
   v s" private" JSON:STRING= if VIS-PRIVATE exit then
   v s" public" JSON:STRING= if VIS-PUBLIC exit then
   -1 ;

: SOURCE-OF ( JSON:value -- n )
   {: v :}
   v s" subject" JSON:STRING= if ST-SUBJECT exit then
   v s" document" JSON:STRING= if ST-DOCUMENT exit then
   v s" overlay" JSON:STRING= if ST-DOCUMENT exit then
   v s" disk" JSON:STRING= if ST-DISK exit then
   ST-UNUSABLE ;

\ An integer's value into the cell and its bit into META-MASK; any other
\ value is passed over.
: META! ( JSON:value ^n n -- )
   {: v cell:^ bit:n :}
   v JSON:INTEGER? 0= if exit then
   v JSON:>N cell !
   META-MASK @ bit or META-MASK ! ;

\ Whether the member of this name is of the line's identity, decoded into its
\ cells; an identity member of another type than its line states is passed
\ over.
: IDENTITY? ( JSON:value JSON:value -- bool )
   {: name v :}
   name s" class" JSON:STRING= if v CLASS-OF CLASS-V ! true exit then
   name s" word" JSON:STRING= if v STRING>BYTES WORD-U ! WORD-AT ! true exit then
   name s" package" JSON:STRING= if
      v JSON:STRING? if v STRING>BYTES PKG-U ! PKG-AT ! 1 PKG-OK ! then
      true exit
   then
   name s" kind" JSON:STRING= if v STRING>BYTES KIND-U ! KIND-AT ! true exit then
   name s" effect" JSON:STRING= if v STRING>BYTES EFF-U ! EFF-AT ! true exit then
   name s" decl_name" JSON:STRING= if
      v JSON:STRING? if v STRING>BYTES NAME-U ! NAME-AT ! then true exit
   then
   name s" decl_visit" JSON:STRING= if
      v JSON:INTEGER? if v JSON:>N VISIT-V ! then true exit
   then
   name s" visibility" JSON:STRING= if v VIS-OF VIS-V ! true exit then
   false ;

\ Whether the member of this name is of a file line's stamp, decoded into its
\ cells.
: STAMP? ( JSON:value JSON:value -- bool )
   {: name v :}
   name s" source" JSON:STRING= if v SOURCE-OF STAMP-V ! true exit then
   name s" size" JSON:STRING= if v SIZE-V 1 META! true exit then
   name s" mtime_sec" JSON:STRING= if v MSEC-V 2 META! true exit then
   name s" mtime_ns" JSON:STRING= if v MNS-V 4 META! true exit then
   name s" ctime_sec" JSON:STRING= if v CSEC-V 8 META! true exit then
   name s" ctime_ns" JSON:STRING= if v CNS-V 16 META! true exit then
   false ;

\ The member of this name decoded into the line's cells; one the store keeps
\ nothing of passed over.
: MEMBER ( JSON:value JSON:value -- )
   {: name v :}
   name v IDENTITY? if exit then
   name v STAMP? if exit then
   name s" file" JSON:STRING= if v FILE-B @ JSON:APPEND-STRING exit then
   name s" in" JSON:STRING= if v IN-B @ JSON:APPEND-STRING exit then
   name s" byte_start" JSON:STRING= if v JSON:>N START-V ! exit then
   name s" byte_end" JSON:STRING= if v JSON:>N END-V ! exit then
   name s" target_start" JSON:STRING= if v JSON:>N TARGET-V ! exit then
   name s" target_end" JSON:STRING= if v JSON:>N TARGET-END-V ! then ;

: DECODE ( str -- )
   {: s:str :}
   BYTES-N {: at:n :}
   at LINE-AT !
   CLASS-WORD CLASS-V !
   at WORD-AT !
   0 WORD-U !
   at PKG-AT !
   0 PKG-U !
   0 PKG-OK !
   at KIND-AT !
   0 KIND-U !
   at EFF-AT !
   0 EFF-U !
   at NAME-AT !
   0 NAME-U !
   ST-UNUSABLE STAMP-V !
   -1 SOURCE-V !
   0 VERSION-V !
   0 SIZE-V ! 0 MSEC-V ! 0 MNS-V ! 0 CSEC-V ! 0 CNS-V !
   0 META-MASK !
   0 VISIT-V !
   -1 VIS-V !
   FILE-B @ 0 VEC:RESIZE
   IN-B @ 0 VEC:RESIZE
   0 START-V !
   0 END-V !
   0 TARGET-V !
   0 TARGET-END-V !
   s JSON:PARSE [: MEMBER ;] JSON:EACH-MEMBER ;

: FOUND ( str -- option<n> )
   {: p:str :}
   CUR-G @ {: cur:n :}
   cur 0 >= if
      cur PATH$ p STR:= if cur OPTION:SOME exit then
   then
   GROUP-N @ BLOCK-N @ 1- B-GROUP BLOCK@ ?do
      i PATH$ p STR:= if i OPTION:SOME unloop exit then
   loop
   OPTION:NONE ;

: FILE-URI$ ( str -- str )
   URI-SPAN URI:PATH>FILE {: n:n :}
   URI-SPAN SPAN:$ STR:DATA n >str ;

public

\ The URI positions count at in the file at this path, another than the
\ checked document's own.
: DEP-URI$ ( str -- str )
   {: p:str :}
   p DOC-HOLDING MATCH option
      some OF DOC-URI$ ENDOF
      none OF p FILE-URI$ ENDOF
   ;MATCH ;

private

: URI-JSON ( str -- str )
   {: u:str :}
   ESC-W ESC-OUT @ JSON:OPEN
   u JSON:WRITE-STRING JSON:WRITTEN$ ;

: KEPT-SLOT ( -- n )  BLOCK-N @ 1- B-SLOT BLOCK@ ;

\ Whether the path is the file of the document the kept check is of, which
\ another open document may hold too.
: KEPT-FILE? ( str -- bool )
   KEPT-SLOT {: p:str slot:n :}
   slot 0 < if false exit then
   slot DOC-CANON$ p STR:= ;

\ A new group of this check's, for the file at this path, which does not lie
\ in BYTES, with no file visit yet: its index.
: GROUP+ ( str -- n )
   {: p:str :}
   GROUP-N @ {: g:n :}
   g 1+ GROUP-CELLS * GROUPS-RESERVE
   p KEPT-FILE? {: own:bool :}
   0 g G-OVER GROUP!
   ST-UNSEEN g G-STAMP GROUP!
   p BYTES+ g G-PATH GROUP!
   p STR:LEN g G-PATH-U GROUP!
   own if KEPT-SLOT DOC-URI$ else p DEP-URI$ then URI-JSON {: us:str :}
   us BYTES+ g G-URI GROUP!
   us STR:LEN g G-URI-U GROUP!
   -1 g G-FIRST GROUP!
   -1 g G-LAST GROUP!
   own if 1 else 0 then g G-OWN GROUP!
   0 g G-PART GROUP!
   1 GROUP-N +!
   g ;

: COUNT-IN ( n -- )
   {: g:n :}
   g G-OWN GROUP@ 0<> if KEPT-SLOT DOC-TEXT$ TEXT! g CUR-G ! exit then
   g PATH$ DOC-HOLDING MATCH option
      some OF DOC-TEXT$ TEXT! ENDOF
      none OF g PATH$ FILE-TEXT! ENDOF
   ;MATCH
   g CUR-G ! ;

\ The group of the file at this path, which does not lie in BYTES, made if
\ this check has none.
: GROUP-AT ( str -- n )
   {: p:str :}
   p FOUND MATCH option
      some OF ENDOF
      none OF p GROUP+ ENDOF
   ;MATCH ;

: FILE-GROUP ( -- n )  FILE$ GROUP-AT ;

: GROUP ( -- n )
   FILE-GROUP dup CUR-G @ <> if dup COUNT-IN then ;

\ The string whose offset and length the cells hold, moved down in BYTES to
\ offset TO, no more than its own, and its offset set to TO: the offset past it.
: BYTES-DOWN ( ^n ^n n -- n )
   {: at:^ u:^ to:n :}
   u @ 0 > if at @ BYTE-AT to BYTE-AT u @ BYTE-COPY then
   to at !
   to u @ + ;

\ The line's strings dropped but its identity's name and package, moved down
\ in order of offset so neither overwrites the other before it moves.
: IDS-DOWN ( -- )
   LINE-AT @
   NAME-AT @ PKG-AT @ < if
      NAME-AT NAME-U rot BYTES-DOWN PKG-AT PKG-U rot BYTES-DOWN
   else
      PKG-AT PKG-U rot BYTES-DOWN NAME-AT NAME-U rot BYTES-DOWN
   then
   BYTES @ swap VEC:RESIZE-N ;

\ The visit of the declaration the line states, -1 unless it states a whole
\ identity: a visit, a name, a package, empty for a global, and a
\ visibility.
: LINE-VISIT ( -- n )
   VISIT-V @ 0 > NAME-U @ 0 > and PKG-OK @ 0<> and VIS-V @ 0 >= and
   if VISIT-V @ else -1 then ;

: LINE-USE-VISIT ( -- n )
   VISIT-V @ -2 <= NAME-U @ 0 > and PKG-OK @ 0<> and VIS-V @ 0 >= and
   if VISIT-V @ else LINE-VISIT then ;

: DECL+ ( n -- )
   {: g:n :}
   DECL-N @ {: d:n :}
   d 1+ DECL-CELLS * DECLS-RESERVE
   g d D-GROUP DECL!
   START-V @ d D-START DECL!
   END-V @ d D-END DECL!
   LINE-VISIT d D-VISIT DECL!
   NAME-AT @ d D-NAME DECL!
   NAME-U @ d D-NAME-U DECL!
   PKG-AT @ d D-PKG DECL!
   PKG-U @ d D-PKG-U DECL!
   VIS-V @ d D-VIS DECL!
   1 DECL-N +! ;

: SAME? ( n -- bool )
   {: r:n :}
   r R-START REC@ START-V @ <> if false exit then
   r R-WORD REC@ r R-WORD-U REC@ AT$ WORD-AT @ WORD-U @ AT$ STR:= ;

: HOLDER ( n -- option<n> )
   G-FIRST GROUP@
   begin dup 0 >= while
      dup SAME? if OPTION:SOME exit then
      R-NEXT REC@
   repeat
   drop OPTION:NONE ;

: ALIKE? ( n -- bool )
   {: r:n :}
   r R-START REC@ START-V @ <> if false exit then
   r R-WORD REC@ r R-WORD-U REC@ AT$ WORD-AT @ WORD-U @ AT$ STR:=CI ;

: SEVERAL! ( n -- bool )
   false swap G-FIRST GROUP@
   begin dup 0 >= while
      dup ALIKE? if 1 over R-SEVERAL REC! nip true swap then
      R-NEXT REC@
   repeat
   drop ;

: REC+ ( n bool -- )
   {: g:n several:bool :}
   REC-N @ {: r:n :}
   r 1+ REC-CELLS * RECS-RESERVE
   -1 r R-NEXT REC!
   CLASS-V @ r R-CLASS REC!
   START-V @ {: from:n :}
   from r R-START REC!
   END-V @ r R-END REC!
   from LINE-CHARACTER r R-CHAR REC! r R-LINE REC!
   END-V @ from max LINE-CHARACTER r R-END-CHAR REC! r R-END-LINE REC!
   WORD-AT @ r R-WORD REC!
   WORD-U @ r R-WORD-U REC!
   PKG-AT @ r R-PKG REC!
   PKG-U @ r R-PKG-U REC!
   KIND-AT @ r R-KIND REC!
   KIND-U @ r R-KIND-U REC!
   EFF-AT @ r R-EFF REC!
   EFF-U @ r R-EFF-U REC!
   several if 1 else 0 then r R-SEVERAL REC!
   VIS-V @ VIS-PUBLIC = if 1 else 0 then r R-PUBLIC REC!
   g G-LAST GROUP@ {: last:n :}
   last 0 < if r g G-FIRST GROUP! else r last R-NEXT REC! then
   r g G-LAST GROUP!
   1 REC-N +! ;

: RECORD ( -- )
   GROUP {: g:n :}
   g SEVERAL! {: several:bool :}
   g HOLDER MATCH option
      some OF drop IDS-DOWN ENDOF
      none OF g several REC+ ENDOF
   ;MATCH
   g DECL+ ;

\ The line's decl, and no record: the strings the line decoded are dropped
\ but those of its declaration's identity, before a new group's are added.
: PROBE-DECL ( -- )
   IDS-DOWN
   FILE-GROUP DECL+ ;

\ A supplied file's version is the one held while the check ran: incoming
\ changes are queued until it returns. A disk subject's stamp comes from the
\ caller's read, which finished before its check was launched.
: SUBJECT-OWNER ( -- option<n> )
   KEPT-SLOT dup 0 >= if OPTION:SOME exit then
   drop PROBE-SOURCE @ dup 0 >= if OPTION:SOME else drop OPTION:NONE then ;

: LINE-SOURCE ( -- )
   STAMP-V @ ST-DOCUMENT = if FILE$ KEPT-FILE? if ST-SUBJECT STAMP-V ! then then
   STAMP-V @ ST-SUBJECT = if
      SUBJECT-OWNER MATCH option
         some OF
            dup SOURCE-V ! DOC-VERSION@ VERSION-V !
            ST-DOCUMENT STAMP-V !
         ENDOF
         none OF
            PROBE-DISK-VALID @ 0<> FILE$ PROBE-PATH PROBE-PATH-U @ >str STR:= and if
               ST-DISK STAMP-V !
               PROBE-SIZE @ SIZE-V ! PROBE-MSEC @ MSEC-V !
               PROBE-MNS @ MNS-V ! PROBE-CSEC @ CSEC-V ! PROBE-CNS @ CNS-V !
               31 META-MASK !
            else ST-UNUSABLE STAMP-V ! then
         ENDOF
      ;MATCH
      exit
   then
   STAMP-V @ ST-DOCUMENT = if
      FILE$ DOC-HOLDING MATCH option
         some OF dup SOURCE-V ! DOC-VERSION@ VERSION-V ! ENDOF
         none OF ST-UNUSABLE STAMP-V ! ENDOF
      ;MATCH
   then
   STAMP-V @ ST-DISK = META-MASK @ 31 <> and if ST-UNUSABLE STAMP-V ! then ;

: STAMP-SAME? ( n -- bool )
   {: g:n :}
   g G-STAMP GROUP@ STAMP-V @ <> if false exit then
   STAMP-V @ ST-DOCUMENT = if
      g G-SOURCE GROUP@ SOURCE-V @ =
      g G-ID GROUP@ SOURCE-V @ DOC-ID@ = and
      g G-VERSION GROUP@ VERSION-V @ = and exit
   then
   STAMP-V @ ST-DISK = if
      g G-SIZE GROUP@ SIZE-V @ =
      g G-MSEC GROUP@ MSEC-V @ = and
      g G-MNS GROUP@ MNS-V @ = and
      g G-CSEC GROUP@ CSEC-V @ = and
      g G-CNS GROUP@ CNS-V @ = and exit
   then
   false ;

: STAMP-KEEP ( n -- )
   {: g:n :}
   g G-STAMP GROUP@ ST-UNSEEN <> if
      g STAMP-SAME? 0= if ST-UNUSABLE g G-STAMP GROUP! then
      exit
   then
   STAMP-V @ g G-STAMP GROUP!
   SOURCE-V @ g G-SOURCE GROUP!
   SOURCE-V @ 0 >= if SOURCE-V @ DOC-ID@ else 0 then g G-ID GROUP!
   VERSION-V @ g G-VERSION GROUP!
   SIZE-V @ g G-SIZE GROUP!
   MSEC-V @ g G-MSEC GROUP!
   MNS-V @ g G-MNS GROUP!
   CSEC-V @ g G-CSEC GROUP!
   CNS-V @ g G-CNS GROUP! ;

: FILE-LINE ( -- )
   LINE-SOURCE
   BYTES @ LINE-AT @ VEC:RESIZE-N
   FILE$ GROUP-AT STAMP-KEEP ;

\ The line's use, last of this check's, with the identity of the
\ declaration it is bound to and the group of the file it is in: the strings
\ the line decoded are dropped but that identity's, before a new group's are
\ added.
: KEEP-USE ( -- )
   IDS-DOWN
   FILE$ STR:LEN 0= if -1 else FILE-GROUP then {: g:n :}
   IN$ GROUP-AT {: in:n :}
   USE-N @ {: u:n :}
   u 1+ USE-CELLS * USES-RESERVE
   START-V @ u U-START USE!
   END-V @ u U-END USE!
   g u U-GROUP USE!
   TARGET-V @ u U-TARGET USE!
   TARGET-END-V @ u U-TARGET-END USE!
   LINE-USE-VISIT u U-VISIT USE!
   NAME-AT @ u U-NAME USE!
   NAME-U @ u U-NAME-U USE!
   PKG-AT @ u U-PKG USE!
   PKG-U @ u U-PKG-U USE!
   VIS-V @ u U-VIS USE!
   in u U-IN USE!
   1 USE-N +! ;

: STEP ( str n [ -- ] -- n )
   {: s:str o:n xt :}
   s STR:DATA o + s STR:LEN o - >str LF STR:INDEX-OF MATCH option
      none OF s STR:LEN o - ENDOF
      some OF IDX>N ENDOF
   ;MATCH {: len:n :}
   s STR:DATA o + len >str DECODE
   xt execute
   o len + 1+ ;

: LINES ( str [ -- ] -- )
   {: s:str xt :}
   0 begin dup s STR:LEN < while s swap xt STEP repeat drop ;

: UNREAD? ( n -- bool )
   G-STAMP GROUP@ ST-MISSING >= ;

\ Whether the group's check read its file and completed, so that it says which
\ definitions the file holds.
: TELLS? ( n -- bool )
   {: g:n :}
   g G-PART GROUP@ 0<> if false exit then
   g UNREAD? 0= ;

\ Whether group H answers for its file in place of group G: the group of the
\ check of the document holding the file in place of another check's, which
\ read the file as that check found it, the text of the document open there
\ or else the bytes on disk; else the later group, which is a later check's.
: OUTRANKS? ( n n -- bool )
   {: h:n g:n :}
   h TELLS? 0= if false exit then
   h G-OWN GROUP@ g G-OWN GROUP@ {: ho:n go:n :}
   ho go <> if ho go > exit then
   h g > ;

: SUPERSEDED? ( n -- bool )
   {: g:n :}
   GROUP-N @ 0 ?do
      i g OUTRANKS? if
         i PATH$ g PATH$ STR:= if unloop true exit then
      then
   loop
   false ;

: SUPERSEDE ( -- )
   GROUP-N @ 0 ?do
      i SUPERSEDED? if 1 else 0 then i G-OVER GROUP!
   loop ;

: BLOCK-END ( n n n -- n )
   {: k:n f:n total:n :}
   k 1+ BLOCK-N @ < if k 1+ f BLOCK@ else total then ;

: CELLS-DOWN ( n n n [ n -- ^n ] -- )
   {: from:n to:n count:n xt :}
   count 0 ?do
      from i + xt execute @ to i + xt execute !
   loop ;

: REC-DOWN ( n n n -- )
   {: r:n dr:n dt:n :}
   r R-NEXT REC@ {: next:n :}
   next 0 >= if next dr - r R-NEXT REC! then
   r R-WORD REC@ dt - r R-WORD REC!
   r R-PKG REC@ dt - r R-PKG REC!
   r R-KIND REC@ dt - r R-KIND REC!
   r R-EFF REC@ dt - r R-EFF REC! ;

: GROUP-DOWN ( n n n -- )
   {: g:n dr:n dt:n :}
   g G-PATH GROUP@ dt - g G-PATH GROUP!
   g G-URI GROUP@ dt - g G-URI GROUP!
   g G-FIRST GROUP@ dr - g G-FIRST GROUP!
   g G-LAST GROUP@ dr - g G-LAST GROUP! ;

: DECL-DOWN ( n n n -- )
   {: d:n dg:n dt:n :}
   d D-GROUP DECL@ dg - d D-GROUP DECL!
   d D-NAME DECL@ dt - d D-NAME DECL!
   d D-PKG DECL@ dt - d D-PKG DECL! ;

: USE-DOWN ( n n n -- )
   {: u:n dg:n dt:n :}
   u U-GROUP USE@ dg - u U-GROUP USE!
   u U-IN USE@ dg - u U-IN USE!
   u U-NAME USE@ dt - u U-NAME USE!
   u U-PKG USE@ dt - u U-PKG USE! ;

: CUT-USES ( n -- )
   {: k:n :}
   k B-USE BLOCK@ {: u0:n :}
   k B-USE USE-N @ BLOCK-END u0 - {: du:n :}
   u0 du + USE-CELLS * u0 USE-CELLS * USE-N @ u0 - du - USE-CELLS *
   [: USES ;] CELLS-DOWN
   du negate USE-N +!
   BLOCK-N @ k 1+ ?do i B-USE BLOCK@ du - i B-USE BLOCK! loop ;

\ Block K's groups, records, decls, bytes and uses removed, and the block;
\ what follows them moved down and its offsets with it.
: REMOVE ( n -- )
   {: k:n :}
   k CUT-USES
   k B-GROUP BLOCK@ {: g0:n :}
   k B-REC BLOCK@ {: r0:n :}
   k B-BYTE BLOCK@ {: t0:n :}
   k B-USE BLOCK@ {: u0:n :}
   k B-DECL BLOCK@ {: d0:n :}
   k B-GROUP GROUP-N @ BLOCK-END g0 - {: dg:n :}
   k B-REC REC-N @ BLOCK-END r0 - {: dr:n :}
   k B-BYTE BYTES-N BLOCK-END t0 - {: dt:n :}
   k B-DECL DECL-N @ BLOCK-END d0 - {: dd:n :}
   g0 dg + GROUP-CELLS * g0 GROUP-CELLS * GROUP-N @ g0 - dg - GROUP-CELLS *
   [: GROUPS ;] CELLS-DOWN
   r0 dr + REC-CELLS * r0 REC-CELLS * REC-N @ r0 - dr - REC-CELLS *
   [: RECS ;] CELLS-DOWN
   d0 dd + DECL-CELLS * d0 DECL-CELLS * DECL-N @ d0 - dd - DECL-CELLS *
   [: DECLS ;] CELLS-DOWN
   BYTES-N t0 - dt - {: tail:n :}
   tail 0 > if t0 dt + BYTE-AT t0 BYTE-AT tail BYTE-COPY then
   dg negate GROUP-N +!
   dr negate REC-N +!
   dd negate DECL-N +!
   BYTES @ BYTES-N dt - VEC:RESIZE-N
   GROUP-N @ g0 ?do i dr dt GROUP-DOWN loop
   REC-N @ r0 ?do i dr dt REC-DOWN loop
   DECL-N @ d0 ?do i dg dt DECL-DOWN loop
   USE-N @ u0 ?do i dg dt USE-DOWN loop
   k 1+ BLOCK-CELLS * k BLOCK-CELLS * BLOCK-N @ k - 1- BLOCK-CELLS *
   [: BLOCKS ;] CELLS-DOWN
   -1 BLOCK-N +!
   BLOCK-N @ k ?do
      i B-GROUP BLOCK@ dg - i B-GROUP BLOCK!
      i B-REC BLOCK@ dr - i B-REC BLOCK!
      i B-DECL BLOCK@ dd - i B-DECL BLOCK!
      i B-BYTE BLOCK@ dt - i B-BYTE BLOCK!
      i B-OPENS BLOCK@ dt - i B-OPENS BLOCK!
   loop ;

: BLOCK-OF ( n -- option<n> )
   {: slot:n :}
   BLOCK-N @ 0 ?do
      i B-SLOT BLOCK@ slot = if i OPTION:SOME unloop exit then
   loop
   OPTION:NONE ;

: USE-ENDING ( n n -- option<n> )
   {: k:n at:n :}
   k B-USE USE-N @ BLOCK-END k B-USE BLOCK@ ?do
      i U-GROUP USE@ 0 >=
      i U-START USE@ at < and  i U-END USE@ at = and
      if i OPTION:SOME unloop exit then
   loop
   OPTION:NONE ;

: USE-HOLDING ( n n -- option<n> )
   {: k:n at:n :}
   k B-USE USE-N @ BLOCK-END k B-USE BLOCK@ ?do
      i U-GROUP USE@ 0 >=
      i U-START USE@ at <= and  i U-END USE@ at > and
      if i OPTION:SOME unloop exit then
   loop
   k at USE-ENDING ;

: BLOCK+ ( n bool -- )
   {: slot:n verified:bool :}
   BLOCK-N @ {: k:n :}
   k 1+ BLOCK-CELLS * BLOCKS-RESERVE
   slot k B-SLOT BLOCK!
   GROUP-N @ k B-GROUP BLOCK!
   REC-N @ k B-REC BLOCK!
   BYTES-N k B-BYTE BLOCK!
   USE-N @ k B-USE BLOCK!
   DECL-N @ k B-DECL BLOCK!
   1 k B-CURRENT BLOCK!
   verified if 1 else 0 then k B-VERIFIED BLOCK!
   BYTES-N k B-OPENS BLOCK!
   0 k B-OPENS-U BLOCK!
   1 BLOCK-N +!
   -1 CUR-G ! ;

\ The state of the file just asked about, as the group's.
: STAT! ( n -- )
   {: g:n :}
   FS:STAT-MODE@ g G-MODE GROUP!
   FS:STAT-SIZE@ g G-SIZE GROUP!
   FS:STAT-MTIME-SEC@ g G-MSEC GROUP!
   FS:STAT-MTIME-NS@ g G-MNS GROUP!
   FS:STAT-CTIME-SEC@ g G-CSEC GROUP!
   FS:STAT-CTIME-NS@ g G-CNS GROUP! ;

: STAT-SAME? ( n -- bool )
   {: g:n :}
   FS:STAT-SIZE@ g G-SIZE GROUP@ =
   FS:STAT-MTIME-SEC@ g G-MSEC GROUP@ = and
   FS:STAT-MTIME-NS@ g G-MNS GROUP@ = and
   FS:STAT-CTIME-SEC@ g G-CSEC GROUP@ = and
   FS:STAT-CTIME-NS@ g G-CNS GROUP@ = and ;

\ Whether the unread file is there as its group has it.
: UNREAD-SAME? ( n -- bool )
   {: g:n :}
   g PATH$ FS:TRY-STAT 0= if false exit then
   FS:STAT-MODE@ g G-MODE GROUP@ = g STAT-SAME? and ;

\ Whether block K's check did not read the file at this path, which is as it
\ was then.
: UNREAD-IN? ( str n -- bool )
   {: p:str k:n :}
   k B-GROUP GROUP-N @ BLOCK-END k B-GROUP BLOCK@ ?do
      i G-STAMP GROUP@ ST-UNREAD >= if
         i PATH$ p STR:= if i UNREAD-SAME? unloop exit then
      then
   loop
   false ;

\ Notes whether the document's check before this one, which the store still
\ keeps, did not read the file at this path either and found there what is there
\ now. Then this check's loader met that too. One check alone cannot say so, for
\ it takes the file's state after the loader looked.
: SETTLED+ ( str n -- )
   BLOCK-OF MATCH option
      some OF UNREAD-IN? ENDOF
      none OF drop false ENDOF
   ;MATCH
   if 1 else 0 then SETTLED @ VEC:PUSH ! ;

\ A path at which a loader looked for a file it did not read, with the file's
\ state now: one that came after the loader looked is there already.
: UNREAD-LINE ( str -- )
   GROUP-AT {: g:n :}
   SETTLED @ UNREAD-I @ VEC:AT @ {: settled:n :}
   1 UNREAD-I +!
   g PATH$ FS:TRY-STAT 0= if ST-MISSING g G-STAMP GROUP! exit then
   settled 0<> if ST-SETTLED else ST-UNREAD then g G-STAMP GROUP!
   g STAT! ;

\ Whether no file has come or changed there, on disk or in an open document.
: UNREAD-FRESH? ( n -- bool )
   {: g:n :}
   g PATH$ DOC-HOLDING MATCH option
      some OF drop false exit ENDOF
      none OF ENDOF
   ;MATCH
   g G-STAMP GROUP@ ST-MISSING = if g PATH$ FS:TRY-STAT 0= exit then
   g UNREAD-SAME? ;

: PARTIAL? ( n -- bool )  B-OPENS-U BLOCK@ 0<> ;

: OPEN$ ( n -- str )
   {: slot:n :}
   SB-RESET
   slot DOC-ID@ FMT:SB-INT s"  " SB-APPEND
   slot DOC-VERSION@ FMT:SB-INT s"  " SB-APPEND
   SB$ ;

: OPENS! ( n -- )
   {: k:n :}
   BYTES-N k B-OPENS BLOCK!
   DOC-SLOTS 0 ?do i DOC-LIVE? if i OPEN$ BYTES+ drop then loop
   BYTES-N k B-OPENS BLOCK@ - k B-OPENS-U BLOCK! ;

\ Whether the open documents are the ones OPENS! kept, with their texts.
: OPENS-SAME? ( n -- bool )
   {: k:n :}
   k B-OPENS BLOCK@ k B-OPENS-U BLOCK@ + {: end:n :}
   k B-OPENS BLOCK@
   DOC-SLOTS 0 ?do
      i DOC-LIVE? if
         i OPEN$ {: s:str :}
         dup s STR:LEN + end > if drop false unloop exit then
         dup s STR:LEN AT$ s STR:= 0= if drop false unloop exit then
         s STR:LEN +
      then
   loop
   end = ;

\ The newest block becomes a check that did not complete: it answers no position,
\ and hides no definition another check kept.
: PARTIAL! ( n -- )
   {: k:n :}
   0 k B-CURRENT BLOCK!
   k OPENS!
   GROUP-N @ k B-GROUP BLOCK@ ?do 1 i G-PART GROUP! loop ;

\ The slot number of the completed check kept aside for the document in this
\ slot once a later check did not complete; for the probe's, no block's.
: ASIDE ( n -- n )  -3 swap - ;

: REMOVE-OF ( n -- )
   BLOCK-OF MATCH option
      some OF REMOVE ENDOF
      none OF ENDOF
   ;MATCH ;

\ The document's completed check set aside, without its uses; an earlier
\ one that did not complete goes.
: SET-ASIDE ( n -- )
   {: slot:n :}
   slot BLOCK-OF MATCH option
      none OF ENDOF
      some OF
         {: k:n :}
         k PARTIAL? if k REMOVE exit then
         k CUT-USES
         slot ASIDE k B-SLOT BLOCK!
      ENDOF
   ;MATCH ;

public

: DEFS-PREPARE ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW BYTES !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW FILE-B !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW IN-B !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW SETTLED !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ESC-OUT !
   false PROBE-DISK-VALID ! ;

: DEFS-DROP ( n -- )
   {: slot:n :}
   BLOCK-N @ {: kept:n :}
   slot REMOVE-OF  slot ASIDE REMOVE-OF
   BLOCK-N @ kept <> if SUPERSEDE then ;

\ Removes the uses the last check of the document in this slot kept, and keeps
\ its definitions, whose positions are no longer of the document's text.
: DEFS-USES-DROP ( n -- )
   BLOCK-OF MATCH option
      some OF dup CUT-USES 0 swap B-CURRENT BLOCK! ENDOF
      none OF ENDOF
   ;MATCH ;

\ Keeps the check of the document in this slot, or for PROBE of the one a
\ completion asked about: the file, definition and use lines it wrote, the paths
\ it looked at in vain, each ended by LF, whether it completed, and whether its
\ verdict was verified. Of one that did not complete no definition and no use
\ is kept, and the definitions of the last that did stay.
: DEFS-KEEP ( str str str str n bool bool -- )
   {: fs:str s:str us:str unread:str slot:n complete:bool verified:bool :}
   SETTLED @ 0 VEC:RESIZE  0 UNREAD-I !
   unread [: slot SETTLED+ ;] LSP-LINE:EACH-LINE
   complete if slot DEFS-DROP else slot SET-ASIDE then
   slot verified BLOCK+
   BLOCK-N @ 1- {: k:n :}
   complete if s [: RECORD ;] LINES then
   fs [: FILE-LINE ;] LINES
   complete if us [: KEEP-USE ;] LINES then
   unread [: UNREAD-LINE ;] LSP-LINE:EACH-LINE
   complete 0= if k PARTIAL! then
   SUPERSEDE ;

\ Removes the probe, if the store keeps one. No group answered in another's
\ place for it, so none answers in another's place once it is gone.
: DEFS-UNPROBE ( -- )  PROBE REMOVE-OF ;

\ Keeps these file, definition and use lines of a completed check of a file,
\ of an open document's text or of the file on disk, whether its verdict
\ was verified and which slot supplied the subject (-1 for disk), as the
\ probe.
: DEFS-PROBE ( str str str bool n -- )
   {: fs:str s:str us:str verified:bool source:n :}
   DEFS-UNPROBE
   source PROBE-SOURCE !
   PROBE verified BLOCK+
   s [: PROBE-DECL ;] LINES
   fs [: FILE-LINE ;] LINES
   us [: KEEP-USE ;] LINES
   false PROBE-DISK-VALID ! ;

\ The metadata captured with a disk subject's bytes before a references
\ probe. The next probe consumes it.
: PROBE-DISK-STAMP! ( str n n n n n -- )
   {: path:str size:n msec:n mns:n csec:n cns:n :}
   path STR:LEN PATH-CAP > if E-PATH-RANGE throw then
   path STR:DATA PROBE-PATH path STR:LEN BYTE-COPY
   path STR:LEN PROBE-PATH-U !
   size PROBE-SIZE ! msec PROBE-MSEC ! mns PROBE-MNS !
   csec PROBE-CSEC ! cns PROBE-CNS !
   true PROBE-DISK-VALID ! ;

: PROBE-DISK-CLEAR ( -- )  false PROBE-DISK-VALID ! ;

: GROUP-OVER? ( n -- bool )  G-OVER GROUP@ 0<> ;

: GROUP-OWN? ( n -- bool )  G-OWN GROUP@ 0<> ;

\ Gives XT each group that answers for its file, in the store's order: check
\ after check, oldest first, each check's in the order its definition lines
\ first name their files, then the files it read that hold none.
: DEFS-EACH ( [ n -- ] -- )
   {: xt :}
   GROUP-N @ 0 ?do
      i GROUP-OVER? 0= if i xt execute then
   loop ;

: GROUP-PATH$ ( n -- str )  PATH$ ;

\ The JSON string of the URI the group's positions count at.
: GROUP-URI$ ( n -- str )  dup G-URI GROUP@ swap G-URI-U GROUP@ AT$ ;

\ The raw URI whose document or disk bytes the group read.
: GROUP-SOURCE-URI$ ( n -- str )
   {: g:n :}
   g G-STAMP GROUP@ ST-DOCUMENT = if g G-SOURCE GROUP@ DOC-URI$ exit then
   g PATH$ FILE-URI$ ;

: GROUP-FIRST ( n -- n )  G-FIRST GROUP@ ;

\ The record after this one in its group, -1 after the last.
: REC-NEXT ( n -- n )  R-NEXT REC@ ;

: REC-CLASS ( n -- n )  R-CLASS REC@ ;
: REC-WORD$ ( n -- str )  dup R-WORD REC@ swap R-WORD-U REC@ AT$ ;
: REC-PACKAGE$ ( n -- str )  dup R-PKG REC@ swap R-PKG-U REC@ AT$ ;
: REC-KIND$ ( n -- str )  dup R-KIND REC@ swap R-KIND-U REC@ AT$ ;
: REC-EFFECT$ ( n -- str )  dup R-EFF REC@ swap R-EFF-U REC@ AT$ ;

\ Whether the record stands for several words: the check read its file again
\ and declared its word at its token again, letters compared without case.
: REC-SEVERAL? ( n -- bool )  R-SEVERAL REC@ 0<> ;

: REC-PUBLIC? ( n -- bool )  R-PUBLIC REC@ 0<> ;

\ The line and character the record's token starts at, then ends at: a missing
\ start is 0, a missing end the start, both held to the text.
: REC-RANGE ( n -- n n n n )
   {: r:n :}
   r R-LINE REC@ r R-CHAR REC@ r R-END-LINE REC@ r R-END-CHAR REC@ ;

\ The bytes the record's token starts and ends at, as its line states them.
: REC-BYTES ( n -- n n )
   {: r:n :}
   r R-START REC@ r R-END REC@ ;

\ The first use of the last completed check of the document in this slot whose
\ bytes hold this byte, or end exactly here when none holds it; none if the
\ store keeps no check of it or no use meets either position.
: DEFS-USE-AT ( n n -- option<n> )
   {: slot:n at:n :}
   slot BLOCK-OF MATCH option
      some OF at USE-HOLDING ENDOF
      none OF OPTION:NONE ENDOF
   ;MATCH ;

\ The check's group for the file the use's declaration is in, which holds the
\ declaration as that check read it: no other check's group for the file, whose
\ text may differ, answers for a use.
: USE-GROUP ( n -- n )  U-GROUP USE@ ;

: USE-IN ( n -- n )  U-IN USE@ ;

\ The bytes the use's declaring token starts and ends at, in that file.
: USE-TARGET ( n -- n n )
   {: u:n :}
   u U-TARGET USE@ u U-TARGET-END USE@ ;

\ A primitive use carries the selected PRIM-SPEC entry as -2-entry in its visit.
\ A source-backed engine word and an unlocated word keep -1; their target
\ paths distinguish them. Source declarations have nonnegative visits.
: USE-PRIMITIVE-ENTRY ( n -- n )
   U-VISIT USE@ dup -2 <= if -2 swap - else drop -1 then ;

\ The target bytes in the text of the use's group, as LSP positions.
: USE-TARGET-RANGE ( n -- n n n n )
   {: u:n :}
   u USE-GROUP COUNT-IN
   u U-TARGET USE@ LINE-CHARACTER
   u U-TARGET-END USE@ LINE-CHARACTER ;

\ The bytes of the document's text the use starts and ends at.
: USE-BYTES ( n -- n n )
   {: u:n :}
   u U-START USE@ u U-END USE@ ;

: USE-WORD$ ( str n -- str )
   {: t:str u:n :}
   u USE-BYTES {: from:n to:n :}
   from 0 max t STR:LEN min {: a:n :}
   to a max t STR:LEN min {: b:n :}
   t STR:DATA a + b a - >str ;

\ The uses of the last completed check of the document in this slot, or of
\ the probe's for PROBE, as the limit and first index of a ?do loop over
\ them, in the order the check published them; none if the store keeps no
\ check of it or a check of it has started since.
: DEFS-USE-RANGE ( n -- n n )
   BLOCK-OF MATCH option
      some OF {: k:n :} k B-USE USE-N @ BLOCK-END k B-USE BLOCK@ ENDOF
      none OF 0 0 ENDOF
   ;MATCH ;

\ Whether the verdict of the last completed check of the document in this
\ slot was verified while its positions are of the document's text; false if
\ the store keeps no check of it or a check of it has started since. A verified
\ check reported every located use in the document; a references probe also
\ reports unlocated bindings of its requested tail.
: DEFS-VERIFIED? ( n -- bool )
   BLOCK-OF MATCH option
      some OF {: k:n :} k B-CURRENT BLOCK@ 0<> k B-VERIFIED BLOCK@ 0<> and ENDOF
      none OF false ENDOF
   ;MATCH ;

\ Whether the last completed check still owns positions in this document.
: DEFS-CURRENT? ( n -- bool )
   BLOCK-OF MATCH option
      some OF B-CURRENT BLOCK@ 0<> ENDOF
      none OF false ENDOF
   ;MATCH ;

\ Whether the group has one usable source revision across its file visits.
: GROUP-STAMPED? ( n -- bool )
   G-STAMP GROUP@ dup ST-DOCUMENT = swap ST-DISK = or ;

\ A file line was read for this group, even if its visits conflicted.
: GROUP-CONSUMED? ( n -- bool )  G-STAMP GROUP@ ST-UNSEEN <> ;

: GROUP-SAME? ( n n -- bool )
   {: a:n b:n :}
   a GROUP-STAMPED? b GROUP-STAMPED? and 0= if false exit then
   a PATH$ b PATH$ STR:= 0= if false exit then
   a G-STAMP GROUP@ b G-STAMP GROUP@ <> if false exit then
   a G-STAMP GROUP@ ST-DOCUMENT = if
      a G-SOURCE GROUP@ b G-SOURCE GROUP@ =
      a G-ID GROUP@ b G-ID GROUP@ = and
      a G-VERSION GROUP@ b G-VERSION GROUP@ = and exit
   then
   a G-SIZE GROUP@ b G-SIZE GROUP@ =
   a G-MSEC GROUP@ b G-MSEC GROUP@ = and
   a G-MNS GROUP@ b G-MNS GROUP@ = and
   a G-CSEC GROUP@ b G-CSEC GROUP@ = and
   a G-CNS GROUP@ b G-CNS GROUP@ = and ;

\ An unavailable disk path is stale, so the owner rechecks and reports its
\ actual load error.
: GROUP-FRESH? ( n -- bool )
   {: g:n :}
   g UNREAD? if g UNREAD-FRESH? exit then
   g G-STAMP GROUP@ ST-DOCUMENT = if
      g G-SOURCE GROUP@ {: slot:n :}
      slot DOC-LIVE? 0= if false exit then
      slot DOC-ID@ g G-ID GROUP@ <> if false exit then
      slot DOC-VERSION@ g G-VERSION GROUP@ <> if false exit then
      g G-OWN GROUP@ 0<> if true exit then
      g PATH$ DOC-HOLDING MATCH option
         some OF slot = ENDOF
         none OF false ENDOF
      ;MATCH exit
   then
   g G-STAMP GROUP@ ST-DISK <> if false exit then
   g PATH$ DOC-HOLDING MATCH option
      some OF drop false exit ENDOF
      none OF ENDOF
   ;MATCH
   g PATH$ FS:TRY-STAT 0= if false exit then
   FS:STAT-MODE@ FS:S-IFMT and FS:S-IFREG <> if false exit then
   g STAT-SAME? ;

\ Load exactly the group's source and check its revision. A disk read changed
\ midstream has no valid stamp.
: GROUP-TEXT-FRESH? ( n -- bool )
   {: g:n :}
   g GROUP-FRESH? 0= if false exit then
   g G-STAMP GROUP@ ST-DOCUMENT = if
      g G-SOURCE GROUP@ DOC-TEXT$ LSP-TEXT:TEXT! true exit
   then
   g PATH$ FILE-TEXT!
   LSP-TEXT:DISK-META {: size:n msec:n mns:n csec:n cns:n valid:bool :}
   valid 0= if false exit then
   size g G-SIZE GROUP@ =
   msec g G-MSEC GROUP@ = and
   mns g G-MNS GROUP@ = and
   csec g G-CSEC GROUP@ = and
   cns g G-CNS GROUP@ = and ;

\ The decls of the last completed check of the document in this slot, or of
\ the probe's for PROBE, as the limit and first index of a ?do loop over
\ them, in the order the check published its definition lines; none if the
\ store keeps no such check.
: DEFS-DECL-RANGE ( n -- n n )
   BLOCK-OF MATCH option
      some OF {: k:n :} k B-DECL DECL-N @ BLOCK-END k B-DECL BLOCK@ ENDOF
      none OF 0 0 ENDOF
   ;MATCH ;

\ The groups of the last completed check of the document in this slot, or of
\ the probe's for PROBE, as the limit and first index of a ?do loop over
\ them; none if the store keeps no such check.
: DEFS-GROUP-RANGE ( n -- n n )
   BLOCK-OF MATCH option
      some OF {: k:n :} k B-GROUP GROUP-N @ BLOCK-END k B-GROUP BLOCK@ ENDOF
      none OF 0 0 ENDOF
   ;MATCH ;

\ Groups created only by an origin/use line were not a consumed input. What a
\ check that did not complete would have read next is unknown, so every open
\ document is its input.
: DEFS-INPUTS-FRESH? ( n -- bool )
   {: slot:n :}
   slot DEFS-GROUP-RANGE ?do
      i GROUP-CONSUMED? if
         i GROUP-FRESH? 0= if false unloop exit then
      then
   loop
   slot BLOCK-OF MATCH option
      some OF {: k:n :} k PARTIAL? 0= if true else k OPENS-SAME? then ENDOF
      none OF true ENDOF
   ;MATCH ;

\ Whether a file there that the completed check did not read may have come or
\ changed after the check looked at it: a request checks again until two checks
\ running found it the same.
: DEFS-UNREAD-RETRY? ( n -- bool )
   {: slot:n :}
   slot DEFS-GROUP-RANGE ?do
      i G-PART GROUP@ 0=  i G-STAMP GROUP@ ST-UNREAD = and
      if true unloop exit then
   loop
   false ;

: DECL-GROUP ( n -- n )  D-GROUP DECL@ ;

\ The bytes the decl's token starts and ends at, as its line states them.
: DECL-BYTES ( n -- n n )
   {: d:n :}
   d D-START DECL@ d D-END DECL@ ;

\ The declaration visit the check gave the decl, -1 when its line states no
\ whole identity; then its lower-case tail, its package, empty for a global,
\ and its visibility, the same number for the same one.
: DECL-VISIT ( n -- n )  D-VISIT DECL@ ;
: DECL-NAME$ ( n -- str )  dup D-NAME DECL@ swap D-NAME-U DECL@ AT$ ;
: DECL-PACKAGE$ ( n -- str )  dup D-PKG DECL@ swap D-PKG-U DECL@ AT$ ;
: DECL-VIS ( n -- n )  D-VIS DECL@ ;

\ The same of the declaration the use is bound to, as its line states them.
: USE-VISIT ( n -- n )  U-VISIT USE@ ;
: USE-NAME$ ( n -- str )  dup U-NAME USE@ swap U-NAME-U USE@ AT$ ;
: USE-PACKAGE$ ( n -- str )  dup U-PKG USE@ swap U-PKG-U USE@ AT$ ;
: USE-VIS ( n -- n )  U-VIS USE@ ;

: GROUP-REC-AT ( n n n -- option<n> )
   {: g:n ts:n te:n :}
   g G-FIRST GROUP@
   begin dup 0 >= while
      dup REC-BYTES te = swap ts = and if OPTION:SOME exit then
      R-NEXT REC@
   repeat
   drop OPTION:NONE ;

: GROUP-REC-SOLE ( n n n -- option<n> )
   {: g:n ts:n te:n :}
   0 -1 g G-FIRST GROUP@
   begin dup 0 >= while
      dup REC-BYTES te = swap ts = and if nip swap 1+ swap dup then
      R-NEXT REC@
   repeat
   drop swap 1 = if OPTION:SOME else drop OPTION:NONE then ;

\ Where name W's tail starts when W is qualified by one colon neither its
\ first byte nor its last: the byte after that colon; else -1. STR:SPLIT-NEXT's
\ flag says only that its start was valid: the position it returns lies past
\ W's end when no colon follows that start.
: QUALIFIER-AT ( str -- n )
   {: w:str :}
   w [char] : 0 STR:SPLIT-NEXT drop nip
   {: at:n :}
   w [char] : at STR:SPLIT-NEXT drop nip
   {: at2:n :}
   at 1 >  at w STR:LEN < and  at2 w STR:LEN > and if at else -1 then ;

private

: GROUP-REC-WORD ( n n n str -- option<n> )
   {: g:n ts:n te:n w:str :}
   g G-FIRST GROUP@
   begin dup 0 >= while
      dup REC-BYTES te = swap ts = and if
         dup REC-WORD$ w STR:=CI if OPTION:SOME exit then
      then
      R-NEXT REC@
   repeat
   drop OPTION:NONE ;

: GROUP-REC-TAIL ( n n n str -- option<n> )
   {: g:n ts:n te:n w:str :}
   w QUALIFIER-AT {: at:n :}
   at 0 < if g ts te GROUP-REC-SOLE exit then
   g ts te w STR:DATA at + w STR:LEN at - >str GROUP-REC-WORD MATCH option
      some OF OPTION:SOME ENDOF
      none OF g ts te GROUP-REC-SOLE ENDOF
   ;MATCH ;

public

\ The record of group G whose token starts and ends at these bytes and whose
\ word is W, letters compared without case as Habu compares names; else, for a
\ W qualified by one non-edge colon, the one whose word is W's tail; else the
\ one record whose token does, if exactly one does. Records can share a token,
\ as a DEFTYPE's two converters share its name's, so with several there and
\ none of them W or its tail, none answers.
: GROUP-REC-NAMED ( n n n str -- option<n> )
   {: g:n ts:n te:n w:str :}
   g ts te w GROUP-REC-WORD MATCH option
      some OF OPTION:SOME ENDOF
      none OF g ts te w GROUP-REC-TAIL ENDOF
   ;MATCH ;

: GROUP-REC-HOLDING ( n n -- option<n> )
   {: g:n at:n :}
   g G-FIRST GROUP@
   begin dup 0 >= while
      dup REC-BYTES at > swap at <= and if OPTION:SOME exit then
      R-NEXT REC@
   repeat
   drop OPTION:NONE ;

private

: OWN-IN ( n -- option<n> )
   {: k:n :}
   k B-CURRENT BLOCK@ 0= if OPTION:NONE exit then
   k B-GROUP GROUP-N @ BLOCK-END k B-GROUP BLOCK@ ?do
      i G-OWN GROUP@ 0<> if i OPTION:SOME unloop exit then
   loop
   OPTION:NONE ;

: GROUP-IN ( n str -- option<n> )
   {: k:n p:str :}
   k B-GROUP GROUP-N @ BLOCK-END k B-GROUP BLOCK@ ?do
      i PATH$ p STR:= if i OPTION:SOME unloop exit then
   loop
   OPTION:NONE ;

\ The group for the path in the check the store keeps under this slot number.
: NAMED-IN ( n str -- option<n> )
   {: slot:n p:str :}
   slot BLOCK-OF MATCH option
      some OF p GROUP-IN ENDOF
      none OF OPTION:NONE ENDOF
   ;MATCH ;

: SOME? ( option<n> -- bool )
   MATCH option
      some OF drop true ENDOF
      none OF false ENDOF
   ;MATCH ;

: PATH-IN ( n str -- option<n> )
   {: k:n p:str :}
   k B-CURRENT BLOCK@ 0= if OPTION:NONE exit then
   k p GROUP-IN ;

public

\ The group for the file of the document in this slot in its last completed
\ check, whose positions are of the document's text; none if the store keeps
\ no check of it, a check of it has started since, so that the group's
\ positions may not be of its text, or the check kept no group for it.
: DEFS-OWN-GROUP ( n -- option<n> )
   BLOCK-OF MATCH option
      some OF OWN-IN ENDOF
      none OF OPTION:NONE ENDOF
   ;MATCH ;

\ Whether the last check of the document in this slot, or the last that
\ completed, read the file at this canonical path; false if the store keeps no
\ check of it.
: DEFS-READ? ( n str -- bool )
   {: slot:n p:str :}
   slot p NAMED-IN MATCH option
      some OF UNREAD? 0= if true exit then ENDOF
      none OF ENDOF
   ;MATCH
   slot ASIDE p NAMED-IN MATCH option
      some OF UNREAD? 0= ENDOF
      none OF false ENDOF
   ;MATCH ;

\ A check depends on the files it read and on the paths it looked at in vain.
: DEFS-DEPENDS? ( n str -- bool )
   {: slot:n p:str :}
   slot p NAMED-IN SOME? if true exit then
   slot ASIDE p NAMED-IN SOME? ;

\ The group for the file at this path in the last completed check of the
\ document in this slot, while that check's positions are of the document's
\ text; none if the store keeps no check of it, a check of it has started
\ since, or the check kept no group for the file.
: DEFS-GROUP-OF ( n str -- option<n> )
   {: slot:n p:str :}
   slot BLOCK-OF MATCH option
      some OF p PATH-IN ENDOF
      none OF OPTION:NONE ENDOF
   ;MATCH ;

;using
;using
;package
