\ Run one public XML owner consumer in this process; its deterministic edited
\ XML artifacts go in a temporary tree the process removes at exit.
require src/lib/test/assert.f
require src/lib/test/eval.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/xml.f
require test/xml-owner-consumer.f

package XML-OWNER-E2E
private

512 constant FILE-CAP
create ROOT PATH-CAP allot variable ROOT-U
create PATH PATH-CAP allot
create FILE-BYTES FILE-CAP allot
create EXPECTED FILE-CAP allot

: ROOT$ ( -- str ) ROOT ROOT-U @ >str ;
: FILE$ ( str -- str ) {: rel:str :}
   ROOT$ rel PATH FS:JOIN-PATH PATH swap >str ;

\ The source is rejected with a record that holds head.
: REJECTED ( str str -- ) {: src:str head:str :}
   REJECTION:CAPTURE
   src TEST-EVAL:RC 70 T=
   REJECTION:BUFFER$ head STR:CONTAINS? TTRUE
   REJECTION:BUFFER-OFF ;

\ Outside its package a private word is E-UNDEFINED, as a missing word is.
: REJECTIONS ( -- )
   s" a linear source cannot be saved in a dynamic record" T-LABEL
   s" DYNAMIC-BUFFER BAD XML:source"
   s" error[E-BAD-STORAGE]: the type of `BAD` may hold a linear value" REJECTED
   s" the owner constructor stays private" T-LABEL
   s" : BAD ( ^n -- XML:source-owner ) XML:SOURCE-OWNER-MAKE ;"
   s" error[E-UNDEFINED]: cannot find word `XML:SOURCE-OWNER-MAKE`" REJECTED
   s" the owner unpacker stays private" T-LABEL
   s" : BAD ( XML:source-owner -- ^n ) XML:SOURCE-OWNER-UNMAKE ;"
   s" error[E-UNDEFINED]: cannot find word `XML:SOURCE-OWNER-UNMAKE`" REJECTED
   s" the source token eraser stays private" T-LABEL
   s" : BAD ( XML:source -- ^n ) XML:SRC-ERASE ;"
   s" error[E-UNDEFINED]: cannot find word `XML:SRC-ERASE`" REJECTED
   s" the source token mint stays private" T-LABEL
   s" : BAD ( ^n -- XML:source ) XML:SRC-MINT ;"
   s" error[E-UNDEFINED]: cannot find word `XML:SRC-MINT`" REJECTED ;

: FILE-READ ( str -- n )
   FILE$ FILE-BYTES FILE-CAP FS:READ-ALL ;

: UTF8-ARTIFACT ( -- )
   s" part-utf8.xml" FILE-READ
   FILE-BYTES swap >str
   s\" \xEF\xBB\xBF<r q='aQb'>Ax🚗Y</r><!--keep--><!--late-->" T$= ;

: PUT-UNIT ( n bool n -- n )
   {: unit:n little:bool at:n :}
   little if
      unit >U8 EXPECTED at + c!
      unit 8 rshift >U8 EXPECTED at 1+ + c!
   else
      unit 8 rshift >U8 EXPECTED at + c!
      unit >U8 EXPECTED at 1+ + c!
   then
   at 2 + ;

: PUT-ASCII ( str bool n -- n )
   {: chars:str little:bool at:n :}
   chars STR:LEN 0 ?do
      chars STR:DATA i + c@ little at i 2 * + PUT-UNIT drop
   loop
   at chars STR:LEN 2 * + ;

: EXPECT16 ( bool -- str )
   {: little:bool :}
   little if $FF EXPECTED c! $FE EXPECTED 1+ c!
   else $FE EXPECTED c! $FF EXPECTED 1+ c! then
   s" <r q='aQb'>Ax" little 2 PUT-ASCII {: after-prefix:n :}
   $D83D little after-prefix PUT-UNIT {: after-high:n :}
   $DE97 little after-high PUT-UNIT {: after-pair:n :}
   s" Y</r><!--keep--><!--late-->" little after-pair PUT-ASCII
   EXPECTED swap >str ;

: UTF16-ARTIFACT ( bool -- )
   {: little:bool :}
   little if s" part-utf16le.xml" else s" part-utf16be.xml" then
   FILE-READ {: actual:n :}
   little EXPECT16 FILE-BYTES actual >str swap T$= ;

public
: RUN ( -- )
   T-RESET
   s" xml-owner-e2e" FS:MKTEMP-DIR {: root:str :}
   root FS:CLEANUP-TREE+
   root STR:DATA ROOT root STR:LEN BYTE-COPY root STR:LEN ROOT-U !

   ROOT$ XML-OWNER-CONSUMER:MAIN
   REJECTIONS
   UTF8-ARTIFACT true UTF16-ARTIFACT false UTF16-ARTIFACT
   T-REPORT ;
;package

XML-OWNER-E2E:RUN
