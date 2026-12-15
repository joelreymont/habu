\ html-test.f - HTML on html-test.html, the invitations and first result of a
\ buyer's page that writes one of its items `<li  style=` and the others
\ `<li style=`, and on pages the cases write: attributes and unclosed elements,
\ encodings, bytes no encoding decodes, text DECODE decodes, a parse libxml2
\ halts, paths libxml2 rejects, allocations libxml2 cannot make, what
\ opening and deleting leaves on the heap, and texts FOLD folds.
\ Run: bin/hb --load src/lib/html-test.f </dev/null

require src/lib/test/assert.f
require src/lib/adt/option.f
require src/lib/adt/result.f
require src/lib/embed.f
require src/lib/ffi-abi.f
require src/lib/ffi-callback.f
require src/lib/heap.f
require src/lib/string-option.f
require src/lib/task.f
require src/lib/vector.f
require src/lib/html.f

package HTML-TEST
private

s" html-test.html" EMBED:FILE INVITATIONS

: FRESH ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR VEC:NEW-BYTES ;

: ON ( HTML:document [ HTML:node -- ] -- )
   {: d:HTML:document body :}
   [: d HTML:ROOT body execute ;] [: d HTML:DELETE ;] finally ;

\ Runs the quotation on the root of a page served with no label.
: PAGE ( str [ HTML:node -- ] -- )
   {: page:str body :}
   page s" " HTML:OPEN body ON ;

: FOUND ( option<HTML:node> -- HTML:node )
   MATCH option
      none OF s" a node is found" T-FAIL-AS 1 throw ENDOF
      some OF ENDOF
   ;MATCH ;

\ The texts of the nodes the path selects, each ended by `|`.
: TEXTS= ( HTML:node str str -- )
   {: x:HTML:node path:str want:str :}
   FRESH {: v:^ :}
   x path [: v HTML:TEXT s" |" v VEC:APPEND ;] HTML:EACH
   v VEC:BYTES want T$=
   v VEC:DELETE ;

: MARKUP= ( HTML:node str -- )
   {: x:HTML:node want:str :}
   FRESH {: v:^ :}
   x v HTML:MARKUP  v VEC:BYTES want T$=
   v VEC:DELETE ;

: COUNTED ( HTML:node str -- n ) 0 -rot [: drop 1+ ;] HTML:EACH ;

\ ---- a page's structure --------------------------------------------------

: ITEMS$ ( -- str ) s\" //ul[h2=\"INVITATIONS\"]/li" ;

: ITEM-HREF ( HTML:node -- str )
   s" a" HTML:FIND FOUND s" href" HTML:ATTR$ TTRUE ;

\ The element after the node, past the white space between them.
: NEXT-ELEMENT ( HTML:node -- HTML:node )
   HTML:NEXT FOUND {: t:HTML:node :}
   t HTML:NAME$ s" " T$=
   t HTML:NEXT FOUND ;

: ITEMS ( HTML:node -- )
   {: root:HTML:node :}
   s" both spellings of the item's tag are items" T-LABEL
   root ITEMS$ COUNTED 5 T=
   s" the item written `<li  style=` is the fifth" T-LABEL
   root s\" //ul[h2=\"INVITATIONS\"]/li[5]" HTML:FIND FOUND ITEM-HREF
   s" download\20230211_general_procurment_notice.pdf" T$= ;

: ADDENDA ( HTML:node -- )
   s" an item's addenda are the list after it" T-LABEL
   s\" //ul[h2=\"INVITATIONS\"]/li[2]" HTML:FIND FOUND
   NEXT-ELEMENT {: list:HTML:node :}
   list HTML:NAME$ s" ul" T$=
   list s" li" HTML:FIND FOUND ITEM-HREF
   s" download\RFP_2026-52_Tender_Deadlines_Extended.pdf" T$= ;

: INVITATION-CASES ( -- )
   INVITATIONS [: ITEMS ;] PAGE
   INVITATIONS [: ADDENDA ;] PAGE ;

: HREF ( HTML:node -- )
   s\" //a[@class=\"doc\"]" HTML:FIND FOUND {: a:HTML:node :}
   a s" href" HTML:ATTR$ TTRUE s" x?a=1&b=2" T$=
   a s" title" HTML:ATTR$ TFALSE s" " T$= ;

: ATTRIBUTES ( -- )
   s" an attribute's order, quotes and case change nothing" T-LABEL
   s\" <a class=\"doc\" href=\"x?a=1&amp;b=2\">t</a>" [: HREF ;] PAGE
   s\" <A  HREF='x?a=1&amp;b=2'\n class=doc>t</A>" [: HREF ;] PAGE ;

: UNCLOSED ( -- )
   s" an unclosed li, td or tr ends at the next" T-LABEL
   s" <ul><li>a<li>b <b>c</b></ul>" [: s" //li" s" a|b c|" TEXTS= ;] PAGE
   s" <table><tr><td>a<td>b<tr><td>c</table>"
   [: s" //tr" s" ab|c|" TEXTS= ;] PAGE ;

: RELATIVE ( HTML:node -- )
   s" //div" HTML:FIND FOUND {: d:HTML:node :}
   d s" a[1]" s" b|" TEXTS=
   d s" .//a" s" b|c|d|" TEXTS=
   d s" //a" s" a|b|c|d|" TEXTS=
   d s" a[2]/preceding::a" s" a|b|" TEXTS=
   d s" i" HTML:FIND MATCH option
      none OF true ENDOF
      some OF drop false ENDOF
   ;MATCH TTRUE ;

: CONTEXT ( -- )
   s" a path starts at its node and gives document order" T-LABEL
   s" <a>a</a><div><a>b</a><a>c</a><p><a>d</a></p></div>"
   [: RELATIVE ;] PAGE ;

: READING ( -- )
   s" text is as written, markup as libxml2 writes it" T-LABEL
   s" <p> a  <b>b&lt;</b><script>c<d</script>"
   [: s" //p" s"  a  b<c<d|" TEXTS= ;] PAGE
   s" <p Class='x'>a&amp;b<br>c"
   [: s" //p" HTML:FIND FOUND
      s\" <p class=\"x\">a&amp;b<br>c</p>" MARKUP= ;] PAGE
   s" an empty page has a root and nothing in it" T-LABEL
   s" " [: s" //*" COUNTED 0 T= ;] PAGE ;

\ ---- encodings -----------------------------------------------------------

\ Byte F8 is U+0159 in windows-1250 and U+00F8 in windows-1252.
: R-CARON$ ( -- str ) s\" \xC5\x99|" ;
: O-STROKE$ ( -- str ) s\" \xC3\xB8|" ;

\ The text of the page's p, the page served with a label.
: SERVED ( str str str -- )
   {: page:str label:str want:str :}
   page label HTML:OPEN [: s" //p" want TEXTS= ;] ON ;

: SERVED-LABELS ( -- )
   s" a served label names the encoding, a byte-order mark before it" T-LABEL
   s\" <p>\xF8" s" windows-1250" R-CARON$ SERVED
   s\" <p>\xF8" s" windows-1252" O-STROKE$ SERVED
   s\" <meta charset=windows-1252><p>\xF8" s"  CP1250 " R-CARON$ SERVED
   s\" \xEF\xBB\xBF<p>\xC5\x99" s" windows-1252" R-CARON$ SERVED
   s" a label that names no encoding is refused by OPEN" T-LABEL
   [: s" <p>a" s" utf-9" HTML:OPEN HTML:DELETE ;] HTML:E-LABEL TTHROWSQ
   s" a lossy open reads the page as served with none" T-LABEL
   s\" <meta charset=windows-1250><p>\xF8" s" utf-9" HTML:OPEN-LOSSY
   [: s" //p" R-CARON$ TEXTS= ;] ON ;

: STATED ( str str -- ) s" " swap SERVED ;

: META-LABELS ( -- )
   s" a page's own declaration names the encoding" T-LABEL
   s\" <meta charset=windows-1250><p>\xF8" R-CARON$ STATED
   s\" <META content='text/html; charset=windows-1250' http-equiv=Content-Type><p>\xF8"
   R-CARON$ STATED
   s\" <meta charset=\"windows-1252\"><p>\xF8" O-STROKE$ STATED
   s\" <?xml version='1.0' encoding='windows-1250'?><p>\xF8" R-CARON$ STATED
   s" a declaration in a comment is none" T-LABEL
   s\" <!--<meta charset=windows-1250>--><p>\xF8" O-STROKE$ STATED
   s" the tree's meta element outranks one in a title" T-LABEL
   s\" <title><meta charset=windows-1252></title><meta charset=windows-1250><p>\xF8"
   R-CARON$ STATED
   s" a page that states nothing is UTF-8 when valid, else windows-1252" T-LABEL
   s\" <p>\xC5\x99" R-CARON$ STATED
   s\" <p>\xF8" O-STROKE$ STATED ;

\ A page whose p comes first and whose declaration is past the prescan.
: LATE ( str str -- )
   {: first:str last:str :}
   FRESH {: v:^ :}
   first v VEC:APPEND
   1024 0 ?do s"  " v VEC:APPEND loop
   last v VEC:APPEND
   v VEC:BYTES R-CARON$ STATED
   v VEC:DELETE ;

: LATE-LABELS ( -- )
   s" past the prescan a script's declaration is none, a meta element's counts" T-LABEL
   s\" <p>\xC5\x99</p>" s" <script>'<meta charset=windows-1250>'</script>" LATE
   s\" <p>\xF8</p>" s" <meta charset=windows-1250>" LATE ;

\ OPEN refuses the page and OPEN-LOSSY reads its p as the text wanted.
: LOSSY ( str str str -- )
   {: page:str label:str want:str :}
   [: page label HTML:OPEN HTML:DELETE ;] HTML:E-BYTES TTHROWSQ
   page label HTML:OPEN-LOSSY [: s" //p" want TEXTS= ;] ON ;

: UNDECODABLE ( -- )
   s" a byte UTF-8 has not, and a sequence cut short" T-LABEL
   s\" <p>a\xFFb\xE2\x82<p>c" s" utf-8" s\" a\xEF\xBF\xBDb\xEF\xBF\xBD|c|" LOSSY
   s\" <meta charset=utf-8><p>a\xFFb" s" " s\" a\xEF\xBF\xBDb|" LOSSY
   s" a byte a single-byte encoding has not" T-LABEL
   s\" <p>\xC1\xAA\xC2" s" windows-1253" s\" \xCE\x91\xEF\xBF\xBD\xCE\x92|" LOSSY
   s" a lead byte does not take the tag after it" T-LABEL
   s\" <p>a\x81<b>b</b>" s" shift_jis" s\" a\xEF\xBF\xBDb|" LOSSY
   s" an unpaired UTF-16 surrogate" T-LABEL
   s\" <\x00p\x00>\x00\x00\xD8a\x00" s" utf-16le" s\" \xEF\xBF\xBDa|" LOSSY
   s" raw control characters and noncharacters" T-LABEL
   s\" <p>a\x00b\x01c\xEF\xBF\xBFd\te" s" utf-8"
   s\" a\xEF\xBF\xBDb\xEF\xBF\xBDc\xEF\xBF\xBDd\te|" LOSSY ;

\ The text DECODE answers for the bytes and the label.
: DECODES ( str str str -- )
   {: text:str label:str want:str :}
   FRESH {: v:^ :}
   text label v HTML:DECODE want T$=
   v VEC:DELETE ;

: REFUSED ( str str n -- )
   {: text:str label:str code:n :}
   FRESH {: v:^ :}
   [: text label v HTML:DECODE drop ;] code TTHROWSQ
   v VEC:DELETE ;

: DECODING ( -- )
   s" text decodes in its byte-order mark's encoding, else its label's" T-LABEL
   s\" \xEF\xBB\xBF\xC5\x99" s" windows-1251" s\" \xC5\x99" DECODES
   s\" \xCF\xF0\xE8" s" windows-1251" s\" \xD0\x9F\xD1\x80\xD0\xB8" DECODES
   s" a label naming no encoding, or x-user-defined, is refused" T-LABEL
   s" a" s" utf-9" HTML:E-LABEL REFUSED
   s" a" s" x-user-defined" HTML:E-LABEL REFUSED
   s" unlabelled text is UTF-8 when valid, else windows-1252" T-LABEL
   s\" \xC5\x99" s" " s\" \xC5\x99" DECODES
   s\" \xE9" s" " s\" \xC3\xA9" DECODES
   s" bytes the encoding cannot decode are refused" T-LABEL
   s\" a\xFF" s" utf-8" HTML:E-BYTES REFUSED
   s" text's meta declaration is not read, and its controls are kept" T-LABEL
   s\" <meta charset=windows-1251>\xE9" s" "
   s\" <meta charset=windows-1251>\xC3\xA9" DECODES
   s\" a\x0Cb\x01c\xEF\xBF\xBF" s" " s\" a\x0Cb\x01c\xEF\xBF\xBF" DECODES ;

\ ---- folding -------------------------------------------------------------

: FOLDS ( str str -- )
   {: text:str want:str :}
   FRESH {: v:^ :}
   text v HTML:FOLD  v VEC:BYTES want T$=
   v VEC:DELETE ;

: FOLDING ( -- )
   s" a run of blanks is one space" T-LABEL
   s" a  b" s" a b" FOLDS
   s\" a\xC2\xA0\xC2\xA0b" s" a b" FOLDS
   s\" a\r\nb\tc" s" a b c" FOLDS
   s" a text's ends lose their blanks" T-LABEL
   s\"  \ta b\n " s" a b" FOLDS
   s" " s" " FOLDS
   s\"  \xC2\xA0\n" s" " FOLDS
   s" references and tags stay as written" T-LABEL
   s" A &amp; B <b>x</b>" s" A &amp; B <b>x</b>" FOLDS ;

\ ---- failures ------------------------------------------------------------

: DEEP ( -- ^VEC:vector<u8> )
   FRESH {: v:^ :}
   3000 0 ?do s" <div>" v VEC:APPEND loop
   v ;

: HALTED ( -- )
   s" a page nested past libxml2's limit is refused by both opens" T-LABEL
   DEEP {: v:^ :}
   [: v VEC:BYTES s" " HTML:OPEN HTML:DELETE ;] HTML:E-PARSE TTHROWSQ
   [: v VEC:BYTES s" " HTML:OPEN-LOSSY HTML:DELETE ;] HTML:E-PARSE TTHROWSQ
   v VEC:DELETE ;

: REJECTED ( HTML:node str -- )
   {: x:HTML:node path:str :}
   [: x path [: drop ;] HTML:EACH ;] HTML:E-PATH TTHROWSQ ;

: PATHS ( HTML:node -- )
   {: x:HTML:node :}
   x s" //li[" REJECTED
   x s" count(//li)" REJECTED
   x s\" //li\x00[" REJECTED
   x s" //li/namespace::*" REJECTED ;

-1 constant E-STOP
variable SEEN

: STOPPING ( HTML:node -- )
   drop 1 SEEN +!  SEEN @ 2 = if E-STOP throw then ;

: STOPPED ( HTML:node -- )
   {: x:HTML:node :}
   0 SEEN !
   [: x s" //li" [: STOPPING ;] HTML:EACH ;] E-STOP TTHROWSQ
   SEEN @ 2 T= ;

: LIST$ ( -- str ) s" <ul><li>a<li>b<li>c</ul>" ;

: FAILURES ( -- )
   s" a path with no set of a page's nodes is refused" T-LABEL
   LIST$ [: PATHS ;] PAGE
   s" a quotation's throw leaves the selection" T-LABEL
   LIST$ [: STOPPED ;] PAGE ;

\ libxml2 reports this limit as no fatal error, unlike that of open elements.
: LONG-DOCTYPE ( -- )
   s" a doctype past libxml2's limit is refused" T-LABEL
   FRESH {: v:^ :}
   s" <!DOCTYPE " v VEC:APPEND
   1000001 0 ?do s" aaaaaaaaaa" v VEC:APPEND loop
   s" ><p>a" v VEC:APPEND
   [: v VEC:BYTES s" " HTML:OPEN HTML:DELETE ;] HTML:E-PARSE TTHROWSQ
   v VEC:DELETE ;

4 constant READERS
READERS TYPED-BUFFER READER ^n
100 constant READS

\ The li elements of a page, 0 unless libxml2 first rejects a path.
: READ-ONE ( -- n )
   LIST$ s" " HTML:OPEN {: d:HTML:document :}
   [: [: d HTML:ROOT s" //li[" [: drop ;] HTML:EACH ;] catch HTML:E-PATH = if
         d HTML:ROOT s" //li" COUNTED
      else 0 then ;]
   [: d HTML:DELETE ;] finally ;

: READ-MANY ( -- ) 0 READS 0 ?do READ-ONE + loop TASK:RETURN ;

: IN-TASKS ( -- )
   s" tasks read pages, and have paths rejected, at once" T-LABEL
   READERS 0 ?do TASK:MIN-STACK TASK:NEW i READER ! loop
   READERS 0 ?do [: READ-MANY ;] i READER @ TASK:ACTIVATE loop
   READERS 0 ?do
      i READER @ TASK:JOIN MATCH result
         ok OF READS 3 * T= ENDOF
         err OF 0 T= ENDOF
      ;MATCH
      i READER @ TASK:FREE
   loop ;

\ ---- what is left on the heap --------------------------------------------

\ Every way through the library that takes memory.
: ROUND ( -- )
   INVITATION-CASES READING META-LABELS UNDECODABLE HALTED FAILURES ;

\ libxml2 counts the blocks of its own allocator, which COUNT-BLOCKS has it
\ use from before its first call. mallinfo2 counts every block, the decoded
\ text's too, but also those freed into malloc's thread cache, which takes no
\ block over a kilobyte: a page has to be far larger to show beside it.
HB-TARGET-LINUX? [if]
VERSIONED-LIBRARY xml2 16
FUNCTION: MEM-SETUP xmlMemSetup ( n n n n -- i32 ) ;FUNCTION
FUNCTION: BLOCKS xmlMemBlocks ( -- i32 ) ;FUNCTION
FUNCTION: MEM-MALLOC xmlMemMalloc ( n -- n ) ;FUNCTION
FUNCTION: MEM-REALLOC xmlMemRealloc ( n n -- n ) ;FUNCTION
PROCESS-SYMBOLS
FUNCTION: MALLINFO mallinfo2 ( ^u8 -- ) 80 STRUCT-RESULT ;FUNCTION
10 TYPED-BUFFER INFO n

\ The address of libxml2's function of the name, which ends in a NUL.
: SYMBOL ( str -- n )
   {: name:str :}
   s\" libxml2.so.16\x00" STR:DATA FFI:NOW FFI:DLOPEN name STR:DATA FFI:DLSYM ;

\ Has libxml2 allocate with the malloc and realloc, and free and copy texts with
\ its own.
: ALLOCATORS ( n n -- )
   {: malloc:n realloc:n :}
   s\" xmlMemFree\x00" SYMBOL malloc realloc s\" xmlMemoryStrdup\x00" SYMBOL
   MEM-SETUP 0 T= ;

: COUNT-BLOCKS ( -- )
   s\" xmlMemMalloc\x00" SYMBOL s\" xmlMemRealloc\x00" SYMBOL ALLOCATORS ;

\ The bytes in use in mapped blocks (hblkhd) and in the others (uordblks).
: HELD ( -- n )
   0 INFO BYTE-VIEW MALLINFO  4 INFO @ 7 INFO @ + ;

100 constant OPENS
$10000 constant LARGE

\ A page of LARGE bytes whose last is a NUL, which OPEN refuses once decoded.
: LARGE-PAGE ( -- ^VEC:vector<u8> )
   FRESH {: v:^ :}
   v LARGE VEC:RESIZE
   LARGE 1- 0 ?do [char] a v VEC:BYTES STR:DATA i + c! loop
   0 v VEC:BYTES STR:DATA LARGE 1- + c!
   v ;

: LARGE-OPENS ( str -- )
   {: s:str :}
   s s" utf-8" HTML:OPEN-LOSSY HTML:DELETE
   [: s s" utf-8" HTML:OPEN HTML:DELETE ;] HTML:E-BYTES TTHROWSQ ;

: BALANCED ( -- )
   ROUND BLOCKS {: blocks:n :}
   ROUND BLOCKS {: again:n :}
   s" a second round of every case leaves no block of libxml2's" T-LABEL
   again blocks T=
   s" a hundred opens hold no more than one" T-LABEL
   LARGE-PAGE {: v:^ :}
   v VEC:BYTES LARGE-OPENS  HELD {: held:n :}
   OPENS 0 ?do v VEC:BYTES LARGE-OPENS loop
   HELD held -  OPENS LARGE * 4 /  < TTRUE
   v VEC:DELETE ;

\ The allocations libxml2 makes before one fails, negative once one has.
variable SPARED

: FAILS? ( -- bool )
   SPARED @ {: k:n :}
   k 0 > if k 1- SPARED ! then
   k 0= if -1 SPARED ! then
   k 0= ;

CALLBACK: SPARING-MALLOC ( n -- n ) 0 FALLBACK ;CALLBACK
: MALLOC-SPARED ( n -- n ) FAILS? if drop 0 else MEM-MALLOC then ;
' MALLOC-SPARED SPARING-MALLOC-BODY !

CALLBACK: SPARING-REALLOC ( n n -- n ) 0 FALLBACK ;CALLBACK
: REALLOC-SPARED ( n n -- n ) FAILS? if 2drop 0 else MEM-REALLOC then ;
' REALLOC-SPARED SPARING-REALLOC-BODY !

\ Runs the quotation with libxml2's allocation k from now failing, and
\ answers whether one did: E-MEMORY then, else no error.
: STARVED? ( n [ -- ] -- bool )
   {: k:n body :}
   k SPARED !
   body catch {: code:n :}
   SPARED @ 0< {: failed:bool :}
   failed if code HTML:E-MEMORY T= else code 0 T= then
   failed ;

\ Runs the quotation with each of its allocations failing in turn, then with
\ none failing.
: STARVE-EACH ( [ -- ] -- )
   {: body :}
   SPARING-MALLOC TASK:CALLER-CONTEXT FFI-CB:ENTRY
   SPARING-REALLOC TASK:CALLER-CONTEXT FFI-CB:ENTRY ALLOCATORS
   0 begin dup body STARVED? while 1+ repeat drop ;

\ Every allocation of an open, the parser context's and the parse's, fails in
\ turn.
: STARVED ( -- )
   s" an open whose allocation libxml2 cannot make is E-MEMORY" T-LABEL
   [: [: s" <p>a" s" utf-8" HTML:OPEN HTML:DELETE ;] STARVE-EACH ;]
   [: COUNT-BLOCKS ;] finally ;

\ Every allocation of a selection on an open page, the XPath context's and
\ the evaluation's, fails in turn.
: STARVED-PATH ( -- )
   s" a selection whose allocation libxml2 cannot make is E-MEMORY" T-LABEL
   s" <p>a" s" utf-8" HTML:OPEN {: d:HTML:document :}
   [: [: d HTML:ROOT s" //p" HTML:FIND FOUND drop ;] STARVE-EACH ;]
   [: COUNT-BLOCKS d HTML:DELETE ;] finally ;
[then]
HB-TARGET-LINUX? 0= [if]
: COUNT-BLOCKS ( -- ) ;
: STARVED ( -- ) ;
: STARVED-PATH ( -- ) ;
: BALANCED ( -- ) ;
[then]

public
: RUN ( -- )
   T-RESET COUNT-BLOCKS
   INVITATION-CASES ATTRIBUTES UNCLOSED CONTEXT READING
   SERVED-LABELS META-LABELS LATE-LABELS UNDECODABLE DECODING FOLDING HALTED
   LONG-DOCTYPE
   FAILURES IN-TASKS STARVED STARVED-PATH BALANCED
   T-REPORT ;
;package

HTML-TEST:RUN
