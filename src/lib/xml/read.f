\ read.f - the XML event scanner: NEXT, CONTENT, TEXT and HTML-VOIDS.

require src/lib/xml/names.f
require src/lib/reason.f
require src/lib/string.f
require src/lib/vector.f
require src/lib/xml/reject.f
require src/lib/xml/scalar.f
require src/lib/xml/source.f
require src/lib/xml/state.f

package XML
private
: EVENT-RESET ( ^cursor -- )
   {: state :}
   state CURSOR-POSITION @ state CURSOR-RAW-OFF !
   0 state CURSOR-RAW-LEN !
   0 state CURSOR-NAME-LEN !
   0 state CURSOR-VALUE-LEN !
   NO-NS state CURSOR-NS !
   0 state CURSOR-ATTR-COUNT !
   -1 state CURSOR-ATTR-INDEX ! ;

: EVENT-FINISH ( ^cursor kind -- )
   {: state token:kind :}
   state CURSOR-POSITION @ state CURSOR-RAW-OFF @ - state CURSOR-RAW-LEN !
   token state CURSOR-TOKEN-KIND ! ;

: VALUE-BEGIN ( ^cursor -- )
   dup CURSOR-POSITION @ swap CURSOR-VALUE-OFF ! ;

: VALUE-END ( ^cursor -- )
   {: state :}
   state CURSOR-POSITION @ state CURSOR-VALUE-OFF @ - state CURSOR-VALUE-LEN ! ;

: SCAN-ELEMENT-NAME ( ^cursor -- )
   {: state :}
   state SCAN-NAME {: start:n size:n :}
   state start size QNAME-CHECK state CURSOR-PREFIX-LEN !
   start state CURSOR-NAME-OFF !
   size state CURSOR-NAME-LEN ! ;

\ The length of the `>` or `/>` at the position, byte its first; else 0.
: TAG-END ( ^cursor n -- n )
   {: state byte:n :}
   byte $3E = if 1 exit then
   byte $2F <> if 0 exit then
   state state CURSOR-POSITION @ 1+ BYTE-AHEAD $3E = if 2 else 0 then ;

\ Reads the attributes and the end of a start tag, and answers whether the tag
\ is an empty element's.
: SCAN-OPEN-ATTRIBUTES ( ^cursor -- bool )
   {: state :}
   begin
      state PEEK {: byte:n :}
      state byte TAG-END {: size:n :}
      size 0<> if state size ADVANCE-N size 2 = exit then
      byte XML-SPACE? 0= if
         state state CURSOR-POSITION @
         s" white space, `>` or `/>` after the element name or an attribute"
         s" separate attributes with white space, and end the start tag with `>` or `/>`"
         E-MALFORMED REJECT
      then
      state state AFTER-WHITE TAG-END 0= if state SCAN-ATTRIBUTE then
   again ;

: PUSH-CHECK ( ^cursor -- )
   {: state :}
   state CURSOR-OPEN-DEPTH @ 0= if
      state CURSOR-ROOT-COUNT @ 0<> if
         state state CURSOR-POSITION @
         s" white space, a comment or a processing instruction after the root element"
         s" wrap the elements in one root element"
         E-MALFORMED REJECT
      then
      1 state CURSOR-ROOT-COUNT !
   then
   state state CURSOR-OPEN-DEPTH @ 1+ FRAMES-GROW ;

\ Opens the element whose name was just read; RESOLVE-ELEMENT finds its binding.
: PUSH-FRAME ( ^cursor -- )
   {: state :}
   state state CURSOR-OPEN-DEPTH @ FRAME {: frame :}
   state CURSOR-NAME-OFF @ frame FRAME-NAME !
   state CURSOR-NAME-LEN @ frame FRAME-NAME-U !
   state CURSOR-NS-COUNT @ frame FRAME-NS-COUNT !
   1 state CURSOR-OPEN-DEPTH +! ;

: FRAME-NAME$ ( ^cursor ^frame -- str )
   {: state frame :}
   state frame FRAME-NAME @ frame FRAME-NAME-U @ SPAN$ ;

\ HTML's void elements, separated by spaces.
: VOIDS$ ( -- str )
   s" area base br col embed hr img input link meta source track wbr" ;

\ Whether name, its ASCII letters folded as HTML's are, is a void element's.
: VOID-NAME? ( str -- bool )
   {: name:str :}
   VOIDS$ begin {: list:str :}
      list $20 STR:CUT {: entry:str rest:str more:bool :}
      entry name FOLD-EQUAL? if true exit then
      more 0= if false exit then
      rest
   again ;

\ Whether the element name just read lies again at off of the window.
\ A refill may move the window, so each byte is fetched after it.
: NAME-AHEAD? ( ^cursor n -- bool )
   {: state off:n :}
   state CURSOR-NAME-LEN @ 0 ?do
      state off i + BYTE-AHEAD
      state CURSOR-SOURCE @ state CURSOR-NAME-OFF @ + i + c@
      <> if false unloop exit then
   loop
   true ;

\ The offset of the first byte from off of the window that is not white space.
: WHITE-AHEAD ( ^cursor n -- n )
   {: state off:n :}
   off begin dup state swap BYTE-AHEAD XML-SPACE? while 1+ repeat ;

\ Whether the start tag just read is followed at once by its own end tag,
\ `</`, the same name, optional white space and `>`.
: OWN-END? ( ^cursor -- bool )
   {: state :}
   state s" </" MATCH$ 0= if false exit then
   state CURSOR-POSITION @ 2 + {: at:n :}
   state at NAME-AHEAD? 0= if false exit then
   state at state CURSOR-NAME-LEN @ + WHITE-AHEAD {: past:n :}
   state past BYTE-AHEAD $3E = ;

\ Whether the element name just read, bound to ns, is a void
\ element's of HTML.
: VOID-NAMED? ( ^cursor n -- bool )
   {: state ns:n :}
   state ns URI$ STR:LEN 0<> if false exit then
   state state CURSOR-NAME-OFF @ state CURSOR-NAME-LEN @ SPAN$
   VOID-NAME? ;

\ Whether a reader set by HTML-VOIDS reads the start tag just read as empty:
\ one followed at once by its own end tag is read as XML reads it.
: VOID? ( ^cursor -- bool )
   {: state :}
   state CURSOR-HTML-VOIDS @ 0= if false exit then
   state state CURSOR-NS @ VOID-NAMED? 0= if false exit then
   state OWN-END? 0= ;

: READ-START ( ^cursor -- )
   {: state :}
   state PUSH-CHECK
   state ADVANCE
   state SCAN-ELEMENT-NAME
   state SCAN-OPEN-ATTRIBUTES {: empty:bool :}
   state PUSH-FRAME
   state RESOLVE-ELEMENT
   state CURSOR-NS @ state CURRENT-FRAME FRAME-NS !
   empty state VOID? or if PENDING-EMPTY-END state CURSOR-PENDING ! then
   state XML-KIND:START EVENT-FINISH ;

\ Rejects the reader at off, expecting the open element's end tag.
\ The expected text `</NAME>` names the open element, cut as a found token is.
: END-TAG-REJECT ( ^cursor n str n -- )
   {: state off:n fs:str code:n :}
   state state CURRENT-FRAME FRAME-NAME$ {: name:str :}
   name CAPPED {: len:n form:n :}
   state off REJECT-HEAD
   s" `</" REASON:APPEND
   name STR:DATA len >str REASON:VISIBLE
   form FOUND-CUT = if s" ..." REASON:APPEND then
   s" >`" REASON:APPEND
   state off fs code REJECT-TAIL ;

\ Whether the end tag just read names the open element.
: CLOSES-OPEN? ( ^cursor -- bool )
   {: state :}
   state state CURRENT-FRAME FRAME-NAME$
   state state CURSOR-NAME-OFF @ state CURSOR-NAME-LEN @ SPAN$ BYTES= ;

: MATCH-END-NAME ( ^cursor -- )
   {: state :}
   state CLOSES-OPEN? 0= if
      state state CURSOR-NAME-OFF @
      s" close elements in the reverse of the order they were opened"
      E-MALFORMED END-TAG-REJECT
   then ;

\ Whether a reader set by HTML-VOIDS skips the end tag just read: one of a
\ void element with no namespace that does not close the open element.
: STRAY-VOID? ( ^cursor -- bool )
   {: state :}
   state CURSOR-HTML-VOIDS @ 0= if false exit then
   state CLOSES-OPEN? if false exit then
   state state state CURSOR-NAME-OFF @ 0 LOOKUP-NS VOID-NAMED? ;

\ Passes the open element's name, checked when it was read, where the window
\ holds it at the position and ends it with `>` or white space.
: PASS-OPEN-NAME ( ^cursor ^frame -- bool )
   {: state frame :}
   state frame FRAME-NAME$ {: name:str :}
   state CURSOR-POSITION @ {: at:n :}
   at name STR:LEN + {: end:n :}
   end state CURSOR-SOURCE-LEN @ >= if false exit then
   state CURSOR-SOURCE @ {: from:^ :}
   from end + c@ dup $3E = swap XML-SPACE? or 0= if false exit then
   from at + name STR:LEN >str name BYTES= 0= if false exit then
   at state CURSOR-NAME-OFF !
   name STR:LEN state CURSOR-NAME-LEN !
   end state CURSOR-POSITION !
   true ;

\ Reads an end tag's name; false when the reader skips the tag.
: END-NAME ( ^cursor ^frame -- bool )
   {: state frame :}
   state frame PASS-OPEN-NAME if true exit then
   state SCAN-ELEMENT-NAME
   state STRAY-VOID? if false exit then
   state MATCH-END-NAME true ;

\ Reads an end tag; false when a reader set by HTML-VOIDS skipped it.
: READ-END ( ^cursor -- bool )
   {: state :}
   state CURSOR-OPEN-DEPTH @ 0= if
      state state CURSOR-POSITION @ s" an end tag only after its start tag"
      s" remove the end tag, or write its start tag before it"
      E-MALFORMED REJECT
   then
   state 2 ADVANCE-N
   state CURRENT-FRAME {: frame :}
   state frame END-NAME {: closes:bool :}
   state $3E REQUIRE-AFTER-WHITE
   closes 0= if false exit then
   frame FRAME-NS @ state CURSOR-NS !
   PENDING-POP-NEXT state CURSOR-PENDING !
   state XML-KIND:END EVENT-FINISH
   true ;

: POP-FRAME ( ^cursor -- )
   {: state :}
   state CURRENT-FRAME {: frame :}
   state frame FRAME-NS-COUNT @ POP-BINDINGS
   state frame DROP-KEPT
   -1 state CURSOR-OPEN-DEPTH +!
   PENDING-NONE state CURSOR-PENDING ! ;

: READ-EMPTY-END ( ^cursor -- )
   {: state :}
   state CURRENT-FRAME {: frame :}
   frame FRAME-NAME @ state CURSOR-NAME-OFF !
   frame FRAME-NAME-U @ state CURSOR-NAME-LEN !
   frame FRAME-NS @ state CURSOR-NS !
   PENDING-POP-NEXT state CURSOR-PENDING !
   state XML-KIND:END EVENT-FINISH ;

: TEXT-CONTINUES? ( ^cursor -- bool )
   {: state :}
   state INPUT? if
      state CURSOR-POSITION @ state CURSOR-VALUE-OFF @ -
      CHUNK >= if false exit then
   then
   state BYTE-HERE {: byte:n :}
   byte 0 >= byte $3C <> and ;

: TEXT-SCALAR ( ^cursor -- )
   {: state :}
   state s" ]]>" MATCH$ if
      state state CURSOR-POSITION @ s" text without `]]>`"
      s" write `]]&gt;` for a literal `]]>` in text" E-MALFORMED REJECT
   then
   state CURSOR-OPEN-DEPTH @ 0= if
      state PEEK XML-SPACE? 0= if
         state state CURSOR-POSITION @ s" only white space outside the root element"
         s" move the text inside the root element, or remove it"
         E-MALFORMED REJECT
      then
   then
   state PASS-UNDECLARED if exit then
   state DECODE-TEXT SCAN-DECODE
   state CURSOR-POSITION ! drop ;

\ How many bytes of text the event still takes: an input reader ends it at
\ CHUNK. None outside the root, where TEXT-SCALAR rejects all but white space.
: TEXT-ROOM ( ^cursor -- n )
   {: state :}
   state CURSOR-OPEN-DEPTH @ 0= if 0 exit then
   state INPUT? 0= if MAX-SIZE exit then
   CHUNK state CURSOR-POSITION @ state CURSOR-VALUE-OFF @ - - 0 max ;

\ Passes the bytes of text that stand for themselves, as far as the event may go.
: PASS-TEXT ( ^cursor -- )
   {: state :}
   state CURSOR-POSITION @ {: start:n :}
   state CURSOR-SOURCE-LEN @ start - state TEXT-ROOM min {: size:n :}
   state CURSOR-SOURCE @ start + size >str 0 IN-TEXT PLAIN-PAST
   state CURSOR-POSITION +! ;

: READ-TEXT ( ^cursor -- )
   {: state :}
   state VALUE-BEGIN
   begin
      state PASS-TEXT
      state TEXT-CONTINUES?
   while state TEXT-SCALAR repeat
   state VALUE-END
   state XML-KIND:TEXT EVENT-FINISH ;

: READ-COMMENT ( ^cursor -- )
   {: state :}
   state 4 ADVANCE-N
   state VALUE-BEGIN
   begin state IN-MARKUP PASS state s" -->" MATCH$ 0= while
      state s" --" MATCH$ if
         state state CURSOR-POSITION @ s" `-->` or comment text without `--`"
         s" remove `--` from the comment, or end the comment with `-->`"
         E-MALFORMED REJECT
      then
      state SCAN-SCALAR drop
   repeat
   state VALUE-END
   state 3 ADVANCE-N
   state XML-KIND:COMMENT EVENT-FINISH ;

: READ-CDATA ( ^cursor -- )
   {: state :}
   state CURSOR-OPEN-DEPTH @ 0= if
      state state CURSOR-POSITION @ s" a CDATA section only inside the root element"
      s" move the CDATA section inside the root element, or remove it"
      E-MALFORMED REJECT
   then
   state 9 ADVANCE-N
   state VALUE-BEGIN
   begin state IN-MARKUP PASS state s" ]]>" MATCH$ 0= while
      state SCAN-SCALAR drop
   repeat
   state VALUE-END
   state 3 ADVANCE-N
   state XML-KIND:CDATA EVENT-FINISH ;

\ Whether the declaration starts the document; a plain reader's may follow a BOM.
: DECLARATION-FIRST? ( ^cursor -- bool )
   {: state :}
   state INPUT? if
      state state CURSOR-RAW-OFF @ ABS-OFF
      state INPUT-STREAM STREAM-STARTED @ 1- = exit
   then
   state CURSOR-RAW-OFF @ 0= if true exit then
   state CURSOR-SOURCE-MODE @ MODE-LEGACY-UTF8 MODE-EQ 0= if false exit then
   state CURSOR-RAW-OFF @ 3 = if
      state 0 3 SPAN$ s\" \xEF\xBB\xBF" BYTES= exit
   then
   false ;

: DECLARATION-POSITION ( ^cursor -- )
   {: state :}
   state DECLARATION-FIRST? 0= if
      state state CURSOR-RAW-OFF @ s" `<?xml` only at the start of the document"
      s" move the XML declaration to the start of the document, or remove it"
      E-MALFORMED REJECT
   then ;

: DECLARATION-NAME? ( ^cursor n str -- bool )
   {: state index:n name:str :}
   state state index ATTRIBUTE name NAME-MATCH? ;

: DECLARATION-VALUE$ ( ^cursor n -- str )
   {: state index:n :}
   state state index ATTRIBUTE ATTRIBUTE-VALUE$ ;

: DECLARATION-NAME-OFF ( ^cursor n -- n )
   ATTRIBUTE ATTRIBUTE-NAME @ ;

: DECLARATION-VALUE-OFF ( ^cursor n -- n )
   ATTRIBUTE ATTRIBUTE-VALUE @ ;

: VERSION-CHECK ( ^cursor -- )
   {: state :}
   state CURSOR-ATTR-COUNT @ 0= if
      state state CURSOR-POSITION @ s\" `version=\q1.0\q`"
      s\" write `version=\q1.0\q` after `<?xml`" E-MALFORMED REJECT
   then
   state 0 s" version" DECLARATION-NAME? 0= if
      state state 0 DECLARATION-NAME-OFF s" `version` as the first attribute"
      s\" write `version=\q1.0\q` before the declaration's other attributes"
      E-MALFORMED REJECT
   then
   state 0 DECLARATION-VALUE$ s" 1.0" BYTES= 0= if
      state state 0 DECLARATION-VALUE-OFF s" `1.0`"
      s\" declare `version=\q1.0\q`: the reader reads XML 1.0" E-ENCODING REJECT
   then ;

: ENCODING-REQUIRED? ( ^cursor -- bool )
   CURSOR-SOURCE-MODE @ dup MODE-SOURCE-ASCII MODE-EQ
   over MODE-SOURCE-UTF16-LE-DECL MODE-EQ or
   swap MODE-SOURCE-UTF16-BE-DECL MODE-EQ or ;

: UTF8-OR-ASCII? ( ^cursor -- bool )
   {: state :}
   state 1 DECLARATION-VALUE$ s" UTF-8" FOLD-EQUAL? if true exit then
   state 1 DECLARATION-VALUE$ s" US-ASCII" FOLD-EQUAL? 0= if
      false exit
   then
   state INPUT? if
      state INPUT-STREAM STREAM-STARTED @ 1 <>
   else
      state SOURCE$ s\" \xEF\xBB\xBF" SRC-STARTS?
   then if
      state state 1 DECLARATION-VALUE-OFF
      s" `UTF-8` after a UTF-8 byte order mark"
      s\" declare `encoding=\qUTF-8\q`, or remove the byte order mark"
      E-ENCODING REJECT
   then
   state 0 ASCII-WINDOW
   state INPUT? if MODE-INPUT-ASCII else MODE-LEGACY-ASCII then
   state CURSOR-SOURCE-MODE !
   true ;

\ Only a UTF-16 document without a byte order mark reaches this: a US-ASCII
\ source reader is one whose declaration names its encoding.
: ENCODING-MISSING ( ^cursor n -- )
   {: state off:n :}
   state off s" `encoding` after `version`"
   s\" declare `encoding=\qUTF-16LE\q` or `encoding=\qUTF-16BE\q`, as the document's bytes are"
   E-ENCODING REJECT ;

\ The expected text and the fix of a declared encoding the reader's mode does
\ not take.
: ENCODING-TEXTS ( mode -- str str ) {: mode:mode :}
   mode MODE-SOURCE-UTF16-LE-BOM MODE-EQ
   mode MODE-SOURCE-UTF16-BE-BOM MODE-EQ or if
      s" `UTF-16`, as the byte order mark shows"
      s\" declare `encoding=\qUTF-16\q`" exit
   then
   mode MODE-SOURCE-UTF16-LE-DECL MODE-EQ if
      s" `UTF-16LE`, the encoding of the document's bytes"
      s\" declare `encoding=\qUTF-16LE\q`" exit
   then
   mode MODE-SOURCE-UTF16-BE-DECL MODE-EQ if
      s" `UTF-16BE`, the encoding of the document's bytes"
      s\" declare `encoding=\qUTF-16BE\q`" exit
   then
   s" `UTF-8` or `US-ASCII`"
   s\" save the document as UTF-8 and declare `encoding=\qUTF-8\q`" ;

: ENCODING-CHECK ( ^cursor -- n )
   {: state :}
   state CURSOR-ATTR-COUNT @ 1 = if
      state ENCODING-REQUIRED? if state state CURSOR-POSITION @ ENCODING-MISSING then
      1 exit
   then
   state 1 s" encoding" DECLARATION-NAME? 0= if
      state ENCODING-REQUIRED? if
         state state 1 DECLARATION-NAME-OFF ENCODING-MISSING
      then
      1 exit
   then
   state CURSOR-SOURCE-MODE @ MATCH mode
      legacy-utf8 OF state UTF8-OR-ASCII? ENDOF
      source-utf8 OF
         state 1 DECLARATION-VALUE$ s" UTF-8" FOLD-EQUAL? ENDOF
      source-utf16-le-bom OF
         state 1 DECLARATION-VALUE$ s" UTF-16" FOLD-EQUAL? ENDOF
      source-utf16-be-bom OF
         state 1 DECLARATION-VALUE$ s" UTF-16" FOLD-EQUAL? ENDOF
      source-utf16-le-decl OF
         state 1 DECLARATION-VALUE$ s" UTF-16LE" FOLD-EQUAL? ENDOF
      source-utf16-be-decl OF
         state 1 DECLARATION-VALUE$ s" UTF-16BE" FOLD-EQUAL? ENDOF
      input-utf8 OF state UTF8-OR-ASCII? ENDOF
      source-ascii OF
         state 1 DECLARATION-VALUE$ s" US-ASCII" FOLD-EQUAL? ENDOF
      legacy-ascii OF state UTF8-OR-ASCII? ENDOF
      input-ascii OF state UTF8-OR-ASCII? ENDOF
   ;MATCH
   0= if
      state state 1 DECLARATION-VALUE-OFF
      state CURSOR-SOURCE-MODE @ ENCODING-TEXTS E-ENCODING REJECT
   then
   2 ;

: DECLARATION-START? ( ^cursor -- bool )
   {: state :}
   state s" <?xml" MATCH$ 0= if false exit then
   state INPUT? if state 6 INPUT-ENSURE drop then
   state CURSOR-SOURCE-LEN @ 6 < if false exit then
   state 5 AT XML-SPACE? ;

: BOMLESS-DECLARATION ( ^cursor -- )
   {: state :}
   state CURSOR-POSITION @ state swap ABS-OFF 0<> if exit then
   state CURSOR-SOURCE-MODE @ MODE-SOURCE-UTF16-LE-DECL MODE-EQ
   state CURSOR-SOURCE-MODE @ MODE-SOURCE-UTF16-BE-DECL MODE-EQ or 0= if
      exit
   then
   state DECLARATION-START? 0= if
      state state CURSOR-POSITION @
      s" an XML declaration, which a UTF-16 document without a byte order mark begins with"
      s\" begin the document with `<?xml version=\q1.0\q encoding=\qUTF-16LE\q?>` or its `UTF-16BE` form, or with a byte order mark"
      E-ENCODING REJECT
   then ;

: STANDALONE-CHECK ( ^cursor n -- )
   {: state index:n :}
   state CURSOR-ATTR-COUNT @ index = if exit then
   state CURSOR-ATTR-COUNT @ index 1+ <> if
      state state index 1+ DECLARATION-NAME-OFF
      s" `?>` to end the XML declaration"
      s" write only `version`, `encoding` and `standalone`, in that order"
      E-MALFORMED REJECT
   then
   state index s" standalone" DECLARATION-NAME? 0= if
      state state index DECLARATION-NAME-OFF
      s" `standalone` as the declaration's last attribute"
      s" correct the attribute's name, or remove the attribute"
      E-MALFORMED REJECT
   then
   state index DECLARATION-VALUE$ {: value:str :}
   value s" yes" BYTES= value s" no" BYTES= or 0= if
      state state index DECLARATION-VALUE-OFF
      s" `yes` or `no`" s" write `yes` or `no` as `standalone`'s value"
      E-MALFORMED REJECT
   then ;

: DECLARATION-GAP ( ^cursor -- )
   {: state :}
   state EOF? if
      state state CURSOR-POSITION @ s" `?>` to end the XML declaration"
      s" end the declaration with `?>`" E-TRUNCATED REJECT
   then
   state WHITE? 0= if
      state state CURSOR-POSITION @ s" white space or `?>`"
      s" separate the declaration's attributes with a space"
      E-MALFORMED REJECT
   then
   state SKIP-WHITE ;

\ The content, as a PI's, starts past the white space after the target.
: READ-DECLARATION ( ^cursor -- )
   {: state :}
   state DECLARATION-POSITION
   state state CURSOR-NAME-OFF @ state CURSOR-NAME-LEN @ SPAN$ s" xml" BYTES= 0= if
      state state CURSOR-NAME-OFF @ s" `xml` in lower case"
      s" begin the XML declaration with `<?xml`" E-MALFORMED REJECT
   then
   state s" ?>" MATCH$ 0= if state DECLARATION-GAP then
   state VALUE-BEGIN
   begin state s" ?>" MATCH$ 0= while
      state SCAN-ATTRIBUTE
      state s" ?>" MATCH$ 0= if state DECLARATION-GAP then
   repeat
   state VERSION-CHECK
   state state ENCODING-CHECK STANDALONE-CHECK
   state VALUE-END ;

: READ-PI-CONTENT ( ^cursor -- )
   {: state :}
   state EOF? if
      state state CURSOR-POSITION @
      s" `?>` to end the processing instruction"
      s" end the processing instruction with `?>`" E-TRUNCATED REJECT
   then
   state s" ?>" MATCH$ 0= if
      state WHITE? 0= if
         state state CURSOR-POSITION @ s" white space or `?>` after the target"
         s" put a space between the target and the instruction's content"
         E-MALFORMED REJECT
      then
      state SKIP-WHITE
   then
   state VALUE-BEGIN
   begin state IN-MARKUP PASS state s" ?>" MATCH$ 0= while
      state SCAN-SCALAR drop
   repeat
   state VALUE-END ;

: READ-PI ( ^cursor -- )
   {: state :}
   state 2 ADVANCE-N
   state SCAN-NAME
   state CURSOR-NAME-LEN ! state CURSOR-NAME-OFF !
   state state CURSOR-NAME-OFF @ state CURSOR-NAME-LEN @ SPAN$
   s" xml" FOLD-EQUAL? if
      state READ-DECLARATION
   else
      state READ-PI-CONTENT
   then
   state 2 ADVANCE-N
   state XML-KIND:PI EVENT-FINISH ;

\ Requires white space before the part of a DOCTYPE that s names, and skips it.
: DOCTYPE-GAP ( ^cursor str -- )
   {: state es:str :}
   state WHITE? 0= if
      state state CURSOR-POSITION @ es
      s" separate the parts of the `<!DOCTYPE` with white space" E-MALFORMED REJECT
   then
   state SKIP-WHITE ;

\ Passes a quoted name of a DTD, which the document then has.
: DOCTYPE-LITERAL ( ^cursor -- )
   {: state :}
   state s" white space and a quoted name of the DTD" DOCTYPE-GAP
   state PEEK {: quote:n :}
   quote QUOTE? 0= if
      state state CURSOR-POSITION @ s" the DTD's name in quotes"
      s\" write the name between `\"` or `'` quotes" E-MALFORMED REJECT
   then
   state ADVANCE
   begin state PEEK quote <> while state SCAN-SCALAR drop repeat
   state ADVANCE
   true state CURSOR-DTD ! ;

\ Passes a DOCTYPE, which gives no event. It may name a DTD, which is not
\ read; one that holds declarations is rejected, as they may change what the
\ document says.
: SKIP-DOCTYPE ( ^cursor -- )
   {: state :}
   state CURSOR-ROOT-COUNT @ 0<> state CURSOR-DOCTYPE @ or if
      state state CURSOR-POSITION @ s" one `<!DOCTYPE`, before the root element"
      s" remove this `<!DOCTYPE`" E-MALFORMED REJECT
   then
   true state CURSOR-DOCTYPE !
   state 9 ADVANCE-N
   state s" white space after `<!DOCTYPE`" DOCTYPE-GAP
   state SCAN-NAME 2drop
   state SKIP-WHITE
   state s" SYSTEM" MATCH$ if
      state 6 ADVANCE-N state DOCTYPE-LITERAL
   else
      state s" PUBLIC" MATCH$ if
         state 6 ADVANCE-N state DOCTYPE-LITERAL state DOCTYPE-LITERAL
      then
   then
   state SKIP-WHITE
   state PEEK $5B = if
      state state CURSOR-POSITION @ s" `>` to end the `<!DOCTYPE`"
      s" remove the declarations between `[` and `]`: the reader reads no DTD"
      E-DTD REJECT
   then
   state $3E REQUIRE-BYTE ;

\ Reads the `<!` at the position; false for a DOCTYPE, which gives no event.
: READ-DECLARED ( ^cursor -- bool )
   {: state :}
   state s" <!DOCTYPE" MATCH$ if state SKIP-DOCTYPE false exit then
   state s" <!--" MATCH$ if state READ-COMMENT true exit then
   state s" <![CDATA[" MATCH$ if state READ-CDATA true exit then
   state state CURSOR-POSITION @ s" `<!--` or `<![CDATA[`"
   s" write `<!--` for a comment or `<![CDATA[` for character data"
   E-MALFORMED REJECT ;

\ Reads the markup whose `<` is at the position; false when it gives no event.
: READ-MARKUP ( ^cursor -- bool )
   {: state :}
   state state CURSOR-POSITION @ 1+ BYTE-AHEAD {: byte:n :}
   byte $2F = if state READ-END exit then
   byte $21 = if state READ-DECLARED exit then
   byte $3F = if state READ-PI true exit then
   state READ-START true ;

: READ-EOF ( ^cursor -- )
   {: state :}
   state CURSOR-OPEN-DEPTH @ 0<> if
      state state CURSOR-SOURCE-LEN @
      s" write the rest of the document, closing each open element"
      E-TRUNCATED END-TAG-REJECT
   then
   state CURSOR-ROOT-COUNT @ 1 <> if
      state state CURSOR-SOURCE-LEN @ s" a root element"
      s" write one root element that holds the document's content"
      E-MALFORMED REJECT
   then
   state XML-KIND:EOF EVENT-FINISH ;

: INPUT-PREPARE ( ^cursor -- )
   {: state :}
   state INPUT? 0= if exit then
   state CURSOR-POSITION @ 0= if
      state INPUT-STREAM {: stream :}
      stream STREAM-STARTED @ 0= if
         state 1 INPUT-ENSURE drop
         state CURSOR-SOURCE-MODE @ UTF16-SOURCE? 0= if state BOM then
         state CURSOR-POSITION @ 1+ stream STREAM-STARTED !
      then
   then
   state INPUT-REBASE ;

\ Reads the next item; false when it skipped an end tag or a DOCTYPE, which
\ give no event.
: READ-ITEM ( ^cursor -- bool )
   {: state :}
   state INPUT-PREPARE
   state EVENT-RESET
   state BOMLESS-DECLARATION
   state CURSOR-PENDING @ PENDING-EMPTY-END PENDING-EQ if
      state READ-EMPTY-END true exit
   then
   state BYTE-HERE {: byte:n :}
   byte 0 < if state READ-EOF true exit then
   byte $3C <> if state READ-TEXT true exit then
   state READ-MARKUP ;

: READ-EVENT ( ^cursor -- )
   {: state :}
   state CURSOR-PENDING @ PENDING-POP-NEXT PENDING-EQ if
      state POP-FRAME
   then
   begin state READ-ITEM until ;

: NEXT-STATE ( ^cursor -- kind )
   {: state :}
   state LIVE
   true state CURSOR-FAILED !
   state READ-EVENT
   false state CURSOR-FAILED !
   state CURSOR-TOKEN-KIND @ ;

: TEXT-MODE ( ^cursor -- n )
   CURSOR-TOKEN-KIND @ MATCH kind
      start OF E-STATE throw ENDOF
      end OF E-STATE throw ENDOF
      text OF DECODE-TEXT ENDOF
      comment OF DECODE-RAW ENDOF
      pi OF DECODE-RAW ENDOF
      cdata OF DECODE-RAW ENDOF
      eof OF E-STATE throw ENDOF
   ;MATCH ;

: CONTENT-STATE ( ^cursor -- off len )
   {: state :}
   state LIVE
   state TEXT-MODE drop
   state state CURSOR-VALUE-OFF @ ABS-OFF >OFF state CURSOR-VALUE-LEN @ >LEN ;

: TEXT-STATE ( ^cursor ^VEC:vector<u8> -- )
   {: state v:^ :}
   state LIVE
   state TEXT-MODE {: mode:n :}
   state state CURSOR-VALUE-OFF @ state CURSOR-VALUE-LEN @ SPAN$
   mode v DECODE-INTO ;

public
: NEXT ( XML:reader -- XML:reader kind )
   STATE NEXT-STATE ;

: CONTENT ( XML:reader -- XML:reader off len )
   STATE CONTENT-STATE ;

: TEXT ( XML:reader ^VEC:vector<u8> -- XML:reader )
   DECODE-ARGS TEXT-STATE ;

: HTML-VOIDS ( XML:reader -- XML:reader )
   STATE true swap CURSOR-HTML-VOIDS ! ;

;package
