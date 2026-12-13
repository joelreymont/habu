\ cms.f - package CMS: the content a CMS SignedData (RFC 5652 5.1) carries,
\ copied from one descriptor to another; no signature or certificate is read.
\ The walk is a state machine over the BER (X.690 8.1): ContentInfo SEQUENCE,
\ contentType OID (id-signedData), [0], SignedData SEQUENCE, version INTEGER
\ (skipped), digestAlgorithms SET (skipped whole), encapContentInfo SEQUENCE,
\ eContentType OID (any), then the encapContentInfo's end (a detached
\ signature) or [0] and the eContent OCTET STRING, whose primitive pieces at
\ any depth are written in order. A structural state takes a header or a
\ container's end; a state inside a primitive takes the bytes one read gave.
\ The containers open around the cursor are a vector, one entry per container:
\ the input offset at which the innermost definite container around it ends,
\ and whether it is itself indefinite, closed by an end-of-contents. A read is
\ checked against the innermost entry alone, so a step costs the same at any
\ depth. A header is read a byte at a time, except a long length's octets,
\ read in one go once their count is known, and contents at most CHUNK bytes
\ at a time, so nothing is read past the eContent's end.
\ STORAGE CLASS. CALLER-OWNED: CONTENT's reader and vector, freed before it
\ returns or throws.
require src/lib/error.f
require src/lib/fd.f
require src/lib/heap.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/span.f
require src/lib/string.f

package CMS
public
-10130 constant E-FIRST
-10139 constant E-LAST
-10130 s" not a CMS SignedData whose BER this reader takes, or one that ends before its content"
   ERROR:CODE E-FORMAT
private

$2000 constant CHUNK
-1 constant INDEFINITE
\ The end of an entry no definite container is around: the largest cell, which
\ the offset never reaches.
$7FFFFFFFFFFFFFFF constant NO-END

\ The tags this walk names, X.690 8.1.2: bit 6 marks a constructed encoding.
$02 constant T-INTEGER
$04 constant T-OCTETS
$06 constant T-OID
$24 constant T-OCTETS-CONS
$30 constant T-SEQUENCE
$31 constant T-SET
$A0 constant T-EXPLICIT
$20 constant CONSTRUCTED

\ Containers open once the SignedData SEQUENCE is entered, and once the [0]
\ around the eContent is.
3 constant SIGNED-DEPTH
5 constant TAGGED-DEPTH

\ id-signedData, 1.2.840.113549.1.7.2, as its OID's content bytes.
: SIGNED-DATA$ ( -- str ) s\" \x2A\x86\x48\x86\xF7\x0D\x01\x07\x02" ;

STRUCTURE container DERIVE addr
   FIELD end n
   FIELD indefinite bool
;STRUCTURE

\ offset: the bytes read since CONTENT began.
STRUCTURE reader DERIVE addr
   FIELD source fd
   FIELD sink fd
   FIELD opens ^VEC:vector<container>
   FIELD offset n
   FIELD ident n
   FIELD size n
   FIELD left n
   FIELD wrote n
   BUFFER chunk CHUNK
;STRUCTURE

ENUM state DERIVE eq
   outer kind kind-bytes explicit signed version version-bytes
   digests digest-set digest-bytes encap etype etype-bytes tagged
   econtent pieces piece ended detached
;ENUM

ENUM event header end ;ENUM

: FORMAT ( -- ) E-FORMAT throw ;

: OPENS ( ^reader -- ^VEC:vector<container> ) READER-OPENS @ ;
: DEPTH ( ^reader -- n ) OPENS VEC:COUNT ;
: TOP ( ^reader -- ^container ) OPENS dup VEC:COUNT 1 - VEC:AT ;
: OFFSET ( ^reader -- n ) READER-OFFSET @ ;
: TAG ( ^reader -- n ) READER-IDENT @ ;
: SIZE ( ^reader -- n ) READER-SIZE @ ;
: LEFT ( ^reader -- n ) READER-LEFT @ ;

: END ( ^reader -- n ) {: r:^ :}
   r DEPTH 0= if NO-END exit then
   r TOP CONTAINER-END @ ;

\ More bytes than are left before the innermost definite end are malformed;
\ comparing with the end minus the offset keeps offset plus n within NO-END.
: FITS ( ^reader n -- ) {: r:^ len:n :}
   len r END r OFFSET - > if FORMAT then ;

: CONSUME ( ^reader n -- ) {: r:^ len:n :}
   r len FITS
   r OFFSET len + r READER-OFFSET ! ;

\ Fills the chunk's first n bytes; the input ending first is malformed.
: TAKE ( ^reader n -- ) {: r:^ len:n :}
   r READER-SOURCE @ r READER-CHUNK len SPAN:TAKE FD:READ-EXACT
   MATCH FD:fill
      full OF ENDOF
      eof OF drop FORMAT ENDOF
   ;MATCH
   r len CONSUME ;

: BYTE ( ^reader -- n ) dup 1 TAKE READER-CHUNK 0 SPAN:U8@ ;

\ X.690 8.1.2.4: low five bits all set put the tag number in the bytes after,
\ each but the last with its top bit set. Only the first byte is kept, which
\ then matches no tag this walk names.
: IDENTIFIER ( ^reader -- n ) {: r:^ :}
   r BYTE dup $1F and $1F = if
      begin r BYTE $80 and 0= until
   then ;

\ X.690 8.1.3: below $80 the length, $80 indefinite, else the count of
\ big-endian length bytes after it; $FF is reserved.
: LENGTH ( ^reader -- n ) {: r:^ :}
   r BYTE {: b:n :}
   b $80 < if b exit then
   b $80 = if INDEFINITE exit then
   b $80 - {: k:n :}
   k 8 > if FORMAT then
   r k TAKE
   0 k 0 ?do 8 lshift r READER-CHUNK i SPAN:U8@ or loop
   dup 0 < if FORMAT then ;

: CLOSE ( ^reader -- event )
   OPENS dup VEC:COUNT 1 - VEC:RESIZE-N construct event end ;

\ X.690 8.1.5: after tag 0 one length octet 0, which only an indefinite
\ container holds.
: END-OF-CONTENTS ( ^reader -- event ) {: r:^ :}
   r BYTE 0<> if FORMAT then
   r DEPTH 0= if FORMAT then
   r TOP CONTAINER-INDEFINITE @ 0= if FORMAT then
   r CLOSE ;

\ X.690 8.1.3.2: only a constructed encoding is indefinite.
: CHECK-SIZE ( ^reader n n -- ) {: r:^ tag:n len:n :}
   len INDEFINITE = if
      tag CONSTRUCTED and 0= if FORMAT then exit
   then
   r len FITS ;

\ A used-up definite container ends before any byte is read.
: EVENT ( ^reader -- event ) {: r:^ :}
   r DEPTH 0<> if
      r TOP CONTAINER-INDEFINITE @ 0= r END r OFFSET = and if r CLOSE exit then
   then
   r IDENTIFIER {: tag:n :}
   tag 0= if r END-OF-CONTENTS exit then
   r LENGTH {: len:n :}
   r tag len CHECK-SIZE
   tag r READER-IDENT ! len r READER-SIZE !
   construct event header ;

\ The next bytes of the open primitive, at most CHUNK.
: PART ( ^reader -- n ) {: r:^ :}
   r LEFT CHUNK min {: len:n :}
   r len TAKE
   r LEFT len - r READER-LEFT !
   len ;

: WANT ( ^reader event n -- ) {: r:^ ev:event tag:n :}
   ev MATCH event
      header OF r TAG tag <> if FORMAT then ENDOF
      end OF FORMAT ENDOF
   ;MATCH ;

\ An indefinite container ends where the innermost definite one around it does.
: ENTER ( ^reader -- ) {: r:^ :}
   r SIZE INDEFINITE = {: loose:bool :}
   loose if r END else r OFFSET r SIZE + then {: at:n :}
   r OPENS VEC:PUSH {: c:^ :}
   at c CONTAINER-END ! loose c CONTAINER-INDEFINITE ! ;
: PRIMITIVE ( ^reader -- ) {: r:^ :} r SIZE r READER-LEFT ! ;

: ON-OUTER ( ^reader event -- state ) {: r:^ ev:event :}
   r ev T-SEQUENCE WANT r ENTER construct state kind ;

: ON-KIND ( ^reader event -- state ) {: r:^ ev:event :}
   r ev T-OID WANT
   r SIZE SIGNED-DATA$ STR:LEN <> if FORMAT then
   r PRIMITIVE construct state kind-bytes ;

\ KIND admitted only id-signedData's length, which one PART reads whole.
: ON-KIND-BYTES ( ^reader n -- state ) {: r:^ len:n :}
   r READER-CHUNK len SPAN:TAKE SPAN:$ SIGNED-DATA$ STR:= 0= if FORMAT then
   construct state explicit ;

: ON-EXPLICIT ( ^reader event -- state ) {: r:^ ev:event :}
   r ev T-EXPLICIT WANT r ENTER construct state signed ;

: ON-SIGNED ( ^reader event -- state ) {: r:^ ev:event :}
   r ev T-SEQUENCE WANT r ENTER construct state version ;

: ON-VERSION ( ^reader event -- state ) {: r:^ ev:event :}
   r ev T-INTEGER WANT r PRIMITIVE construct state version-bytes ;

: ON-VERSION-BYTES ( ^reader n -- state ) drop
   LEFT 0= if construct state digests else construct state version-bytes then ;

: ON-DIGESTS ( ^reader event -- state ) {: r:^ ev:event :}
   r ev T-SET WANT r ENTER construct state digest-set ;

\ Every element inside the SET is walked and dropped.
: ON-DIGEST-SET ( ^reader event -- state ) {: r:^ ev:event :}
   ev MATCH event
      header OF
         r TAG CONSTRUCTED and 0<> if
            r ENTER construct state digest-set
         else
            r PRIMITIVE construct state digest-bytes
         then
      ENDOF
      end OF
         r DEPTH SIGNED-DEPTH = if
            construct state encap
         else
            construct state digest-set
         then
      ENDOF
   ;MATCH ;

: ON-DIGEST-BYTES ( ^reader n -- state ) drop
   LEFT 0= if construct state digest-set else construct state digest-bytes then ;

: ON-ENCAP ( ^reader event -- state ) {: r:^ ev:event :}
   r ev T-SEQUENCE WANT r ENTER construct state etype ;

: ON-ETYPE ( ^reader event -- state ) {: r:^ ev:event :}
   r ev T-OID WANT r PRIMITIVE construct state etype-bytes ;

: ON-ETYPE-BYTES ( ^reader n -- state ) drop
   LEFT 0= if construct state tagged else construct state etype-bytes then ;

\ The encapContentInfo ending here holds no eContent: a detached signature.
: ON-TAGGED ( ^reader event -- state ) {: r:^ ev:event :}
   ev MATCH event
      header OF
         r TAG T-EXPLICIT <> if FORMAT then
         r ENTER construct state econtent
      ENDOF
      end OF construct state detached ENDOF
   ;MATCH ;

\ An OCTET STRING's header inside the eContent: a primitive one's bytes come
\ next, a constructed one holds more of them.
: OCTETS ( ^reader -- state ) {: r:^ :}
   r TAG T-OCTETS = if r PRIMITIVE construct state piece exit then
   r TAG T-OCTETS-CONS = if r ENTER construct state pieces exit then
   FORMAT ;

: ON-ECONTENT ( ^reader event -- state ) {: r:^ ev:event :}
   ev MATCH event
      header OF r OCTETS ENDOF
      end OF FORMAT ENDOF
   ;MATCH ;

\ Back at the [0]'s depth the eContent is over.
: AFTER-PIECE ( ^reader -- state )
   DEPTH TAGGED-DEPTH = if construct state ended else construct state pieces then ;

: ON-PIECES ( ^reader event -- state ) {: r:^ ev:event :}
   ev MATCH event
      header OF r OCTETS ENDOF
      end OF r AFTER-PIECE ENDOF
   ;MATCH ;

: ON-PIECE ( ^reader n -- state ) {: r:^ len:n :}
   r READER-SINK @ r READER-CHUNK len SPAN:TAKE SPAN:$ FD:WRITE-FULL
   r READER-WROTE @ len + r READER-WROTE !
   r LEFT 0<> if construct state piece exit then
   r AFTER-PIECE ;

\ One move: the state's input read and its transition run, or a final state
\ answered as it is, with true.
: STEP ( ^reader state -- state bool ) {: r:^ s:state :}
   s MATCH state
      outer OF r r EVENT ON-OUTER false ENDOF
      kind OF r r EVENT ON-KIND false ENDOF
      kind-bytes OF r r PART ON-KIND-BYTES false ENDOF
      explicit OF r r EVENT ON-EXPLICIT false ENDOF
      signed OF r r EVENT ON-SIGNED false ENDOF
      version OF r r EVENT ON-VERSION false ENDOF
      version-bytes OF r r PART ON-VERSION-BYTES false ENDOF
      digests OF r r EVENT ON-DIGESTS false ENDOF
      digest-set OF r r EVENT ON-DIGEST-SET false ENDOF
      digest-bytes OF r r PART ON-DIGEST-BYTES false ENDOF
      encap OF r r EVENT ON-ENCAP false ENDOF
      etype OF r r EVENT ON-ETYPE false ENDOF
      etype-bytes OF r r PART ON-ETYPE-BYTES false ENDOF
      tagged OF r r EVENT ON-TAGGED false ENDOF
      econtent OF r r EVENT ON-ECONTENT false ENDOF
      pieces OF r r EVENT ON-PIECES false ENDOF
      piece OF r r PART ON-PIECE false ENDOF
      ended OF construct state ended true ENDOF
      detached OF construct state detached true ENDOF
   ;MATCH ;

: WALK ( ^reader -- n bool ) {: r:^ :}
   construct state outer
   begin r swap STEP until
   STATE-ENDED STATE-EQ if r READER-WROTE @ true else 0 false then ;

: WALK-OPEN ( ^reader -- n bool ) {: r:^ :}
   HEAP:ALLOCATOR 0 [type] container VEC:NEW r READER-OPENS !
   [: r WALK ;] [: r OPENS VEC:DELETE ;] finally ;

public

\ Reads a ContentInfo holding a SignedData from the first descriptor, from its
\ offset, and writes the eContent to the second: the bytes written and true, or
\ 0 false for a detached signature. Reads nothing past the eContent's end; a
\ throw leaves what was written. A host fault keeps FD's code (E-FS-IO).
: CONTENT ( fd fd -- n bool ) {: in:fd out:fd :}
   HEAP:ALLOCATOR [type] reader ALLOC:NEW {: r:^ :}
   in r READER-SOURCE ! out r READER-SINK !
   [: r WALK-OPEN ;] [: HEAP:ALLOCATOR r ALLOC:DELETE ;] finally ;

;package
