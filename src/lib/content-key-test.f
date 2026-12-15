\ content-key-test.f - package CONTENT-KEY-TEST: focused tests for content-key
\ folds and file keys, through CONTENT-KEY's public words only. The build
\ seals CONTENT-KEY, so no test reopens it: where a case concerns the fragment
\ encoding, it compares the keys of folds built to tell encodings apart.
\ Run: bin/hb --load src/lib/content-key-test.f

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/content-key.f

package CONTENT-KEY-TEST
private

64 constant CKT-KEY-LEN

variable CKT-ROOT-U
variable CKT-SRC-U

create CKT-ROOT PATH-CAP allot
create CKT-SRC PATH-CAP allot
create CKT-COPY-PATH PATH-CAP allot
create CKT-KEY1 80 allot
create CKT-KEY2 80 allot
create CKT-SEQ-A 80 allot
create CKT-SEQ-B 80 allot
create CKT-INT-A 80 allot
create CKT-INT-B 80 allot


: CKT-COPY! ( str ^u8 ^n -- ) {: s:str dst:^ lenp:^ :}
   s STR:DATA dst s STR:LEN BYTE-COPY
   s STR:LEN lenp ! ;

: CKT-PATH! ( str str ^u8 ^n -- )
   {: ps:str ns:str dst:^ lenp:^ :}
   ps ns dst FS:JOIN-PATH lenp ! ;

: CKT-ROOT$ ( -- str )
   CKT-ROOT CKT-ROOT-U @ >str ;

: CKT-SRC$ ( -- str )
   CKT-SRC CKT-SRC-U @ >str ;

: CKT-SETUP ( -- )
   FS:CLEANUP-RESET
   s" habu-content-key" FS:MKTEMP-DIR CKT-ROOT CKT-ROOT-U CKT-COPY!
   CKT-ROOT$ FS:CLEANUP-TREE+
   CKT-ROOT$ s" src.f" CKT-SRC CKT-SRC-U CKT-PATH! ;

: CKT-CLEANUP ( -- )
   FS:CLEANUP-RUN
   CKT-ROOT$ FS:EXISTS? TFALSE ;

\ Two folds run one after the other, then the same two run overlapping: the
\ second opened inside the first and the two folded into in turn, as a key
\ derived inside another key's derivation does. The runs must agree: a fold's
\ bytes belong to its own token. A single shared accumulator answers one wrong
\ key for both folds, which fails these equalities and the guard that the two
\ keys differ.
: CKT-SEQ-A-BODY ( CONTENT-KEY:fold -- )
   s" alpha-1" CONTENT-KEY:TEXT+
   s" alpha-2" CONTENT-KEY:TEXT+
   CKT-SEQ-A CONTENT-KEY:FINAL-HEX ;

: CKT-SEQ-B-BODY ( CONTENT-KEY:fold -- )
   s" beta-1" CONTENT-KEY:TEXT+
   s" beta-2" CONTENT-KEY:TEXT+
   CKT-SEQ-B CONTENT-KEY:FINAL-HEX ;

: CKT-FOLD-SEQUENTIAL ( -- )
   [: CKT-SEQ-A-BODY ;] CONTENT-KEY:WITH-FOLD
   [: CKT-SEQ-B-BODY ;] CONTENT-KEY:WITH-FOLD ;

: CKT-INNER-BODY ( CONTENT-KEY:fold CONTENT-KEY:fold -- CONTENT-KEY:fold )
   s" beta-1" CONTENT-KEY:TEXT+
   swap
   s" alpha-2" CONTENT-KEY:TEXT+
   swap
   s" beta-2" CONTENT-KEY:TEXT+
   CKT-INT-B CONTENT-KEY:FINAL-HEX ;

: CKT-OUTER-BODY ( CONTENT-KEY:fold -- )
   s" alpha-1" CONTENT-KEY:TEXT+
   [: CKT-INNER-BODY ;] CONTENT-KEY:WITH-FOLD
   CKT-INT-A CONTENT-KEY:FINAL-HEX ;

: CKT-FOLD-OVERLAPPED ( -- )
   [: CKT-OUTER-BODY ;] CONTENT-KEY:WITH-FOLD ;

: CKT-FOLD-OVERLAP-MATCHES ( -- )
   CKT-FOLD-SEQUENTIAL
   CKT-FOLD-OVERLAPPED
   CKT-SEQ-A CKT-KEY-LEN >str CKT-INT-A CKT-KEY-LEN >str STR:= TTRUE
   CKT-SEQ-B CKT-KEY-LEN >str CKT-INT-B CKT-KEY-LEN >str STR:= TTRUE
   \ and the two keys are genuinely different keys, so the equalities above are
   \ not both passing on one repeated value.
   CKT-SEQ-A CKT-KEY-LEN >str CKT-SEQ-B CKT-KEY-LEN >str STR:= TFALSE
   CKT-INT-A CKT-KEY-LEN >str CKT-INT-B CKT-KEY-LEN >str STR:= TFALSE ;

\ Each fold owns its scope storage, so 64 folds open at once all fold and
\ finish, each to the key one lone fold of the same text gives.
64 constant CKT-NEST-N

variable CKT-NEST-DONE

: CKT-NEST-TEXT ( CONTENT-KEY:fold -- CONTENT-KEY:fold )
   s" nest" CONTENT-KEY:TEXT+ ;

: CKT-NEST-REF-BODY ( CONTENT-KEY:fold -- )
   CKT-NEST-TEXT CKT-KEY1 CONTENT-KEY:FINAL-HEX ;

defer CKT-NEST ( n -- )

: CKT-NEST-BODY ( n CONTENT-KEY:fold -- )
   CKT-NEST-TEXT
   swap CKT-NEST
   CKT-KEY2 CONTENT-KEY:FINAL-HEX
   CKT-KEY1 CKT-KEY-LEN >str CKT-KEY2 CKT-KEY-LEN >str STR:= if 1 CKT-NEST-DONE +! then ;

: CKT-NEST-IMPL ( n -- )
   dup 0= if drop exit then
   1- [: CKT-NEST-BODY ;] CONTENT-KEY:WITH-FOLD ;

: CKT-NEST-INSTALL ( -- ) [: CKT-NEST-IMPL ;] is CKT-NEST ;
CKT-NEST-INSTALL

: CKT-FOLDS-NEST ( -- )
   [: CKT-NEST-REF-BODY ;] CONTENT-KEY:WITH-FOLD
   0 CKT-NEST-DONE !
   CKT-NEST-N CKT-NEST
   s" 64 nested folds all succeed" T-LABEL
   CKT-NEST-DONE @ CKT-NEST-N T= ;


: CKT-MISSING-BODY ( CONTENT-KEY:fold -- )
   CKT-ROOT$ s" missing.f" CKT-COPY-PATH FS:JOIN-PATH {: u:n :}
   CKT-COPY-PATH u >str CONTENT-KEY:FILE+ CKT-KEY2 CONTENT-KEY:FINAL-HEX ;

: CKT-MISSING-FOLD ( -- )
   [: CKT-MISSING-BODY ;] CONTENT-KEY:WITH-FOLD ;

: CKT-THROW-RELEASES ( -- )
   [: CKT-MISSING-FOLD ;] catch {: rc:n :}
   s" FILE+ on a missing file throws the open rejection" T-LABEL
   rc SHA-E-OPEN T= ;

\ A nested body that finalizes the outer fold and hands its own out conserves both
\ tokens, so the checker admits it; the inner scope rejects it, as it frees that fold.
: CKT-SWAP-INNER ( CONTENT-KEY:fold CONTENT-KEY:fold -- CONTENT-KEY:fold )
   swap CKT-KEY1 CONTENT-KEY:FINAL-HEX ;

: CKT-SWAP-OUTER ( CONTENT-KEY:fold -- )
   [: CKT-SWAP-INNER ;] CONTENT-KEY:WITH-FOLD
   CKT-KEY2 CONTENT-KEY:FINAL-HEX ;

: CKT-SWAP-FOLD ( -- )
   [: CKT-SWAP-OUTER ;] CONTENT-KEY:WITH-FOLD ;

: CKT-NEST-KEY2-BODY ( CONTENT-KEY:fold -- )
   CKT-NEST-TEXT CKT-KEY2 CONTENT-KEY:FINAL-HEX ;

: CKT-HANDLE-REJECTED ( -- )
   s" a body that finalizes the outer fold and hands its own out is rejected" T-LABEL
   [: CKT-SWAP-FOLD ;] catch CONTENT-KEY:E-CK-HANDLE T=
   s" a fold after the rejection folds and finishes" T-LABEL
   [: CKT-NEST-REF-BODY ;] CONTENT-KEY:WITH-FOLD
   [: CKT-NEST-KEY2-BODY ;] CONTENT-KEY:WITH-FOLD
   CKT-KEY1 CKT-KEY-LEN >str CKT-KEY2 CKT-KEY-LEN >str T$= ;

\ The fold is linear: a body that copies it to finalize twice or to fold after
\ FINAL is rejected, and so is one that drops it unfinalized. The first body is
\ the control that the check resolves the words these bodies name.
: CKT-FINAL-CONSUMES ( -- )
   s" a body that finalizes its fold once certifies" T-LABEL
   s" CKT-C-ONCE ( CONTENT-KEY:fold -- ) CKT-KEY1 CONTENT-KEY:FINAL-HEX"
   CHECK-QUIET-CANDIDATE! -1 T=
   s" copying a fold to finalize it twice is rejected" T-LABEL
   s" CKT-C-TWICE ( CONTENT-KEY:fold -- ) dup CKT-KEY1 CONTENT-KEY:FINAL-HEX CKT-KEY2 CONTENT-KEY:FINAL-HEX"
   CHECK-QUIET-CANDIDATE! 0 T=
   s" keeping a fold to fold after FINAL is rejected" T-LABEL
   s" CKT-C-AFTER ( CONTENT-KEY:fold -- ) >r r@ CKT-KEY1 CONTENT-KEY:FINAL-HEX r> CKT-SEQ-A 1 >str CONTENT-KEY:TEXT+ CKT-KEY2 CONTENT-KEY:FINAL-HEX"
   CHECK-QUIET-CANDIDATE! 0 T=
   s" dropping a fold unfinalized is rejected" T-LABEL
   s" CKT-C-DROP ( CONTENT-KEY:fold -- ) CKT-SEQ-A 1 >str CONTENT-KEY:TEXT+ drop"
   CHECK-QUIET-CANDIDATE! 0 T= ;

: CKT-NAMED-BODY ( str str ^u8 CONTENT-KEY:fold -- )
   >r {: s:str name:str key:^ :} r>
   s name CONTENT-KEY:FILE-NAMED+ key CONTENT-KEY:FINAL-HEX ;

: CKT-NAMED-KEY ( str str ^u8 -- )
   [: CKT-NAMED-BODY ;] CONTENT-KEY:WITH-FOLD ;

: CKT-FILE-BODY ( str ^u8 CONTENT-KEY:fold -- )
   >r {: s:str key:^ :} r>
   s CONTENT-KEY:FILE+ key CONTENT-KEY:FINAL-HEX ;

: CKT-FILE-KEY ( str ^u8 -- )
   [: CKT-FILE-BODY ;] CONTENT-KEY:WITH-FOLD ;

: CKT-LOGICAL-NAME ( -- )
   CKT-ROOT$ s" copy.f" CKT-COPY-PATH FS:JOIN-PATH {: copyu:n :}
   CKT-SRC$ s" first" FS:WRITE-ALL
   CKT-SRC$ CKT-COPY-PATH copyu >str FS:COPY-FILE-STREAM
   CKT-SRC$ s" source.f" CKT-KEY1 CKT-NAMED-KEY
   CKT-COPY-PATH copyu >str s" source.f" CKT-KEY2 CKT-NAMED-KEY
   s" one logical name and content ignore the physical location" T-LABEL
   CKT-KEY1 CKT-KEY-LEN >str CKT-KEY2 CKT-KEY-LEN >str T$=
   CKT-COPY-PATH copyu >str s" renamed.f" CKT-KEY2 CKT-NAMED-KEY
   s" different logical names remain different inputs" T-LABEL
   CKT-KEY1 CKT-KEY-LEN >str CKT-KEY2 CKT-KEY-LEN >str T$<>
   CKT-COPY-PATH copyu >str s" second" FS:WRITE-ALL
   CKT-COPY-PATH copyu >str s" source.f" CKT-KEY2 CKT-NAMED-KEY
   s" the named file is still read from its physical path" T-LABEL
   CKT-KEY1 CKT-KEY-LEN >str CKT-KEY2 CKT-KEY-LEN >str T$<>
   CKT-SRC$ CKT-KEY1 CKT-FILE-KEY
   CKT-SRC$ CKT-SRC$ CKT-KEY2 CKT-NAMED-KEY
   s" FILE+ retains its path-as-name contract" T-LABEL
   CKT-KEY1 CKT-KEY-LEN >str CKT-KEY2 CKT-KEY-LEN >str T$= ;

\ A fragment carries its length in two bytes, so a logical name of any length
\ the tree's paths take folds whole: 256 bytes, one past what one byte counts,
\ and PATH-CAP. Two names that differ only in their last byte fold to
\ different keys, so no byte past the 255th is dropped.
$FFFF constant CKT-FRAG-MAX       \ the longest fragment two length bytes count

create CKT-NAME CKT-FRAG-MAX 1+ allot

: CKT-NAME-FILL ( -- )
   CKT-FRAG-MAX 1+ 0 ?do [char] a CKT-NAME i + c! loop ;

: CKT-NAMED ( n ^u8 -- ) {: u:n key:^ :}
   CKT-SRC$ CKT-NAME u >str key CKT-NAMED-KEY ;

: CKT-LONG-NAME ( n -- ) {: u:n :}
   CKT-NAME u + 1- {: last:^ :}
   u CKT-KEY1 CKT-NAMED
   [char] b last c!
   u CKT-KEY2 CKT-NAMED
   [char] a last c!
   CKT-KEY1 CKT-KEY-LEN >str CKT-KEY2 CKT-KEY-LEN >str T$<> ;

\ The second length byte is what keeps preimages apart. Counted in one byte, a
\ 256-byte text would read as an empty one, and its bytes as the fragments that
\ follow it: a text tag, a length of 254 and 254 bytes, which is exactly what
\ an empty text then a 254-byte text fold. The tag's value is CONTENT-KEY's
\ own, so the text's first byte takes every value and no pair may agree.
variable CKT-SPLIT-SAME

: CKT-WHOLE-TEXT-BODY ( CONTENT-KEY:fold -- )
   CKT-NAME 256 >str CONTENT-KEY:TEXT+ CKT-KEY1 CONTENT-KEY:FINAL-HEX ;

: CKT-SPLIT-TEXT-BODY ( CONTENT-KEY:fold -- )
   CKT-NAME 0 >str CONTENT-KEY:TEXT+ CKT-NAME 2 + 254 >str CONTENT-KEY:TEXT+
   CKT-KEY2 CONTENT-KEY:FINAL-HEX ;

: CKT-SPLIT-AT ( n -- ) {: tag:n :}
   tag >U8 CKT-NAME c!
   [: CKT-WHOLE-TEXT-BODY ;] CONTENT-KEY:WITH-FOLD
   [: CKT-SPLIT-TEXT-BODY ;] CONTENT-KEY:WITH-FOLD
   CKT-KEY1 CKT-KEY-LEN >str CKT-KEY2 CKT-KEY-LEN >str STR:= if 1 CKT-SPLIT-SAME +! then ;

: CKT-LENGTH-UNAMBIGUOUS ( -- )
   254 CKT-NAME 1+ c!
   0 CKT-SPLIT-SAME !
   256 0 ?do i CKT-SPLIT-AT loop
   CKT-NAME-FILL
   CKT-SPLIT-SAME @ 0 T= ;

\ CKT-FRAG-MAX bytes fold. One byte past them is rejected before a byte is
\ folded, and the rejection leaves the fold's scope, which releases it.
: CKT-MAX-BODY ( CONTENT-KEY:fold -- )
   CKT-NAME CKT-FRAG-MAX >str CONTENT-KEY:TEXT+ CKT-KEY1 CONTENT-KEY:FINAL-HEX ;

: CKT-MAX-FOLD ( -- )
   [: CKT-MAX-BODY ;] CONTENT-KEY:WITH-FOLD ;

: CKT-OVER-BODY ( CONTENT-KEY:fold -- )
   CKT-NAME CKT-FRAG-MAX 1+ >str CONTENT-KEY:TEXT+ CKT-KEY1 CONTENT-KEY:FINAL-HEX ;

: CKT-OVER-FOLD ( -- )
   [: CKT-OVER-BODY ;] CONTENT-KEY:WITH-FOLD ;

: CKT-FRAG-BOUND ( -- )
   s" a fragment of CKT-FRAG-MAX bytes folds" T-LABEL
   [: CKT-MAX-FOLD ;] catch 0 T=
   s" a fragment one byte past CKT-FRAG-MAX is rejected" T-LABEL
   [: CKT-OVER-FOLD ;] catch E-STR-BOUNDS T= ;

: CKT-LONG-FRAGMENTS ( -- )
   CKT-NAME-FILL
   s" a 256-byte logical name folds, and its last byte counts" T-LABEL
   256 CKT-LONG-NAME
   s" a logical name of PATH-CAP bytes folds, and its last byte counts" T-LABEL
   PATH-CAP CKT-LONG-NAME
   s" a 256-byte text and an empty text then its tail fold apart, whatever the tag" T-LABEL
   CKT-LENGTH-UNAMBIGUOUS
   CKT-FRAG-BOUND ;

: CKT-MAIN ( -- )
   T-RESET
   CKT-FOLD-OVERLAP-MATCHES
   CKT-FOLDS-NEST
   CKT-SETUP
   CKT-THROW-RELEASES
   CKT-HANDLE-REJECTED
   CKT-FINAL-CONSUMES
   CKT-LOGICAL-NAME
   CKT-LONG-FRAGMENTS
   CKT-CLEANUP
   T-REPORT ;

CKT-MAIN

;package
