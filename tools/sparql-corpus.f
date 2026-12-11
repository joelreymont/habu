\ sparql-corpus.f - the SPARQL corpus, test/sparql/corpus/, compiled with
\ this tree's SPARQL:COMPILE into one JSONL set, with no server: each
\ NAME.rq there over the corpus's store, store.json, and the keys `{}`.
\
\     bin/hb --load tools/sparql-corpus.f > SET
\
\ Run from the tree's root. One line per statement, in byte order of name:
\     {"name":NAME,"q":Q,"sql":SQL,"params":[[OID,TEXT],...]}
\ or, where SPARQL:PARSE or SPARQL:COMPILE rejects it,
\     {"name":NAME,"q":Q,"rejected":MESSAGE}
\ NAME is the file's name without `.rq`, Q the first 16 hex digits of the
\ SHA-256 of its bytes, OID a parameter's type OID and TEXT its text, null
\ for NULL.

HB-TARGET-LINUX? ?TARGET
require src/core/exit-status.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-list.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/adt/option.f
require src/lib/crypto/sha256.f
require src/lib/json/write.f
require src/lib/pg-parameter.f
require src/lib/sparql.f
require src/lib/sparql/store.f

package SPARQL-CORPUS
private

: DIR$ ( -- str ) s" test/sparql/corpus/" ;
: STORE$ ( -- str ) s" test/sparql/corpus/store.json" ;
: SUFFIX$ ( -- str ) s" .rq" ;
: KEYS$ ( -- str ) s" {}" ;
10 constant NEWLINE
16 constant DIGEST-DIGITS

: UNREAD ( str -- )
   s" sparql-corpus: cannot read " type type cr
   s" " EXIT-STATUS:NOINPUT die ;

: SLURP ( str ^ARENA:arena -- str )
   {: path:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: text:^ :}
   path text FS:READ-FILE+ 0= if path UNREAD then
   text VEC:BYTES ;

: PATH ( str ^ARENA:arena -- str )
   {: file:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   DIR$ out VEC:APPEND file out VEC:APPEND out VEC:BYTES ;

: DIGEST ( str ^ARENA:arena -- str )
   {: text:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: hex:^ :}
   text hex SHA256:HEX+
   hex VEC:BYTES STR:DATA DIGEST-DIGITS >str ;

\ ---- a line

: MEMBER ( ^JSON:writer str -- ^JSON:writer )
   {: w:^ k:str :}
   w JSON:WRITE-COMMA k JSON:WRITE-KEY ;

: STEM ( str -- str )
   {: file:str :}
   file 0 file STR:LEN SUFFIX$ STR:LEN - STR:SLICE ;

: OPENED ( str str ^ARENA:arena -- ^JSON:writer )
   {: file:str text:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   a ARENA:ALLOCATOR [type] JSON:writer ALLOC:NEW out JSON:OPEN
   JSON:WRITE-OBJECT-START
   s" name" MEMBER file STEM JSON:WRITE-STRING
   s" q" MEMBER text a DIGEST JSON:WRITE-STRING ;

: CLOSED ( ^JSON:writer -- )
   JSON:WRITE-OBJECT-END JSON:WRITTEN$ type cr ;

: PARAM ( ^JSON:writer ^PG:parameter -- )
   {: w:^ p:^ :}
   p @ PG-PARAMETER:UNMAKE {: oid:u32 value:option<str> :}
   w JSON:WRITE-COMMA JSON:WRITE-ARRAY-START
   oid JSON:WRITE-U JSON:WRITE-COMMA
   value MATCH option
      none OF JSON:WRITE-NULL ENDOF
      some OF JSON:WRITE-STRING ENDOF
   ;MATCH
   JSON:WRITE-ARRAY-END drop ;

: COMPILED ( ^JSON:writer ^VEC:vector<u8> ^VEC:vector<PG:parameter>
      -- ^JSON:writer )
   {: w:^ sql:^ params:^ :}
   w s" sql" MEMBER sql VEC:BYTES JSON:WRITE-STRING
   s" params" MEMBER JSON:WRITE-ARRAY-START
   params VEC:COUNT 0 ?do dup params i VEC:AT PARAM loop
   JSON:WRITE-ARRAY-END ;

\ PARSE writes its rejection into msg, COMPILE its own into sql.
: REJECTED ( ^JSON:writer ^VEC:vector<u8> ^VEC:vector<u8> bool
      -- ^JSON:writer )
   {: w:^ msg:^ sql:^ parsed:bool :}
   w s" rejected" MEMBER
   parsed if sql else msg then VEC:BYTES JSON:WRITE-STRING ;

\ ---- a statement

\ Whether PARSE and COMPILE accepted the text.
: TRANSLATED ( str ^SPARQL:store ^VEC:vector<u8> ^VEC:vector<u8>
      ^VEC:vector<PG:parameter> ^ARENA:arena -- bool bool )
   {: text:str store:^ msg:^ sql:^ params:^ a:^ :}
   a ARENA:ALLOCATOR [type] bool ALLOC:NEW {: ok:^ :}
   false ok !
   text msg [: drop ;]
   [: store KEYS$ sql params SPARQL:COMPILE ok ! ;] SPARQL:PARSE
   ok @ ;

: STATEMENT ( str ^SPARQL:store ^ARENA:arena -- )
   {: file:str store:^ a:^ :}
   file a PATH a SLURP {: text:str :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: msg:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: sql:^ :}
   a ARENA:ALLOCATOR 0 [type] PG:parameter VEC:NEW {: params:^ :}
   text store msg sql params a TRANSLATED {: parsed:bool ok:bool :}
   file text a OPENED
   ok if sql params COMPILED else msg sql parsed REJECTED then
   CLOSED ;

: CORPUS? ( str -- bool ) SUFFIX$ STR:ENDS-WITH? ;

: SIZE ( str ^n -- )
   {: name:str total:^ :}
   name STR:LEN 1+ total +! ;

\ The corpus's file names, LF-separated in byte order.
: NAMES ( ^ARENA:arena -- str )
   {: a:^ :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: total:^ :}
   0 total !
   DIR$ [: total SIZE ;] FS-LIST:EACH
   a total @ ARENA:ALLOC {: buf:^ cap:n :}
   DIR$ buf cap FS-LIST:NAMES {: len:n :}
   buf len >str ;

: CORPUS-FILE ( str ^SPARQL:store -- )
   {: name:str store:^ :}
   name CORPUS? 0= if exit then
   [: name store rot STATEMENT ;] ARENA:WITH ;

: CORPUS-IN ( ^ARENA:arena -- )
   {: a:^ :}
   STORE$ a SLURP a SPARQL:READ-STORE {: store:^ :}
   a NAMES NEWLINE [: store CORPUS-FILE ;] STR:EACH-SPLIT ;

public

: MAIN ( -- ) [: CORPUS-IN ;] ARENA:WITH ;

;package

SPARQL-CORPUS:MAIN
