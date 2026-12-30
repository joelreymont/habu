\ E2E of SECRET:AZURE-BIND through the public SECRET words against one
\ loopback HTTP server answering as Azure's metadata service and a Key Vault
\ do, stopped whatever the cases do. Its metadata route answers 400 unless
\ the request has Metadata: true, the api-version and the vault's resource,
\ and a token lasting under BEARER's leeway, so each fetch asks again; its
\ vault route answers 401 unless that token comes as Bearer with api-version
\ 7.4, then a GET by account, a PUT, also 401 unless it is application/json,
\ with the status the case sets, a 200 echoing its body. Each case that
\ expects a request reads an account no earlier read found, or one whose
\ held value's time is over. While the tasks
\ read, the vault route holds each answer until two vault requests have been
\ in flight at once, so tasks that never overlap hang there. Fails on: a
\ metadata origin with a trailing `/` bound; a vault URL with a trailing `/`
\ rejected; a value with JSON escapes read wrong or not after the vector's
\ bytes; a found item read again sending a request or answering other bytes;
\ a value replaced in the vault not served by the first read after the held
\ one's time, or a read made meanwhile not served the held one; the vault
\ failing then not leaving the held value, or asked again within its time; a
\ miss then leaving it held, or changing another item; a value written
\ meanwhile replaced by the vault's older answer;
\ a 404 not a miss, changing the vector or not asked again; a 403, or a
\ metadata 400 during a read, not E-ACCESS; a 503, or a metadata 410 during
\ a read, not E-UNAVAILABLE; another service, an account with `/` or of 128
\ bytes not E-CONFIG, or sending a request; a malformed 200 vault or metadata
\ answer's bytes in the JSON code's text; a 200 whose value is a number, an
\ object, absent or a lone surrogate escape not E-ACCESS; an answer past the
\ cap read or held; a transfer cut mid-answer not E-UNAVAILABLE, or an answer
\ that is not HTTP not E-ACCESS; an empty value, one holding NUL, one holding
\ U+FFFD raw or escaped, or one of 20000 bytes read back other than whole; a
\ write not a PUT of the value escaped as JSON; a written value, held or not,
\ read back other than whole or with a request; a 403 write not E-ACCESS or
\ changing the held value; a 503 write not E-UNAVAILABLE; a write cut
\ mid-answer not E-UNAVAILABLE or changing the held value; a write to another
\ service, an account with `/` or of a value not UTF-8 not E-CONFIG, or
\ sending a request; an erase admitted; an http URL to another host bound, or
\ a rejected bind changing the bound store; tasks reading at once given
\ another's value; a service bound later served from another's vault or held
\ items, or unbinding another; a service bound again not E-CONFIG, or moved
\ to the other vault; a store kept with SECRET:STORE@ not reading and writing
\ its vaults once another store is bound, or that store replaced by a later
\ bind.
require src/lib/secret/azure.f
require src/lib/secret.f
require src/lib/net/http-request.f
require src/lib/net/http-response.f
require src/lib/net/http-router.f
require src/lib/net/test-bearer.f
require src/lib/test/assert.f
require src/lib/test/wait.f
require src/lib/fmt.f
require src/lib/heap.f
require src/lib/string.f
require src/lib/task.f
require src/lib/time.f
require src/lib/vector.f
require src/lib/net/http.f
require src/lib/net/http-arena.f
require src/lib/net/tcp4.f
require src/lib/json.f
require src/lib/reason.f
require src/lib/json/read.f
require src/lib/adt/result.f

\ White-box: reopens SECRET to lift its bounds on a vault answer and on a held
\ value's time, to end that time and to read the most bytes of an answer it
\ reads.
package SECRET
: SECRET-AZURE-TEST:NO-BOUND ( -- )
   $7FFFFFFF AZURE-TIMEOUT-MS !  $7FFFFFFF AZURE-HOLD-MS ! ;

\ The time of each value held for the service is over.
: SECRET-AZURE-TEST:AGED ( str -- )
   AZURE-BOUND AZURE-VAULT-ITEMS @ {: items:^ :}
   TIME:MONO-NS AZURE-HOLD-MS @ TIME:NS-PER-MS * - {: at:n :}
   items VEC:COUNT 0 ?do at items i VEC:AT AZURE-ITEM-ASKED ! loop ;
: SECRET-AZURE-TEST:ANSWER-CAP ( -- n ) AZURE-ANSWER-CAP ;
;package

package SECRET-AZURE-TEST
private

$7F000001 constant LOOPBACK
$7FFFFFFF constant IDLE-MS          \ 24 days: no request comes late
8 constant READERS
8 constant ITEMS                    \ the items each reader reads
READERS ITEMS * constant SLOTS
$20 constant SLOT-CAP
128 constant LONG-U                 \ one past Key Vault's longest name
2 constant OVERLAP                  \ vault requests in flight at once
20000 constant LONG-VALUE-U          \ past curl's 16 KiB writes

TYPED-VARIABLE CFG HTTP:config
TYPED-VARIABLE OUT-VEC ^VEC:vector<u8>
TYPED-VARIABLE ORIGIN-VEC ^VEC:vector<u8>
variable ASKS                       \ requests either route has seen
variable IMDS-STATUS                \ the metadata route's status for a good ask
variable IMDS-MALFORMED             \ nonzero: the metadata route's 200 is malformed
variable PUT-STATUS                 \ the vault route's status for a good PUT; 0 cuts its answer
TYPED-VARIABLE PUT-VEC ^VEC:vector<u8>   \ the last body a PUT answered 200 had
variable ROTATED                    \ nonzero: the account rotated has its new value
variable ROTATED-STATUS             \ the vault route's status for a GET of rotated
TYPED-VARIABLE MEANWHILE [ -- ]     \ run once, before such a GET is answered
TYPED-VARIABLE SEEN-VEC ^VEC:vector<u8>  \ what a read made meanwhile appended
variable IN-FLIGHT                  \ vault requests being answered
variable PEAK                       \ the most IN-FLIGHT has been
variable HOLDING                    \ nonzero: the vault route holds answers
SLOT-CAP SLOTS * BUFFER: ACCOUNTS
SLOTS TYPED-BUFFER ACCOUNT-U n
SLOT-CAP SLOTS * BUFFER: BODIES
SLOTS TYPED-BUFFER BODY-U n
READERS TYPED-BUFFER WRONG n        \ the values each reader read wrong
LONG-U BUFFER: LONG
TASK:MIN-STACK TASK:TASK READER-0
TASK:MIN-STACK TASK:TASK READER-1
TASK:MIN-STACK TASK:TASK READER-2
TASK:MIN-STACK TASK:TASK READER-3
TASK:MIN-STACK TASK:TASK READER-4
TASK:MIN-STACK TASK:TASK READER-5
TASK:MIN-STACK TASK:TASK READER-6
TASK:MIN-STACK TASK:TASK READER-7

: SERVICE$ ( -- str ) s" org.habu.secret-azure-test" ;
: TOKEN-ANSWER$ ( -- str )
   S\" {\"access_token\":\"vault-token\",\"expires_in\":\"30\"}" ;
: ESCAPED-ANSWER$ ( -- str )
   S\" {\"id\":\"escaped\",\"value\":\"a\\\"b\\\\c\\u00e9\\/d\"}" ;
: WRITTEN$ ( -- str ) s\" q\"b\\s" ;
: WRITTEN-BODY$ ( -- str ) S\" {\"value\":\"q\\\"b\\\\s\"}" ;
: SECRET-MARK$ ( -- str ) s" SECRETMARK" ;
: TOKEN-MARK$ ( -- str ) s" TOKENMARK" ;
: MALFORMED-VALUE$ ( -- str ) S\" {\"value\": SECRETMARK}" ;
: MALFORMED-TOKEN$ ( -- str ) S\" {\"access_token\":\"x\" TOKENMARK}" ;
: CONTROL-VALUE$ ( -- str ) S\" {\"value\": \"SECRETMARK\x01\"}" ;
: LITERAL-VALUE$ ( -- str ) S\" {\"value\": tSECRETMARK}" ;
: LEAD-BYTE-VALUE$ ( -- str ) S\" {\"value\": \x01SECRETMARK}" ;
: NUMBER-VALUE$ ( -- str ) S\" {\"value\": 42}" ;
: OBJECT-VALUE$ ( -- str ) S\" {\"value\": {\"v\": \"SECRETMARK\"}}" ;
: NO-VALUE$ ( -- str ) S\" {\"id\": \"SECRETMARK\"}" ;
: SURROGATE-VALUE$ ( -- str ) S\" {\"value\": \"a\\ud800b\"}" ;
: EMPTY-VALUE$ ( -- str ) S\" {\"value\": \"\"}" ;
: NUL-VALUE$ ( -- str ) S\" {\"value\": \"a\\u0000b\"}" ;
: FFFD-VALUE$ ( -- str ) S\" {\"value\": \"a\xEF\xBF\xBDb\"}" ;
: FFFD-ESCAPED-VALUE$ ( -- str ) S\" {\"value\": \"a\\ufffdb\"}" ;
: CUT$ ( -- str )
   S\" HTTP/1.1 200 OK\r\nContent-Length: 64\r\n\r\n{\"value\"" ;
: GARBLED$ ( -- str ) S\" garbled\r\n\r\n" ;
: OUT ( -- ^VEC:vector<u8> ) OUT-VEC @ ;
: OUT$ ( -- str ) OUT VEC:BYTES ;
: ORIGIN$ ( -- str ) ORIGIN-VEC @ VEC:BYTES ;
: PUT-OUT ( -- ^VEC:vector<u8> ) PUT-VEC @ ;
: LONG$ ( -- str ) LONG LONG-U >str ;

: CLEAR-OUT ( -- ) OUT 0 VEC:RESIZE ;
: HOLD ( -- ) CLEAR-OUT s" held" OUT VEC:APPEND ;

\ OUT holds what HOLD put there, and is emptied.
: HELD ( -- ) OUT$ s" held" T$= CLEAR-OUT ;


\ The text copied into the bytes at the offset; the offset past it.
: PUT ( str ^u8 n -- n )
   {: text:str to:^ at:n :}
   text STR:DATA to at + text STR:LEN BYTE-COPY at text STR:LEN + ;

: ACCOUNT-AT ( n -- ^u8 ) SLOT-CAP * ACCOUNTS + ;
: BODY-AT ( n -- ^u8 ) SLOT-CAP * BODIES + ;
: ACCOUNT$ ( n -- str ) {: k:n :} k ACCOUNT-AT k ACCOUNT-U @ >str ;
: BODY$ ( n -- str ) {: k:n :} k BODY-AT k BODY-U @ >str ;

\ The value slot k's body holds, between `{"value":"` and `"}`.
: VALUE$ ( n -- str ) {: k:n :} k BODY-AT 10 + k BODY-U @ 12 - >str ;

\ Slot k: the account item-k and the vault's answer for it, value-k.
: SLOT! ( n -- )
   {: k:n :}
   s" item-" k ACCOUNT-AT 0 PUT {: at:n :}
   k FMT:INT$ k ACCOUNT-AT at PUT k ACCOUNT-U !
   S\" {\"value\":\"value-" k BODY-AT 0 PUT {: b:n :}
   k FMT:INT$ k BODY-AT b PUT {: c:n :}
   S\" \"}" k BODY-AT c PUT k BODY-U ! ;


: SETUP ( -- )
   SLOTS 0 ?do i SLOT! loop
   LONG-U 0 ?do [char] a LONG i + c! loop
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW OUT-VEC !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ORIGIN-VEC !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW PUT-VEC !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW SEEN-VEC !
   200 PUT-STATUS !  200 ROTATED-STATUS !  0 ROTATED !  [: ;] MEANWHILE !
   200 IMDS-STATUS !  0 IMDS-MALFORMED !  0 ASKS ! ;


\ Whether the query's parameter, decoded into the vector, is the text.
: PARAM-IS? ( HTTP:request str str ^VEC:vector<u8> -- bool )
   {: asked:HTTP:request key:str want:str v:^ :}
   v 0 VEC:RESIZE
   asked key v HTTP:PARAM+ 0= if false exit then
   v VEC:BYTES want STR:= ;

: HEADER-IS? ( HTTP:request str str -- bool )
   {: asked:HTTP:request key:str want:str :}
   asked key HTTP:HEADER-OF$ 0= if drop false exit then
   want STR:= ;

: IMDS-ASKED? ( HTTP:request ^VEC:vector<u8> -- bool )
   {: asked:HTTP:request v:^ :}
   asked s" Metadata" s" true" HEADER-IS? 0= if false exit then
   asked s" api-version" s" 2018-02-01" v PARAM-IS? 0= if false exit then
   asked s" resource" s" https://vault.azure.net" v PARAM-IS? ;

: IMDS-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   1 ASKS atomic-add drop
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   asked v IMDS-ASKED? {: ok:bool :}
   v VEC:DELETE
   ok 0= if answer 400 HTTP:STATUS! exit then
   IMDS-STATUS @ 200 <> if answer IMDS-STATUS @ HTTP:STATUS! exit then
   IMDS-MALFORMED @ if answer MALFORMED-TOKEN$ HTTP:BODY! exit then
   answer TOKEN-ANSWER$ HTTP:BODY! ;


: VAULT-ASKED? ( HTTP:request ^VEC:vector<u8> -- bool )
   {: asked:HTTP:request v:^ :}
   asked s" Authorization" s" Bearer vault-token" HEADER-IS? 0= if
      false exit
   then
   asked s" api-version" s" 7.4" v PARAM-IS? ;

\ The slot whose account is the name, -1 for none.
: SLOT-OF ( str -- n )
   {: name:str :}
   SLOTS 0 ?do name i ACCOUNT$ STR:= if i unloop exit then loop
   -1 ;

\ The fixed answer to the account, if it has one.
: FIXED ( str -- str bool )
   {: name:str :}
   name s" number" STR:= if NUMBER-VALUE$ true exit then
   name s" object" STR:= if OBJECT-VALUE$ true exit then
   name s" no-value" STR:= if NO-VALUE$ true exit then
   name s" surrogate" STR:= if SURROGATE-VALUE$ true exit then
   name s" empty" STR:= if EMPTY-VALUE$ true exit then
   name s" nul" STR:= if NUL-VALUE$ true exit then
   name s" fffd" STR:= if FFFD-VALUE$ true exit then
   name s" fffd-escaped" STR:= if FFFD-ESCAPED-VALUE$ true exit then
   s" " false ;

: LONG-VALUE+ ( ^VEC:vector<u8> -- )
   {: v:^ :}
   LONG-VALUE-U 10 / 0 ?do s" 0123456789" v VEC:APPEND loop ;

: LONG-ANSWER+ ( ^VEC:vector<u8> -- )
   {: v:^ :}
   S\" {\"value\":\"" v VEC:APPEND
   v LONG-VALUE+
   S\" \"}" v VEC:APPEND ;

\ The value ends before the cap and blanks run one byte past it, so only the
\ cap's handling keeps the value from being read.
: PAST-CAP+ ( ^VEC:vector<u8> -- )
   {: v:^ :}
   S\" {\"value\":\"x\"}" v VEC:APPEND
   ANSWER-CAP 1+ v VEC:COUNT - 0 ?do $20 v VEC:PUSH c! loop ;

\ Whether the account's answer is built, and then it is.
: BUILT ( str HTTP:response -- bool )
   {: name:str answer:HTTP:response :}
   name s" long" STR:= if
      answer [: LONG-ANSWER+ ;] HTTP:BYTES! true exit
   then
   name s" past-cap" STR:= if
      answer [: PAST-CAP+ ;] HTTP:BYTES! true exit
   then
   false ;

: ROTATED-ANSWER ( HTTP:response -- )
   {: answer:HTTP:response :}
   MEANWHILE @ [: ;] MEANWHILE !  execute
   ROTATED-STATUS @ 200 <> if answer ROTATED-STATUS @ HTTP:STATUS! exit then
   answer
   ROTATED @ if S\" {\"value\":\"new\"}" else S\" {\"value\":\"old\"}" then
   HTTP:BODY! ;

: ITEM ( str HTTP:response -- )
   {: name:str answer:HTTP:response :}
   name s" rotated" STR:= if answer ROTATED-ANSWER exit then
   name FIXED {: fixed:str found:bool :}
   found if answer fixed HTTP:BODY! exit then
   name answer BUILT if exit then
   name s" escaped" STR:=  name s" rebound" STR:=  or if
      answer ESCAPED-ANSWER$ HTTP:BODY! exit
   then
   name s" forbidden" STR:= if
      answer 403 HTTP:STATUS!
      answer s" Forbidden: the caller may not get secrets" HTTP:BODY! exit
   then
   name s" busy" STR:= if answer 503 HTTP:STATUS! exit then
   name s" malformed" STR:= if answer MALFORMED-VALUE$ HTTP:BODY! exit then
   name s" control" STR:= if answer CONTROL-VALUE$ HTTP:BODY! exit then
   name s" literal" STR:= if answer LITERAL-VALUE$ HTTP:BODY! exit then
   name s" lead-byte" STR:= if answer LEAD-BYTE-VALUE$ HTTP:BODY! exit then
   name SLOT-OF {: k:n :}
   k 0 < if answer 404 HTTP:STATUS! exit then
   answer k BODY$ HTTP:BODY! ;

: DROP-STATUS ( TCP4:status -- )
   MATCH TCP4:status
      ok OF ENDOF
      failed OF drop ENDOF
   ;MATCH ;

\ The bytes in place of an answer the server builds, then the close.
: RAW-ANSWER ( HTTP:request str -- )
   {: asked:HTTP:request bytes:str :}
   asked HTTP:TAKE-OVER drop {: conn:TCP4:connection :}
   conn bytes TCP4:WRITE DROP-STATUS
   conn TCP4:CLOSE DROP-STATUS ;

: VAULT-ANSWER ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   asked v VAULT-ASKED? {: ok:bool :}
   v VEC:DELETE
   ok 0= if answer 401 HTTP:STATUS! exit then
   asked s" name" HTTP:SEGMENT-OF$ drop {: name:str :}
   name s" cut" STR:= if asked CUT$ RAW-ANSWER exit then
   name s" garbled" STR:= if asked GARBLED$ RAW-ANSWER exit then
   name answer ITEM ;

: PUT-ASKED? ( HTTP:request ^VEC:vector<u8> -- bool )
   {: asked:HTTP:request v:^ :}
   asked v VAULT-ASKED? 0= if false exit then
   asked s" Content-Type" s" application/json" HEADER-IS? ;

: PUT-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   1 ASKS atomic-add drop
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   asked v PUT-ASKED? {: ok:bool :}
   v VEC:DELETE
   ok 0= if answer 401 HTTP:STATUS! exit then
   PUT-STATUS @ 0= if asked CUT$ RAW-ANSWER exit then
   PUT-STATUS @ 200 <> if answer PUT-STATUS @ HTTP:STATUS! exit then
   PUT-OUT 0 VEC:RESIZE
   asked HTTP:BODY$ PUT-OUT VEC:APPEND
   answer PUT-OUT VEC:BYTES HTTP:BODY! ;


: RAISE-PEAK ( n -- )
   {: now:n :}
   begin
      PEAK atomic@ dup now >= if drop exit then
      dup now PEAK atomic-cas =
   until ;

: HOLD-ANSWER ( -- )
   HOLDING atomic@ 0= if exit then
   [: PEAK atomic@ OVERLAP < 0= ;] TEST-WAIT:POLL ;

: VAULT-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   1 ASKS atomic-add drop
   1 IN-FLIGHT atomic-add 1+ RAISE-PEAK
   [: HOLD-ANSWER asked answer VAULT-ANSWER ;]
   [: -1 IN-FLIGHT atomic-add drop ;] finally ;


: SERVE ( -- )
   LOOPBACK CFG HTTP-CONFIG:ADDRESS !
   0 CFG HTTP-CONFIG:PORT !
   IDLE-MS >MS CFG HTTP-CONFIG:IDLE !
   CFG HTTP:START
   s" http://127.0.0.1:" ORIGIN-VEC @ VEC:APPEND
   HTTP:PORT FMT:INT$ ORIGIN-VEC @ VEC:APPEND ;


: FOUND ( str str -- )
   {: account:str want:str :}
   SERVICE$ account OUT SECRET:READ TTRUE
   OUT$ want T$=
   CLEAR-OUT ;


: READS-ITEM ( str n -- )
   {: account:str code:n :}
   [: SERVICE$ account OUT SECRET:READ drop ;] code TTHROWSQ ;


: WRITES ( str str -- )
   {: account:str value:str :}
   SERVICE$ account value SECRET:WRITE ;

: TEST-READS ( -- )
   s" a metadata origin with a trailing / is E-CONFIG" T-LABEL
   ORIGIN$ OUT VEC:APPEND  s" /" OUT VEC:APPEND
   [: ORIGIN$ SERVICE$ OUT$ SECRET:AZURE-BIND ;] SECRET:E-CONFIG TTHROWSQ
   CLEAR-OUT
   s" a vault URL with a trailing / binds" T-LABEL
   ORIGIN$ OUT VEC:APPEND  s" /" OUT VEC:APPEND
   OUT$ SERVICE$ ORIGIN$ SECRET:AZURE-BIND  CLEAR-OUT
   s" a value with JSON escapes is appended after the vector's bytes" T-LABEL
   HOLD s" escaped" s\" helda\"b\\c\xC3\xA9/d" FOUND
   s" a 404 is a miss and leaves the vector's bytes" T-LABEL
   HOLD SERVICE$ s" missing" OUT SECRET:READ TFALSE HELD
   s" a 403 is E-ACCESS" T-LABEL
   s" forbidden" SECRET:E-ACCESS READS-ITEM
   s" a 503 is E-UNAVAILABLE" T-LABEL
   s" busy" SECRET:E-UNAVAILABLE READS-ITEM
   s" a metadata 410 during a read is E-UNAVAILABLE" T-LABEL
   410 IMDS-STATUS !
   s" token-gone" SECRET:E-UNAVAILABLE READS-ITEM
   s" a metadata 400 during a read is E-ACCESS" T-LABEL
   400 IMDS-STATUS !
   s" token-rejected" SECRET:E-ACCESS READS-ITEM
   200 IMDS-STATUS ! ;


: WRITES-ITEM ( str str n -- )
   {: account:str value:str code:n :}
   [: SERVICE$ account value SECRET:WRITE ;] code TTHROWSQ ;

: TEST-WRITES ( -- )
   s" a write PUTs its value escaped as JSON" T-LABEL
   s" escaped" WRITTEN$ WRITES
   PUT-OUT VEC:BYTES WRITTEN-BODY$ T$=
   s" a written item is held: read again, it asks nothing" T-LABEL
   s" fresh" WRITTEN$ WRITES
   ASKS @ {: seen:n :}
   s" escaped" WRITTEN$ FOUND  s" fresh" WRITTEN$ FOUND
   ASKS @ seen T= ;

: TEST-WRITE-FAULTS ( -- )
   s" a 403 write is E-ACCESS and leaves the held value" T-LABEL
   403 PUT-STATUS !
   s" escaped" s" other" SECRET:E-ACCESS WRITES-ITEM
   s" escaped" WRITTEN$ FOUND
   s" a 503 write is E-UNAVAILABLE" T-LABEL
   503 PUT-STATUS !
   s" escaped" s" other" SECRET:E-UNAVAILABLE WRITES-ITEM
   s" a write cut mid-answer is E-UNAVAILABLE and leaves the held value" T-LABEL
   0 PUT-STATUS !
   s" escaped" s" other" SECRET:E-UNAVAILABLE WRITES-ITEM
   200 PUT-STATUS !
   s" escaped" WRITTEN$ FOUND
   s" a write E-CONFIG, as a read is, sends no request" T-LABEL
   ASKS @ {: seen:n :}
   [: s" org.habu.other" s" escaped" s" v" SECRET:WRITE ;]
   SECRET:E-CONFIG TTHROWSQ
   s" a/b" s" v" SECRET:E-CONFIG WRITES-ITEM
   s" escaped" s\" \xFF" SECRET:E-CONFIG WRITES-ITEM
   ASKS @ seen T= ;


: TEST-HELD ( -- )
   ASKS @ {: seen:n :}
   s" a found item read again asks nothing and answers its bytes" T-LABEL
   HOLD s" escaped" s\" helda\"b\\c\xC3\xA9/d" FOUND
   ASKS @ seen T=
   s" a miss read again asks the metadata route and the vault" T-LABEL
   ASKS @ {: asked:n :}
   SERVICE$ s" missing" OUT SECRET:READ TFALSE
   ASKS @ asked 2 + T= ;


\ The quotation runs once, before the next GET of rotated is answered.
: DURING ( [ -- ] -- ) MEANWHILE ! ;

: TEST-ROTATED ( -- )
   s" a value replaced in the vault is served once the held one's time is over" T-LABEL
   s" rotated" s" old" FOUND
   1 ROTATED !  s" rotated" s" old" FOUND
   s" a read meanwhile is served the held value" T-LABEL
   [: SERVICE$ s" rotated" SEEN-VEC @ SECRET:READ drop ;] DURING
   SERVICE$ AGED  s" rotated" s" new" FOUND
   SEEN-VEC @ VEC:BYTES s" old" T$= ;

: TEST-ROTATED-FAULTS ( -- )
   s" the vault failing then leaves the held value for its time again" T-LABEL
   503 ROTATED-STATUS !  SERVICE$ AGED  s" rotated" s" new" FOUND
   403 ROTATED-STATUS !  SERVICE$ AGED  s" rotated" s" new" FOUND
   ASKS @ {: seen:n :}
   s" rotated" s" new" FOUND  ASKS @ seen T=
   200 ROTATED-STATUS ! ;

: TEST-ROTATED-WRITE ( -- )
   s" a value written meanwhile stays, the vault's older answer dropped" T-LABEL
   [: SERVICE$ s" rotated" s" written" SECRET:WRITE ;] DURING
   SERVICE$ AGED
   s" rotated" s" written" FOUND  s" rotated" s" written" FOUND ;

: TEST-ROTATED-MISS ( -- )
   s" a miss then drops the held value and leaves the others" T-LABEL
   404 ROTATED-STATUS !  SERVICE$ AGED  s" after" WRITTEN$ WRITES
   SERVICE$ s" rotated" OUT SECRET:READ TFALSE
   s" escaped" s\" a\"b\\c\xC3\xA9/d" FOUND
   ASKS @ {: seen:n :}
   s" escaped" s\" a\"b\\c\xC3\xA9/d" FOUND  s" after" WRITTEN$ FOUND
   ASKS @ seen T=
   200 ROTATED-STATUS !  0 ROTATED !  s" rotated" s" old" FOUND ;


\ Reading the account is E-ACCESS, which carries the JSON fault's text; that
\ text after it.
: READ-TEXT ( str -- str )
   {: account:str :}
   account SECRET:E-ACCESS READS-ITEM
   SECRET:E-ACCESS REASON:TEXT$ ;

: SHOWS-HIDDEN ( str str -- )
   {: account:str mark:str :}
   account READ-TEXT {: text:str :}
   text s" (hidden)" STR:COUNT-SUB 0 > TTRUE
   text mark STR:COUNT-SUB 0 T= ;

: CONTROL-HIDDEN ( -- )
   s" control" READ-TEXT {: text:str :}
   text s" found (hidden)" STR:COUNT-SUB 0 > TTRUE
   text s" $01" STR:COUNT-SUB 0 T=
   text s" the control byte" STR:COUNT-SUB 0 T= ;

: LITERAL-HIDDEN ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   s" literal" READ-TEXT v VEC:APPEND
   s" lead-byte" READ-TEXT  v VEC:BYTES  T$=
   v VEC:DELETE ;

: TEST-HIDDEN ( -- )
   s" a malformed 200 vault answer's bytes are hidden" T-LABEL
   s" malformed" SECRET-MARK$ SHOWS-HIDDEN
   s" a 200 vault answer's control byte is hidden" T-LABEL
   CONTROL-HIDDEN
   s" a vault answer's misspelt literal names no literal" T-LABEL
   LITERAL-HIDDEN
   s" a malformed 200 metadata answer's bytes are hidden" T-LABEL
   1 IMDS-MALFORMED !
   s" token-malformed" TOKEN-MARK$ SHOWS-HIDDEN
   0 IMDS-MALFORMED !
   REASON:HIDDEN? TFALSE ;


\ Reading the account is E-ACCESS and leaves the vector's bytes.
: REJECTED ( str -- )
   {: account:str :}
   HOLD account SECRET:E-ACCESS READS-ITEM HELD ;

: TEST-ANSWERS ( -- )
   s" a 200 whose value is a number or an object is E-ACCESS" T-LABEL
   s" number" REJECTED  s" object" REJECTED
   s" a 200 with no value member is E-ACCESS" T-LABEL
   s" no-value" REJECTED
   s" a 200 past the cap is E-ACCESS, and held nothing" T-LABEL
   s" past-cap" REJECTED
   ASKS @ {: seen:n :}
   s" past-cap" REJECTED
   ASKS @ seen 2 + T=
   s" a transfer cut mid-answer is E-UNAVAILABLE" T-LABEL
   s" cut" SECRET:E-UNAVAILABLE READS-ITEM
   s" an answer that is not HTTP is E-ACCESS" T-LABEL
   s" garbled" SECRET:E-ACCESS READS-ITEM ;


: LONG-FOUND ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   s" held" v VEC:APPEND  v LONG-VALUE+
   HOLD s" long" v VEC:BYTES FOUND
   v VEC:DELETE ;

: TEST-VALUES ( -- )
   s" a value with a lone surrogate escape is E-ACCESS" T-LABEL
   s" surrogate" REJECTED
   \ An empty string is a value: found, appending nothing, held.
   s" an empty value is found, appends nothing and is held" T-LABEL
   HOLD s" empty" s" held" FOUND
   ASKS @ {: seen:n :}
   HOLD s" empty" s" held" FOUND
   ASKS @ seen T=
   \ The reader decodes \u0000 to a NUL byte, which a vector keeps.
   s" a value holding \u0000 reads back with its NUL byte" T-LABEL
   HOLD s" nul" s\" helda\x00b" FOUND
   s" a value holding U+FFFD, raw or escaped, reads back with it" T-LABEL
   HOLD s" fffd" s\" helda\xEF\xBF\xBDb" FOUND
   HOLD s" fffd-escaped" s\" helda\xEF\xBF\xBDb" FOUND
   \ Curl hands the answer over in more than one write.
   s" a value of 20000 bytes reads back whole" T-LABEL
   LONG-FOUND ;


: TEST-REJECTIONS ( -- )
   ASKS @ {: seen:n :}
   s" another service is E-CONFIG with no request" T-LABEL
   [: s" org.habu.other" s" escaped" OUT SECRET:READ drop ;]
   SECRET:E-CONFIG TTHROWSQ
   s" an account with / or of 128 bytes is E-CONFIG with no request" T-LABEL
   s" a/b" SECRET:E-CONFIG READS-ITEM
   LONG$ SECRET:E-CONFIG READS-ITEM
   ASKS @ seen T=
   s" erase is E-ACCESS" T-LABEL
   [: SERVICE$ s" escaped" SECRET:ERASE drop ;] SECRET:E-ACCESS TTHROWSQ
   s" http to 10.0.0.1 is E-CONFIG and binds nothing" T-LABEL
   [: s" http://10.0.0.1" SERVICE$ ORIGIN$ SECRET:AZURE-BIND ;]
   SECRET:E-CONFIG TTHROWSQ
   s" rebound" s\" a\"b\\c\xC3\xA9/d" FOUND ;


\ Whether slot k reads as its own value into the vector, then emptied.
: OWN? ( ^VEC:vector<u8> n -- bool )
   {: v:^ k:n :}
   SERVICE$ k ACCOUNT$ v SECRET:READ
   v VEC:BYTES k VALUE$ STR:= and
   v 0 VEC:RESIZE ;

\ Reads reader r's items, counting in WRONG r each value not its own.
: READER ( n -- )
   {: r:n :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   ITEMS 0 ?do
      v r ITEMS * i + OWN? 0= if 1 r WRONG +! then
   loop
   v VEC:DELETE 0 TASK:RETURN ;

: JOINED ( ^n -- )
   TASK:JOIN MATCH result
      ok OF ENDOF
      err OF throw ENDOF
   ;MATCH 0 T= ;

: READ-ALL ( -- )
   [: 0 READER ;] READER-0 TASK:ACTIVATE
   [: 1 READER ;] READER-1 TASK:ACTIVATE
   [: 2 READER ;] READER-2 TASK:ACTIVATE
   [: 3 READER ;] READER-3 TASK:ACTIVATE
   [: 4 READER ;] READER-4 TASK:ACTIVATE
   [: 5 READER ;] READER-5 TASK:ACTIVATE
   [: 6 READER ;] READER-6 TASK:ACTIVATE
   [: 7 READER ;] READER-7 TASK:ACTIVATE
   READER-0 JOINED READER-1 JOINED READER-2 JOINED READER-3 JOINED
   READER-4 JOINED READER-5 JOINED READER-6 JOINED READER-7 JOINED ;

: TEST-TASKS ( -- )
   s" eight tasks reading eight items each at once read their own" T-LABEL
   READERS 0 ?do 0 i WRONG ! loop
   0 PEAK atomic!
   1 HOLDING atomic!
   [: READ-ALL ;] [: 0 HOLDING atomic! ;] finally
   READERS 0 ?do i WRONG @ 0 T= loop
   s" two of their vault requests are in flight at once" T-LABEL
   PEAK atomic@ OVERLAP >= TTRUE ;


: OTHER$ ( -- str ) s" org.habu.secret-azure-test-2" ;
: AWAY$ ( -- str ) s" org.habu.secret-azure-test-3" ;
: LATE$ ( -- str ) s" org.habu.secret-azure-test-4" ;

: OTHER-FOUND ( str str -- )
   {: account:str want:str :}
   OTHER$ account OUT SECRET:READ TTRUE
   OUT$ want T$=  CLEAR-OUT ;

: TEST-SERVICES ( -- )
   s" a second service has its own items, and the first keeps its own" T-LABEL
   s" shared" s" first" WRITES
   ORIGIN$ OTHER$ ORIGIN$ SECRET:AZURE-BIND
   OTHER$ s" shared" OUT SECRET:READ TFALSE
   OTHER$ s" shared" s" second" SECRET:WRITE
   s" shared" s" first" FOUND  s" shared" s" second" OTHER-FOUND
   s" each service asks its own vault, one at a closed port unavailable" T-LABEL
   s" http://127.0.0.1:1" AWAY$ ORIGIN$ SECRET:AZURE-BIND
   [: AWAY$ s" escaped" OUT SECRET:READ drop ;] SECRET:E-UNAVAILABLE TTHROWSQ
   s" a service bound again is E-CONFIG and keeps its vault" T-LABEL
   [: s" http://127.0.0.1:1" SERVICE$ ORIGIN$ SECRET:AZURE-BIND ;]
   SECRET:E-CONFIG TTHROWSQ
   SERVICE$ s" missing" OUT SECRET:READ TFALSE ;


TYPED-VARIABLE KEPT-READ [ str str ^VEC:vector<u8> -- bool ]
TYPED-VARIABLE KEPT-WRITE [ str str str -- ]
TYPED-VARIABLE KEPT-ERASE [ str str -- bool ]

: KEEP-STORE ( -- )
   SECRET:STORE@ KEPT-ERASE ! KEPT-WRITE ! KEPT-READ ! ;

: BIND-EMPTY ( -- )
   [: drop drop drop false ;] [: drop drop drop ;] [: drop drop false ;]
   SECRET:STORE! ;

: TEST-KEPT ( -- )
   s" a kept store writes and reads its vault under another store" T-LABEL
   KEEP-STORE BIND-EMPTY
   OTHER$ s" shared" s" third" KEPT-WRITE @ execute
   PUT-OUT VEC:BYTES S\" {\"value\":\"third\"}" T$=
   OTHER$ s" shared" OUT KEPT-READ @ execute TTRUE
   OUT$ s" third" T$=  CLEAR-OUT
   s" a service bound later leaves the store bound since; the kept one serves it" T-LABEL
   ORIGIN$ LATE$ ORIGIN$ SECRET:AZURE-BIND
   SERVICE$ s" escaped" OUT SECRET:READ TFALSE
   LATE$ s" escaped" OUT KEPT-READ @ execute TTRUE
   OUT$ s\" a\"b\\c\xC3\xA9/d" T$=  CLEAR-OUT ;


: CASES ( -- )
   SERVE TEST-READS TEST-HELD
   TEST-ROTATED TEST-ROTATED-FAULTS TEST-ROTATED-WRITE TEST-ROTATED-MISS
   TEST-WRITES TEST-WRITE-FAULTS
   TEST-HIDDEN TEST-ANSWERS TEST-VALUES TEST-REJECTIONS TEST-TASKS
   TEST-SERVICES TEST-KEPT ;


: TEST-MAIN ( -- )
   T-RESET SETUP
   TEST-BEARER:NO-BOUNDS NO-BOUND
   HTTP:ROUTES-RESET
   s" GET" s" /metadata/identity/oauth2/token" [: IMDS-ROUTE ;] HTTP:ROUTE
   s" GET" s" /secrets/{name}" [: VAULT-ROUTE ;] HTTP:ROUTE
   s" PUT" s" /secrets/{name}" [: PUT-ROUTE ;] HTTP:ROUTE
   [: CASES ;] [: HTTP:STOP ;] finally
   OUT VEC:DELETE ORIGIN-VEC @ VEC:DELETE PUT-OUT VEC:DELETE
   SEEN-VEC @ VEC:DELETE
   T-REPORT ;
TEST-MAIN
;package
