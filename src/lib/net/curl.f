\ curl.f - HTTPS client over libcurl's easy interface: one request and one
\ response, with no retry policy, authentication, payload format or URL
\ construction; TLS, redirects, proxies and the CA bundle are libcurl's, but no
\ proxy carries a request to localhost, 127.0.0.0/8 or ::1. Every setter but
\ BORROW-BODY! copies its span before it returns.
\
\ A handle under PUBLIC-ONLY! speaks HTTPS alone, follows no redirect, takes no
\ proxy, whatever the environment names, and no pooled connection, and connects
\ only to a public address: libcurl hands each address it would connect to,
\ resolved, to a check before any socket exists, so a name that resolves or
\ rebinds to one that is not public fails as NOT-PUBLIC before a byte is sent.
\ The URL's host stays the name TLS verifies. A later FOLLOW!, PROXY!,
\ FRESH-CONNECT! or RESET undoes its part. Public is the IANA IPv4 and IPv6
\ Special-Purpose Address Registries' rule: a range they mark not globally
\ reachable is not public, 192.0.0/24 and 2001::/23 whole, and neither is
\ IPv6 outside 2000::/3; a mapped or NAT64 address is as public as its IPv4
\ address. PERFORM holds its task;
\ START/AWAIT and STREAM-START/NEXT run on one CURL loop task (the multi
\ interface below).
\ NEXT-ARM, NEXT-READY? and NEXT-TAKE let one task have several streams armed
\ and take each as it answers.
\
\ A whole body lands in the caller's vector through a write callback, at most
\ the limit START or PERFORM was given. An HTTP error status is a `response`,
\ not `failed`. A body longer than the limit is `truncated` with exactly the
\ limit appended; len is the bytes the transfer appended. A followed redirect's
\ own body never reaches the vector; a `failed` or cancelled transfer may leave
\ part of its body there. The first libcurl error wins; only an otherwise
\ successful transfer maps a close failure to 23, and then a reply cut inside
\ its header block to 18.
\
\ RETRY-AFTER, CONNECTION-ID, CONNECTS, SENT, RESPONSE-STATUS, HTTP-VERSION,
\ RECEIVED and FIRST-BYTE-US read an idle handle's last transfer, a failed one
\ included.
\
\ PERFORM's callback grows the vector on the calling task. The loop task never
\ calls the vector's allocator, so each whole-body record holds a window: open,
\ the callback appends a piece that fits the block's room; full, a piece did
\ not fit, the callback answered CURL_WRITEFUNC_PAUSE and woke the owner;
\ ready, AWAIT reserved the room on the owner's task and woke the loop, which
\ reopens the window and resumes the transfer, and libcurl hands the kept piece
\ back; closed, the limit cut a piece short, which ends the transfer.
\
\ The header capture and a streamed body are open_memstream streams libcurl
\ writes with fwrite; the final header block is appended to a caller's vector
\ and memcpy moves a body's bytes into caller spans. The loop task uses no
\ CURLMOPT_SOCKETFUNCTION or CURLMOPT_TIMERFUNCTION. It wakes a stream's owner
\ for every chunk and end, and parks in package AIO and not in libcurl: after
\ every curl_multi_perform it asks curl_multi_fdset which descriptors libcurl
\ is waiting on and curl_multi_timeout how long it may wait, turns those into
\ AIO tickets, and takes the first one that ends. A streamed record's memstream
\ is rewound once all it holds is copied into spans NEXT-ARM armed. Its receive
\ keeps the server's pace until the memstream holds STREAM-HOLD-BYTES, copied
\ or not, and is then paused until the rewind, so a fast server waits in the
\ kernel's window. The pause is decided between curl_multi_perform calls, so a
\ stream holds at most the hold and one call's writes (0.6 MiB on loopback).
\
\ One byte on the wake pipe says "a record changed": a START, a NEXT-ARM, a
\ ready window, a CANCEL, an abandoned record or the stop; the loop scans the
\ table after each.
require src/lib/error.f
require src/lib/string.f
require src/lib/le.f
require src/lib/be.f
require src/lib/ffi-abi.f
require src/lib/ffi-callback.f
require src/lib/type/deftype.f
require src/lib/memory.f
require src/lib/span.f
require src/lib/num-types.f
require src/lib/task.f
require src/lib/time.f
require src/lib/fs.f
require src/lib/fd.f
require src/lib/aio.f
require src/lib/log.f
require src/lib/adt/result.f
require src/lib/vector.f

package CURL
public

NEWTYPE handle ^u8
DEFTYPE CODE
DEFTYPE HTTP-STATUS

private
CAST: ADDR>HANDLE ( ^u8 -- handle )
CAST: HANDLE>ADDR ( handle -- ^u8 )
public

\ The handle a closed or never-opened holder keeps; every use of it, CLEANUP
\ included, throws E-STATE.
: EMPTY-HANDLE ( -- handle ) NULL-PTR ADDR>HANDLE ;

: UNAVAILABLE? ( http-status -- bool )
   HTTP-STATUS>N {: status:n :}
   status 408 = status 429 = or status 500 >= status 600 < and or ;

\ The network or the server lost the exchange: lookup (5, 6), connect (7), handshake
\ (35), send (55), receive (56), cut (18), stream reset (92), timeout (28), empty (52).
: LOST? ( code -- bool )
   CODE>N {: rc:n :}
   rc 5 = rc 6 = or rc 7 = or rc 18 = or rc 28 = or rc 35 = or
   rc 52 = or rc 55 = or rc 56 = or rc 92 = or ;

\ This side failed or ended a transfer: setup (2, 4, 34, 43, 48, 49), memory (27), interface (45),
\ streams, callbacks (23, 26, 65, 88, 93), TLS (53, 54, 58, 59, 66, 77, 82), poll (99), end (42).
: LOCAL? ( code -- bool )
   CODE>N {: rc:n :}
   rc 2 = rc 4 = or rc 23 = or rc 26 = or rc 27 = or rc 34 = or
   rc 42 = or rc 43 = or rc 45 = or rc 48 = or rc 49 = or rc 53 = or
   rc 54 = or rc 58 = or rc 59 = or rc 65 = or rc 66 = or rc 77 = or
   rc 82 = or rc 88 = or rc 93 = or rc 99 = or ;

SUMTYPE init-result
   VARIANT ready handle ;VARIANT
   VARIANT failed code ;VARIANT
;SUMTYPE

SUMTYPE status
   VARIANT ok ;VARIANT
   VARIANT failed code ;VARIANT
;SUMTYPE

SUMTYPE fetch-result
   VARIANT response http-status len ;VARIANT
   VARIANT truncated http-status len ;VARIANT
   VARIANT failed code ;VARIANT
;SUMTYPE

SUMTYPE chunk-result
   VARIANT chunk http-status len ;VARIANT
   VARIANT response http-status ;VARIANT
   VARIANT failed code ;VARIANT
;SUMTYPE

E-CURL-OPERAND constant E-OPERAND
E-CURL-STATE constant E-STATE
E-CURL-LOOP constant E-LOOP
E-CURL-RESULT constant E-RESULT

$7FFFFFFF constant MAX-TIMEOUT            \ a C long option's own ceiling

private

0 constant OPT-LONG                       \ CURLOPTTYPE_LONG
10000 constant OPT-OBJECT                 \ CURLOPTTYPE_OBJECTPOINT
20000 constant OPT-FUNCTION               \ CURLOPTTYPE_FUNCTIONPOINT
30000 constant OPT-OFF                    \ CURLOPTTYPE_OFF_T
$100000 constant INFO-STRING              \ CURLINFO_STRING
$200000 constant INFO-LONG                \ CURLINFO_LONG
$600000 constant INFO-OFF                 \ CURLINFO_OFF_T

OPT-OBJECT 1 + constant OPT-WRITE-DATA    \ CURLOPT_WRITEDATA
OPT-FUNCTION 11 + constant OPT-WRITE-FUNCTION  \ CURLOPT_WRITEFUNCTION
OPT-FUNCTION 79 + constant OPT-HEADER-FUNCTION \ CURLOPT_HEADERFUNCTION
OPT-OBJECT 29 + constant OPT-HEADER-DATA  \ CURLOPT_HEADERDATA
OPT-OBJECT 2 + constant OPT-URL           \ CURLOPT_URL
OPT-OBJECT 4 + constant OPT-PROXY         \ CURLOPT_PROXY
OPT-OBJECT 177 + constant OPT-NOPROXY     \ CURLOPT_NOPROXY
OPT-OBJECT 18 + constant OPT-AGENT        \ CURLOPT_USERAGENT
OPT-OBJECT 23 + constant OPT-HTTP-HEADER  \ CURLOPT_HTTPHEADER
OPT-OBJECT 31 + constant OPT-COOKIE-FILE  \ CURLOPT_COOKIEFILE
OPT-OBJECT 36 + constant OPT-METHOD       \ CURLOPT_CUSTOMREQUEST
OPT-OBJECT 82 + constant OPT-COOKIE-JAR   \ CURLOPT_COOKIEJAR
OPT-OBJECT 103 + constant OPT-PRIVATE     \ CURLOPT_PRIVATE
OPT-OBJECT 165 + constant OPT-COPY-BODY   \ CURLOPT_COPYPOSTFIELDS
OPT-OBJECT 15 + constant OPT-BODY        \ CURLOPT_POSTFIELDS
OPT-LONG 19 + constant OPT-LOW-SPEED-LIMIT \ CURLOPT_LOW_SPEED_LIMIT
OPT-LONG 20 + constant OPT-LOW-SPEED-TIME  \ CURLOPT_LOW_SPEED_TIME
OPT-LONG 52 + constant OPT-FOLLOW         \ CURLOPT_FOLLOWLOCATION
OPT-LONG 60 + constant OPT-BODY-SIZE      \ CURLOPT_POSTFIELDSIZE
OPT-LONG 74 + constant OPT-FRESH-CONNECT  \ CURLOPT_FRESH_CONNECT
OPT-LONG 80 + constant OPT-HTTPGET        \ CURLOPT_HTTPGET
OPT-LONG 99 + constant OPT-NO-SIGNAL      \ CURLOPT_NOSIGNAL
OPT-LONG 155 + constant OPT-TIMEOUT-MS    \ CURLOPT_TIMEOUT_MS
OPT-LONG 156 + constant OPT-CONNECT-MS    \ CURLOPT_CONNECTTIMEOUT_MS
OPT-LONG 181 + constant OPT-PROTOCOLS     \ CURLOPT_PROTOCOLS
OPT-LONG 182 + constant OPT-REDIR-PROTO   \ CURLOPT_REDIR_PROTOCOLS
OPT-LONG 213 + constant OPT-KEEPALIVE     \ CURLOPT_TCP_KEEPALIVE
OPT-LONG 214 + constant OPT-KEEP-IDLE     \ CURLOPT_TCP_KEEPIDLE
OPT-LONG 215 + constant OPT-KEEP-INTERVAL \ CURLOPT_TCP_KEEPINTVL
OPT-FUNCTION 148 + constant OPT-SOCKOPT   \ CURLOPT_SOCKOPTFUNCTION
OPT-OBJECT 149 + constant OPT-SOCKOPT-DATA \ CURLOPT_SOCKOPTDATA
OPT-FUNCTION 163 + constant OPT-OPEN-SOCKET    \ CURLOPT_OPENSOCKETFUNCTION
OPT-OBJECT 164 + constant OPT-OPEN-SOCKET-DATA \ CURLOPT_OPENSOCKETDATA
OPT-FUNCTION 312 + constant OPT-PREREQ    \ CURLOPT_PREREQFUNCTION, libcurl 7.80.0
OPT-OBJECT 313 + constant OPT-PREREQ-DATA \ CURLOPT_PREREQDATA
OPT-OFF 146 + constant OPT-MAX-RECV       \ CURLOPT_MAX_RECV_SPEED_LARGE
INFO-LONG 2 + constant INFO-STATUS        \ CURLINFO_RESPONSE_CODE
INFO-STRING 21 + constant INFO-PRIVATE    \ CURLINFO_PRIVATE
INFO-OFF 57 + constant INFO-RETRY         \ CURLINFO_RETRY_AFTER
INFO-OFF 64 + constant INFO-CONNECTION    \ CURLINFO_CONN_ID, libcurl 8.2.0
INFO-LONG 26 + constant INFO-CONNECTS     \ CURLINFO_NUM_CONNECTS
INFO-LONG 46 + constant INFO-VERSION      \ CURLINFO_HTTP_VERSION
INFO-OFF 8 + constant INFO-RECEIVED       \ CURLINFO_SIZE_DOWNLOAD_T
INFO-OFF 54 + constant INFO-FIRST-BYTE    \ CURLINFO_STARTTRANSFER_TIME_T
INFO-LONG 12 + constant INFO-SENT         \ CURLINFO_REQUEST_SIZE
INFO-LONG 25 + constant INFO-OS-ERRNO     \ CURLINFO_OS_ERRNO

3 constant GLOBAL-DEFAULT                 \ CURL_GLOBAL_DEFAULT
0 constant CURLE-OK
2 constant CURLE-FAILED-INIT
27 constant CURLE-OUT-OF-MEMORY
23 constant CURLE-WRITE-ERROR
18 constant CURLE-PARTIAL-FILE
7 constant CURLE-COULDNT-CONNECT
1000 constant NOT-PUBLIC-RC               \ past every CURLcode, which libcurl numbers up from 0
$10000001 constant WRITE-PAUSE            \ CURL_WRITEFUNC_PAUSE

1 constant PROTO-HTTP                     \ CURLPROTO_HTTP
2 constant PROTO-HTTPS                    \ CURLPROTO_HTTPS
PROTO-HTTP PROTO-HTTPS or constant PROTO-WEB

999 constant MAX-STATUS
$08 constant CELL-BYTES

\ Per-task cells that foreign calls read or fill.
$58 TASK:+USERS IO-STORAGE u8
: INFO-CELL ( -- ^u8 ) 0 IO-STORAGE ;
: BUF-CELL ( -- ^u8 ) $08 IO-STORAGE ;
: LEN-CELL ( -- ^u8 ) $10 IO-STORAGE ;
: HBUF-CELL ( -- ^u8 ) $18 IO-STORAGE ;
: HLEN-CELL ( -- ^u8 ) $20 IO-STORAGE ;
: OPTION-CELL ( -- ^u8 ) $28 IO-STORAGE ;
: ADDRESS-BUF ( -- ^u8 ) $30 IO-STORAGE ;
: ADDRESS-LEN ( -- ^u8 ) $40 IO-STORAGE ;
: TYPE-CELL ( -- ^u8 ) $48 IO-STORAGE ;
: TYPE-LEN ( -- ^u8 ) $50 IO-STORAGE ;


\ CURL* and FILE* are OPAQUE here, and so is curl_slist* outside SLIST-RELEASE;
\ all three are declared `n`: both host ABIs pass a pointer and an integer in
\ the same register. Only a span Habu or the callee really reads or writes is
\ declared `^u8`. The two fixed arguments precede a variadic value.
VERSIONED-LIBRARY curl 4

FUNCTION: GLOBAL-INIT curl_global_init ( n -- i32 ) ;FUNCTION
FUNCTION: EASY-INIT curl_easy_init ( -- n ) ;FUNCTION
FUNCTION: EASY-CLEANUP curl_easy_cleanup ( n -- ) ;FUNCTION
FUNCTION: EASY-RESET curl_easy_reset ( n -- ) ;FUNCTION
FUNCTION: EASY-PERFORM curl_easy_perform ( n -- i32 ) ;FUNCTION
FUNCTION: SETOPT-NUM curl_easy_setopt ( n n n -- i32 ) 2 VARIADIC ;FUNCTION
FUNCTION: SETOPT-SPAN curl_easy_setopt ( n n ^u8 -- i32 ) 2 VARIADIC ;FUNCTION
FUNCTION: SLIST-APPEND curl_slist_append ( n n -- n ) ;FUNCTION
FUNCTION: SLIST-FREE curl_slist_free_all ( n -- ) ;FUNCTION
FUNCTION: EASY-STRERROR curl_easy_strerror ( n -- ^u8 ) ;FUNCTION
FUNCTION: EASY-PAUSE curl_easy_pause ( n n -- i32 ) ;FUNCTION

FUNCTION: GETINFO-CELL curl_easy_getinfo ( n n ^u8 -- i32 )
   2 VARIADIC
;FUNCTION


\ CURLM* is opaque like CURL*, every answer is a CURLMcode.
\ curl_multi_info_read answers a CURLMsg* or zero, which is foreign memory this
\ package copies before it reads, and curl_multi_fdset fills three fd_sets the
\ CALLER cleared.
FUNCTION: MULTI-INIT curl_multi_init ( -- n ) ;FUNCTION
FUNCTION: MULTI-CLEANUP curl_multi_cleanup ( n -- i32 ) ;FUNCTION
FUNCTION: MULTI-ADD curl_multi_add_handle ( n n -- i32 ) ;FUNCTION
FUNCTION: MULTI-REMOVE curl_multi_remove_handle ( n n -- i32 ) ;FUNCTION
FUNCTION: MULTI-PERFORM curl_multi_perform ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: MULTI-INFO-READ curl_multi_info_read ( n ^u8 -- n ) ;FUNCTION
FUNCTION: MULTI-FDSET curl_multi_fdset ( n ^u8 ^u8 ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: MULTI-TIMEOUT curl_multi_timeout ( n ^u8 -- i32 ) ;FUNCTION


PROCESS-SYMBOLS

FUNCTION: STREAM-CLOSE fclose ( n -- i32 ) ;FUNCTION
FUNCTION: STREAM-FLUSH fflush ( n -- i32 ) ;FUNCTION
FUNCTION: STREAM-SEEK fseek ( n n n -- i32 ) ;FUNCTION
FUNCTION: TEXT-LENGTH strlen ( n -- n ) ;FUNCTION
FUNCTION: ENV-READ getenv ( ^u8 -- n ) ;FUNCTION
FUNCTION: RELEASE free ( n -- ) ;FUNCTION
FUNCTION: NEW-STATE calloc ( n n -- n ) ;FUNCTION
FUNCTION: MEMSTREAM open_memstream ( ^u8 ^u8 -- n ) ;FUNCTION
FUNCTION: COPY-OUT memcpy ( ^u8 n n -- n ) ;FUNCTION
FUNCTION: SOCKET-NEW socket ( n n n -- i32 ) ;FUNCTION
FUNCTION: OPTION-SET setsockopt ( n n n str -- i32 ) ;FUNCTION
FUNCTION: NAME-GET getsockname ( n ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: OPTION-GET getsockopt ( n n n ^u8 ^u8 -- i32 ) ;FUNCTION


: WITHIN-RANGE ( n n n -- ) {: value:n minimum:n maximum:n :}
   value minimum < value maximum > or if E-OPERAND throw then ;


\ A request body, a destination span, a string option and a header line are the
\ caller's own storage, bounded only by what the caller allocated.
: AT-LEAST ( n n -- ) {: value:n minimum:n :}
   value minimum < if E-OPERAND throw then ;


\ Every foreign cell here is little-endian.
: CELL-CLEAR ( ^u8 -- ) {: target :}
   CELL-BYTES 0 do 0 target i + c! loop ;


: HANDLE-CELL ( handle -- n ) {: subject:handle :}
   subject HANDLE>ADDR dup NULL-PTR = if E-STATE throw then PTR>N ;


: CODE>STATUS ( n -- status ) {: rc:n :}
   rc CURLE-OK = if CURL-STATUS:OK exit then
   rc >CODE CURL-STATUS:FAILED ;


: OUT-OF-MEMORY ( -- status )
   CURLE-OUT-OF-MEMORY >CODE CURL-STATUS:FAILED ;


CAST: >BYTES ( n -- ^u8 )


\ A URL, a header line or a response can carry a credential, so every text
\ copy, request list and response buffer this file frees is zeroed first.
\ libcurl's own receive and TLS buffers, and the copies open_memstream leaves
\ behind as it grows a capture, are outside that guarantee.
: BYTES-WIPE ( n n -- )
   {: source:n u:n :}
   source >BYTES {: bytes :}
   u 0 ?do 0 bytes i + c! loop ;


: WIPE ( n -- )
   dup TEXT-LENGTH BYTES-WIPE ;


\ A capture whose stream never published a buffer is zero, which owns nothing.
: BYTES-RELEASE ( n n -- )
   {: source:n u:n :}
   source 0= if exit then
   source u BYTES-WIPE
   source RELEASE ;


\ libcurl reads a NUL-terminated copy and duplicates it for itself, so the copy
\ is a scope that lasts only for the call.
: TEXT-ROOM ( n -- NUM:alloc-byte-len )
   {: u:n :}
   u 0 AT-LEAST
   u FFI:CSTR-ROOM MEM:BYTES-ALLOC-LEN ;


: TEXT-WIPE ( SPAN:span<u8> -- ) 0 swap SPAN:FILL ;


\ A request list is curl_slist { char *data; struct curl_slist *next; }.
: SLIST-RELEASE ( n -- )
   {: list:n :}
   list begin dup 0 <> while
      dup >BYTES LE:U64@ WIPE
      >BYTES CELL-BYTES + LE:U64@
   repeat drop
   list SLIST-FREE ;


: SET-NUM-RAW ( handle n n -- n ) {: subject:handle option:n value:n :}
   subject HANDLE-CELL option value SETOPT-NUM ;


: TEXT-SETOPT ( n n str SPAN:span<u8> -- n )
   {: easy:n option:n text:str copy :}
   easy option text copy FFI:CSTR FFI:>CELL SETOPT-NUM
   copy TEXT-WIPE ;


: SET-TEXT-RAW ( handle n str -- n )
   {: subject:handle option:n text:str :}
   subject HANDLE-CELL option text text STR:LEN TEXT-ROOM
   [: MEM:ALLOCATION>SPAN TEXT-SETOPT ;] MEM:WITH-BYTES ;


: SET-TEXT ( handle n str -- status )
   SET-TEXT-RAW CODE>STATUS ;


\ Runs the next setter only while every earlier one answered CURLE_OK.
: OK-THEN ( n [ -- n ] -- n )
   swap dup CURLE-OK <> if nip exit then
   drop execute ;


: LOOPBACK-LIST ( -- str ) s" 127.0.0.0/8,::1,localhost" ;


\ no_proxy, or NO_PROXY when no_proxy is unset or empty, as libcurl reads them:
\ through libc, so a setenv after the process started counts.
: ENV-NOPROXY ( -- str )
   S\" no_proxy\z" STR:DATA ENV-READ
   dup 0<> if dup >BYTES c@ 0= if drop 0 then then
   dup 0= if drop S\" NO_PROXY\z" STR:DATA ENV-READ then
   dup 0= if drop s" " exit then
   dup >BYTES swap TEXT-LENGTH >str ;


: NOPROXY-JOIN ( handle str SPAN:span<u8> -- n ) {: subject:handle env:str buf :}
   LOOPBACK-LIST STR:LEN {: k:n :}
   LOOPBACK-LIST buf SPAN:COPY
   s" ," buf k SPAN:SKIP SPAN:COPY
   env buf k 1+ SPAN:SKIP SPAN:COPY
   subject OPT-NOPROXY  buf k 1+ env STR:LEN + SPAN:TAKE SPAN:$  SET-TEXT-RAW ;


\ Replaces libcurl's reading of no_proxy, so the environment's list, read here,
\ is appended; libcurl honours * only as the whole list, so it stands alone.
: NOPROXY! ( handle -- n ) {: subject:handle :}
   ENV-NOPROXY {: env:str :}
   env s" *" STR:= if subject OPT-NOPROXY env SET-TEXT-RAW exit then
   subject env  LOOPBACK-LIST STR:LEN 1+ env STR:LEN + MEM:BYTES-ALLOC-LEN
   [: MEM:ALLOCATION>SPAN NOPROXY-JOIN ;] MEM:WITH-BYTES ;


\ One record per CURL*, lasting exactly as long. S.VALID: 0 none, VALID-WHOLE a
\ response's headers, VALID-EARLY a stream's, published once its body began.
\ S.REJECTED: 1 once the check rejected an address in the current transfer.
\ S.ERRNO-MARK: libcurl's OS errno as the transfer began, last made a
\ socket or was about to send its request; S.ERRNO: its own, as it ended.
0 constant S.LIST
8 constant S.RESPONSE
16 constant S.LENGTH
24 constant S.VALID
32 constant S.ENDED
40 constant S.REJECTED
48 constant S.CONNECTION
56 constant S.ERRNO
64 constant S.ERRNO-MARK
9 constant STATE-CELLS
1 constant VALID-WHOLE
2 constant VALID-EARLY

: STATE-GET ( n -- n ) {: easy:n :}
   INFO-CELL CELL-CLEAR
   easy INFO-PRIVATE INFO-CELL GETINFO-CELL CURLE-OK <> if E-RESULT throw then
   INFO-CELL LE:U64@ dup 0= if E-STATE throw then ;

: STATE-FIELD ( n n -- ^u8 )
   {: state:n offset:n :}
   state >BYTES offset + ;

: STATE-LIST@ ( n -- n ) S.LIST STATE-FIELD LE:U64@ ;
: STATE-RESP@ ( n -- n ) S.RESPONSE STATE-FIELD LE:U64@ ;
: STATE-LEN@ ( n -- n ) S.LENGTH STATE-FIELD LE:U64@ ;
: STATE-VALID@ ( n -- n ) S.VALID STATE-FIELD LE:U64@ ;
: STATE-ENDED@ ( n -- n ) S.ENDED STATE-FIELD LE:U64@ ;
: ENDED-NOW ( n -- ) TIME:MONO-NS swap S.ENDED STATE-FIELD LE:U64! ;

: STATE-CLEAR-RESPONSE ( n -- ) {: state:n :}
   state STATE-RESP@ state STATE-LEN@ BYTES-RELEASE
   0 state S.RESPONSE STATE-FIELD LE:U64!
   0 state S.LENGTH STATE-FIELD LE:U64!
   0 state S.VALID STATE-FIELD LE:U64! ;

: STATE-CLEAR-LIST ( n -- )
   {: state:n :}
   state STATE-LIST@ dup 0 <> if SLIST-RELEASE else drop then
   0 state S.LIST STATE-FIELD LE:U64! ;

: STATE-PUBLISH ( n n n n -- ) {: easy:n source:n u:n valid:n :}
   easy STATE-GET {: state:n :}
   state STATE-CLEAR-RESPONSE
   source state S.RESPONSE STATE-FIELD LE:U64!
   u state S.LENGTH STATE-FIELD LE:U64!
   valid state S.VALID STATE-FIELD LE:U64! ;

: STATE-REJECTED! ( n n -- ) S.REJECTED STATE-FIELD LE:U64! ;
: STATE-CONNECTION@ ( n -- n ) S.CONNECTION STATE-FIELD LE:U64@ ;
: STATE-CONNECTION! ( n n -- ) S.CONNECTION STATE-FIELD LE:U64! ;

: ERRNO-NOW ( n -- n ) {: easy:n :}
   INFO-CELL CELL-CLEAR
   easy INFO-OS-ERRNO INFO-CELL GETINFO-CELL
   CURLE-OK = if INFO-CELL LE:U64@ else 0 then ;

: ERRNO-MARK ( n -- ) {: easy:n :}
   easy ERRNO-NOW easy STATE-GET S.ERRNO-MARK STATE-FIELD LE:U64! ;

\ libcurl overwrites its errno on each failing socket call and never clears
\ it; it answers CURLE_COULDNT_CONNECT only after its last address's connect
\ failed, so that errno is the transfer's own even when equal to the mark.
: ERRNO-SETTLE ( n n -- ) {: rc:n easy:n :}
   easy STATE-GET {: state:n :}
   easy ERRNO-NOW {: errno:n :}
   rc CURLE-COULDNT-CONNECT =
   errno state S.ERRNO-MARK STATE-FIELD LE:U64@ <> or if errno else 0 then
   state S.ERRNO STATE-FIELD LE:U64! ;

: CONNECTION-READ ( n -- ) {: easy:n :}
   INFO-CELL CELL-CLEAR
   easy INFO-CONNECTION INFO-CELL GETINFO-CELL
   CURLE-OK = if INFO-CELL LE:U64@ else -1 then
   easy STATE-GET STATE-CONNECTION!
   easy ERRNO-MARK ;


\ What a transfer about to start keeps of the handle's last one: nothing.
: STATE-BEGIN ( n -- ) {: state:n :}
   state STATE-CLEAR-RESPONSE
   0 state S.ENDED STATE-FIELD LE:U64!
   0 state STATE-REJECTED!
   -1 state STATE-CONNECTION!
   0 state S.ERRNO STATE-FIELD LE:U64! ;


\ libcurl answers CURLE_COULDNT_CONNECT once no address it tried connected;
\ the check's mark tells a rejected one apart.
: REJECTED-RC ( n n -- n ) {: state:n rc:n :}
   rc CURLE-COULDNT-CONNECT <> if rc exit then
   state S.REJECTED STATE-FIELD LE:U64@ 0= if rc exit then
   NOT-PUBLIC-RC ;

: STATE-DESTROY ( n -- )
   {: state:n :}
   state STATE-CLEAR-RESPONSE
   state STATE-CLEAR-LIST
   state RELEASE ;


\ A list this call created and could not publish is freed here; an appended-to
\ list is already the head the private slot holds, so it stays owned either way.
: HEADER-STORE ( n n n n -- status )
   {: easy:n state:n old:n list:n :}
   easy OPT-HTTP-HEADER list SETOPT-NUM dup CURLE-OK <> if
      old 0= if list SLIST-RELEASE then
      CODE>STATUS exit
   then drop
   list state S.LIST STATE-FIELD LE:U64!
   CURL-STATUS:OK ;


\ curl_slist_append duplicates the line into the node it adds.
: TEXT-APPEND ( n str SPAN:span<u8> -- n )
   {: old:n text:str copy :}
   old text copy FFI:CSTR FFI:>CELL SLIST-APPEND
   copy TEXT-WIPE ;


: HEADER-APPEND ( n str -- status )
   {: easy:n text:str :}
   easy STATE-GET {: state:n :}
   state STATE-LIST@ {: old:n :}
   old text text STR:LEN TEXT-ROOM
   [: MEM:ALLOCATION>SPAN TEXT-APPEND ;] MEM:WITH-BYTES {: list:n :}
   list 0= if OUT-OF-MEMORY exit then
   easy state old list HEADER-STORE ;


\ libcurl sends a header line as it is: a CR or LF inside it would end the line
\ early and send the rest as a line of its own.
: ONE-LINE ( str -- )
   {: text:str :}
   text STR:LEN 0 ?do
      text STR:DATA i + c@ dup $0D = swap $0A = or if E-OPERAND throw then
   loop ;


\ The two cells open_memstream publishes the finished buffer and its length in
\ are the CALLER'S, not this word's: PERFORM passes its own task's pair, while a
\ multiplexed transfer passes its record's, because the task that closes that
\ stream is the loop and not the task that opened it.
: STREAM-OPEN ( ^u8 ^u8 -- n ) {: buf len :}
   buf CELL-CLEAR
   len CELL-CLEAR
   buf len MEMSTREAM ;


\ open_memstream publishes its buffer and length when the stream closes; the
\ buffer is the caller's to free from then on.
: STREAM-TAKE ( n ^u8 ^u8 -- n n n ) {: stream:n buf len :}
   stream STREAM-CLOSE 0= if CURLE-OK else CURLE-WRITE-ERROR then
   buf LE:U64@ len LE:U64@ rot ;


\ A body the limit cut short is `truncated` whatever code ends the transfer:
\ 23 over HTTP/1.1, 56 over HTTP/2 on libcurl 8.7.1.
: BODY-RC ( n bool -- n ) {: rc:n rejected:bool :}
   rejected if CURLE-OK else rc then ;


: FIRST-ERROR ( n n -- n ) {: prior:n next:n :}
   prior CURLE-OK <> if prior else next then ;


: DATA-CLEAR ( n -- n ) {: easy:n :}
   easy OPT-WRITE-DATA 0 SETOPT-NUM
   easy OPT-HEADER-DATA 0 SETOPT-NUM FIRST-ERROR ;


: STATUS-TRY ( n -- n bool ) {: easy:n :}
   INFO-CELL CELL-CLEAR
   easy INFO-STATUS INFO-CELL GETINFO-CELL CURLE-OK <> if 0 false exit then
   INFO-CELL LE:U64@ dup 0 < over MAX-STATUS > or if drop 0 false exit then
   true ;


: BODY-COPY ( ^u8 n n -- ) {: target source:n u:n :}
   u 0= if exit then
   source 0= if E-RESULT throw then
   target source u COPY-OUT drop ;


: FETCH-RESULT ( n n bool -- fetch-result ) {: status:n u:n full:bool :}
   full if
      status >HTTP-STATUS u >LEN CURL-FETCH--RESULT:TRUNCATED exit
   then
   status >HTTP-STATUS u >LEN CURL-FETCH--RESULT:RESPONSE ;


: FETCH-FAILED ( n -- fetch-result ) {: rc:n :}
   rc >CODE CURL-FETCH--RESULT:FAILED ;


: FLAG>N ( bool -- n )
   if 1 else 0 then ;


\ Process-wide, as curl_global_init requires. A build leaves the flag out, so a
\ program initialises libcurl on its first use.
SCRATCH-VARIABLE GLOBAL-DONE


: GLOBAL-READY ( -- n )
   GLOBAL-DONE @ 0 <> if CURLE-OK exit then
   GLOBAL-DEFAULT GLOBAL-INIT dup CURLE-OK <> if exit then
   1 GLOBAL-DONE ! ;


\ Only HTTP and HTTPS, for the first URL and for whatever a redirect names, so a
\ file:// or ftp:// URL out of a scraped page fails with CURLE_UNSUPPORTED_PROTOCOL
\ before anything opens. The bitmask options are deprecated in favour of
\ CURLOPT_PROTOCOLS_STR (318) and CURLOPT_REDIR_PROTOCOLS_STR (319), which need
\ libcurl 7.85; the bitmasks are still honoured and need no version floor.
: SCHEMES ( n -- n ) {: easy:n :}
   easy OPT-PROTOCOLS PROTO-WEB SETOPT-NUM dup CURLE-OK <> if exit then drop
   easy OPT-REDIR-PROTO PROTO-WEB SETOPT-NUM ;


\ With a write function set and none for headers, libcurl hands the header
\ lines to the write function; fwrite keeps them in the capture stream.
: HEADER-SINK ( n -- n ) {: easy:n :}
   FFI:PROCESS-HANDLE s\" fwrite\z" STR:DATA FFI:DLSYM {: put:n :}
   put 0= if CURLE-FAILED-INIT exit then
   easy OPT-HEADER-FUNCTION put SETOPT-NUM ;


60 constant DEAD-SECONDS                  \ keepalive period, unacknowledged-data limit
0 constant SOCKOPT-OK                     \ CURL_SOCKOPT_OK
1 constant SOCKOPT-ERROR                  \ CURL_SOCKOPT_ERROR
6 constant IPPROTO-TCP
2 constant AF-INET
1 constant SOCK-STREAM
$10 constant ADDRESS-BYTES                \ a struct sockaddr; getsockname cuts a longer one

\ Linux's TCP_USER_TIMEOUT counts milliseconds, Darwin's TCP_RXT_CONNDROPTIME
\ seconds.
: DROP-OPTION ( -- n ) HB-TARGET-LINUX? if 18 else $80 then ;
: DROP-AFTER ( -- n )
   HB-TARGET-LINUX? if DEAD-SECONDS 1000 * else DEAD-SECONDS then ;

: AF-INET6 ( -- n ) HB-TARGET-LINUX? if 10 else 30 then ;
: SOCKET-LEVEL ( -- n ) HB-TARGET-LINUX? if 1 else $FFFF then ;
: TYPE-OPTION ( -- n ) HB-TARGET-LINUX? if 3 else $1008 then ;

\ A sockaddr's family is a u16 at 0 on Linux; Darwin's byte 0 is the length.
: FAMILY ( -- n )
   HB-TARGET-LINUX? if ADDRESS-BUF LE:U16@ else ADDRESS-BUF 1+ c@ then ;

: IP? ( n -- bool ) {: family:n :}
   family AF-INET = family AF-INET6 = or ;


\ `: ` and the host's text for errno e; nothing for 0, no host reason.
: CAUSE+ ( n -- ) {: e:n :}
   e 0 <> if s" : " LOG:TEXT+ e FS:ERRNO$ LOG:TEXT+ then ;


: SOCKET-FAILED ( n n str -- n ) {: fd:n e:n call:str :}
   LOG:ERROR s" curl" LOG:LINE
   call LOG:TEXT+ s"  failed on socket " LOG:TEXT+ fd LOG:INT+
   s" , so libcurl fails its connection" LOG:TEXT+
   e CAUSE+ LOG:;LINE SOCKOPT-ERROR ;


: LIMIT-SET ( n -- n ) {: fd:n :}
   DROP-AFTER OPTION-CELL LE:U32!
   fd IPPROTO-TCP DROP-OPTION OPTION-CELL 4 >str OPTION-SET
   0= if SOCKOPT-OK exit then
   fd FFI:ERRNO s" setsockopt" SOCKET-FAILED ;


\ int sockopt(void *easy, curl_socket_t fd, curlsocktype) on
\ each socket libcurl makes; CURL_SOCKOPT_ERROR fails it.
CALLBACK: SOCKET-SETUP ( n i32 i32 -- i32 ) SOCKOPT-ERROR FALLBACK ;CALLBACK

\ Keeps the connection's id, a failed one's too. TCP ends once
\ data waits DEAD-SECONDS unacked or, on Linux, unsent.
: SOCKET-LIMIT ( n n n -- n ) drop {: easy:n fd:n :}
   easy CONNECTION-READ
   ADDRESS-BYTES ADDRESS-LEN LE:U32!
   fd ADDRESS-BUF ADDRESS-LEN NAME-GET 0<> if
      fd FFI:ERRNO s" getsockname" SOCKET-FAILED exit
   then
   FAMILY IP? 0= if SOCKOPT-OK exit then
   4 TYPE-LEN LE:U32!
   fd SOCKET-LEVEL TYPE-OPTION TYPE-CELL TYPE-LEN OPTION-GET 0<> if
      fd FFI:ERRNO s" getsockopt" SOCKET-FAILED exit
   then
   TYPE-CELL LE:U32@ SOCK-STREAM <> if SOCKOPT-OK exit then
   fd LIMIT-SET ;
' SOCKET-LIMIT SOCKET-SETUP-BODY !


\ A NAT may drop a flow idle for minutes and tell neither end; a probe after
\ DEAD-SECONDS idle keeps the flow alive.
: KEEPALIVE ( n -- n ) {: easy:n :}
   easy OPT-KEEPALIVE 1 SETOPT-NUM dup CURLE-OK <> if exit then drop
   easy OPT-KEEP-IDLE DEAD-SECONDS SETOPT-NUM
   dup CURLE-OK <> if exit then drop
   easy OPT-KEEP-INTERVAL DEAD-SECONDS SETOPT-NUM ;

\ libcurl calls cb on whichever task drives the handle.
: CB-SINK ( n FFI-CB:callback n n -- n )
   {: easy:n cb opt:n data-opt:n :}
   cb TASK:CALLER-CONTEXT FFI-CB:ENTRY {: entry:n :}
   easy opt entry SETOPT-NUM
   [: easy data-opt easy SETOPT-NUM ;] OK-THEN ;


\ int prereq(void *easy, char *, char *, int, int) as each
\ request goes out on its connection; 0 lets it go.
CALLBACK: PREREQ ( n n n n n -- i32 ) 0 FALLBACK ;CALLBACK

\ libcurl names an ended transfer's connection only once no
\ other uses it, so the id is read while this one holds it.
: CONNECTION-KEEP ( n n n n n -- n )
   2drop 2drop {: easy:n :}
   easy CONNECTION-READ
   0 ;
' CONNECTION-KEEP PREREQ-BODY !


\ libcurl must not reach for signals inside a tasked engine. A stall ends only
\ its HTTP/2 stream; SOCKET-LIMIT takes a dead connection out of the pool.
: DEFAULTS ( n -- n ) {: easy:n :}
   easy OPT-NO-SIGNAL 1 SETOPT-NUM dup CURLE-OK <> if exit then drop
   easy KEEPALIVE dup CURLE-OK <> if exit then drop
   easy SOCKET-SETUP OPT-SOCKOPT OPT-SOCKOPT-DATA CB-SINK
   dup CURLE-OK <> if exit then drop
   easy HEADER-SINK dup CURLE-OK <> if exit then drop
   easy PREREQ OPT-PREREQ OPT-PREREQ-DATA CB-SINK
   dup CURLE-OK <> if exit then drop
   easy SCHEMES ;

public

: INIT ( -- init-result )
   GLOBAL-READY dup CURLE-OK <> if >CODE CURL-INIT--RESULT:FAILED exit then drop
   EASY-INIT dup 0= if
      drop CURLE-FAILED-INIT >CODE CURL-INIT--RESULT:FAILED exit
   then
   {: easy:n :}
   easy DEFAULTS dup CURLE-OK <> if
      easy EASY-CLEANUP >CODE CURL-INIT--RESULT:FAILED exit
   then drop
   STATE-CELLS CELL-BYTES NEW-STATE dup 0= if
      drop easy EASY-CLEANUP CURLE-OUT-OF-MEMORY >CODE CURL-INIT--RESULT:FAILED exit
   then
   {: state:n :}
   -1 state STATE-CONNECTION!
   easy OPT-PRIVATE state SETOPT-NUM dup CURLE-OK <> if
      state RELEASE easy EASY-CLEANUP >CODE CURL-INIT--RESULT:FAILED exit
   then drop
   easy >BYTES ADDR>HANDLE CURL-INIT--RESULT:READY ;


: URL! ( handle str -- status ) {: subject:handle text:str :}
   text STR:LEN 1 AT-LEAST
   subject OPT-URL text SET-TEXT-RAW
   [: subject NOPROXY! ;] OK-THEN CODE>STATUS ;


\ An empty proxy disables proxies, including those named by the environment.
: PROXY! ( handle str -- status )
   {: subject:handle text:str :}
   subject OPT-PROXY text SET-TEXT ;


\ Set again, the new name replaces the one before, as a HEADER+ line cannot be;
\ a User-Agent line added with HEADER+ is sent in its place.
: AGENT! ( handle str -- status )
   {: subject:handle text:str :}
   text STR:LEN 1 AT-LEAST
   text ONE-LINE
   subject OPT-AGENT text SET-TEXT ;


\ libcurl picks GET by default and POST once BODY! has been used. METHOD!
\ overrides the verb without changing anything else about the request, and the
\ override is sent on every request, redirected ones included: METHOD! "POST"
\ stays POST across a 302 or 303. A POST that should follow 302 or 303 as GET
\ uses BODY! alone.
: METHOD! ( handle ^u8 n -- status ) {: subject:handle text u:n :}
   u 1 AT-LEAST
   subject OPT-METHOD text u >str SET-TEXT ;


\ Plain GET again: no body, no Content-Length or form Content-Type, and no
\ METHOD! override; a null CURLOPT_CUSTOMREQUEST is libcurl's way to drop one.
\ The URL, headers, cookies and every other option stay.
: GET! ( handle -- status ) {: subject:handle :}
   subject OPT-HTTPGET 1 SET-NUM-RAW dup CURLE-OK <> if CODE>STATUS exit then drop
   subject OPT-METHOD 0 SET-NUM-RAW CODE>STATUS ;


: HEADER+ ( handle str -- status ) {: subject:handle text:str :}
   text STR:LEN 1 AT-LEAST
   text ONE-LINE
   subject HANDLE-CELL text HEADER-APPEND ;


\ The span is borrowed for this call: libcurl copies the body out of it, and its
\ declared length is set first because the copy reads that length.
: BODY! ( handle str -- status ) {: subject:handle bytes:str :}
   bytes STR:LEN 0 AT-LEAST
   subject OPT-BODY-SIZE bytes STR:LEN SET-NUM-RAW dup CURLE-OK <> if CODE>STATUS exit then drop
   subject HANDLE-CELL OPT-COPY-BODY bytes STR:DATA SETOPT-SPAN CODE>STATUS ;


\ No copy: each transfer the handle runs before RESET or a new body reads these
\ bytes, so none changes or frees them in flight, not even a task's cleanup.
: BORROW-BODY! ( handle str -- status ) {: subject:handle bytes:str :}
   bytes STR:LEN 0 AT-LEAST
   subject OPT-BODY-SIZE bytes STR:LEN SET-NUM-RAW dup CURLE-OK <> if CODE>STATUS exit then drop
   subject HANDLE-CELL OPT-BODY bytes STR:DATA SETOPT-SPAN CODE>STATUS ;


\ Cookies read at request time. An empty path starts the cookie engine with no
\ stored cookies, which is libcurl's own spelling for "keep session cookies".
: COOKIE-FILE! ( handle str -- status ) {: subject:handle path:str :}
   subject OPT-COOKIE-FILE path SET-TEXT ;


\ Cookies written back when the handle is cleaned up.
: COOKIE-JAR! ( handle str -- status ) {: subject:handle path:str :}
   path STR:LEN 1 AT-LEAST
   subject OPT-COOKIE-JAR path SET-TEXT ;


\ The whole transfer's limit, not one read's. Zero removes it.
: TIMEOUT! ( handle ms -- status ) {: subject:handle limit:ms :}
   limit MS>N 0 MAX-TIMEOUT WITHIN-RANGE
   subject OPT-TIMEOUT-MS limit MS>N SET-NUM-RAW CODE>STATUS ;


\ Ends a transfer under `rate` bytes a second for `seconds` s, and a connect
\ (DNS, TCP, TLS) past `seconds`; zero in either restores libcurl's defaults.
: LOW-SPEED! ( handle n n -- status ) {: subject:handle rate:n seconds:n :}
   rate 0 MAX-TIMEOUT WITHIN-RANGE
   seconds 0 MAX-TIMEOUT WITHIN-RANGE
   subject OPT-LOW-SPEED-LIMIT rate SET-NUM-RAW dup CURLE-OK <> if
      CODE>STATUS exit
   then drop
   subject OPT-LOW-SPEED-TIME seconds SET-NUM-RAW dup CURLE-OK <> if
      CODE>STATUS exit
   then drop
   rate 0= if 0 else seconds 1000 * then {: bound:n :}
   subject OPT-CONNECT-MS bound SET-NUM-RAW CODE>STATUS ;


: FOLLOW! ( handle bool -- status ) {: subject:handle on:bool :}
   subject OPT-FOLLOW on FLAG>N SET-NUM-RAW CODE>STATUS ;


\ False restores libcurl's default attempt to reuse a connection from its pool.
: FRESH-CONNECT! ( handle bool -- status ) {: subject:handle on:bool :}
   subject OPT-FRESH-CONNECT on FLAG>N SET-NUM-RAW CODE>STATUS ;


\ The code a transfer under PUBLIC-ONLY! fails with when an address it would
\ connect to was not public and no other connected; neither LOST? nor LOCAL?.
: NOT-PUBLIC ( -- code ) NOT-PUBLIC-RC >CODE ;


private

\ Whether the top bits of a w-bit address equal net's.
: PREFIX? ( n n n n -- bool ) {: a:n net:n bits:n w:n :}
   a net xor w bits - rshift 0= ;

: V4-IN? ( n n n -- bool ) 32 PREFIX? ;
: V6-IN? ( n n n -- bool ) 64 PREFIX? ;


\ 0/8 this network, 10/8, 172.16/12 and 192.168/16 private, 100.64/10
\ shared, 127/8 loopback, 169.254/16 link-local.
: V4-LOCAL? ( n -- bool ) {: a:n :}
   a $00000000 8 V4-IN?  a $0A000000 8 V4-IN? or
   a $AC100000 12 V4-IN? or  a $C0A80000 16 V4-IN? or
   a $64400000 10 V4-IN? or  a $7F000000 8 V4-IN? or
   a $A9FE0000 16 V4-IN? or ;


\ Protocol assignments, documentation (three), 6to4 relay anycast,
\ benchmarking, multicast, and reserved with broadcast, in the code's order.
: V4-SET-ASIDE? ( n -- bool ) {: a:n :}
   a $C0000000 24 V4-IN?  a $C0000200 24 V4-IN? or
   a $C6336400 24 V4-IN? or  a $CB007100 24 V4-IN? or
   a $C0586300 24 V4-IN? or  a $C6120000 15 V4-IN? or
   a $E0000000 4 V4-IN? or  a $F0000000 4 V4-IN? or ;


: V4-PUBLIC? ( n -- bool ) {: a:n :}
   a V4-LOCAL? a V4-SET-ASIDE? or 0= ;


\ ::ffff:0:0/96 mapped and 64:ff9b::/96 NAT64 addresses reach the IPv4
\ address in their last four bytes.
: V6-EMBEDS? ( ^u8 -- bool ) {: p :}
   p BE:U64@ p 8 + BE:U32@ {: hi:n mid:n :}
   hi 0= mid $FFFF = and
   hi $0064FF9B00000000 = mid 0= and or ;


\ The top 64 bits lie in 2001::/23 (protocol assignments, Teredo included),
\ 2001:db8::/32 or 3fff::/20 (documentation) or 2002::/16 (6to4).
: V6-SET-ASIDE? ( n -- bool ) {: hi:n :}
   hi $2001000000000000 23 V6-IN?
   hi $20010DB800000000 32 V6-IN? or
   hi $2002000000000000 16 V6-IN? or
   hi $3FFF000000000000 20 V6-IN? or ;


\ Global unicast is 2000::/3; every other IPv6 range is not public.
: V6-GLOBAL? ( n -- bool ) {: hi:n :}
   hi $2000000000000000 3 V6-IN?  hi V6-SET-ASIDE? 0= and ;


: V6-PUBLIC? ( ^u8 -- bool ) {: p :}
   p V6-EMBEDS? if p 12 + BE:U32@ V4-PUBLIC? exit then
   p BE:U64@ V6-GLOBAL? ;

public

\ Whether four bytes of IPv4 or sixteen of IPv6, in network order, are a public
\ address by the file header's rule; any other length is not.
: PUBLIC-ADDRESS? ( str -- bool ) {: a:str :}
   a STR:LEN 4 = if a STR:DATA BE:U32@ V4-PUBLIC? exit then
   a STR:LEN 16 = if a STR:DATA V6-PUBLIC? exit then
   false ;


private


\ struct curl_sockaddr { int family, socktype, protocol; unsigned addrlen;
\ struct sockaddr addr; }: sin_addr is at addr's byte 4, sin6_addr at its 8.
: SOCKADDR-BYTES ( ^u8 -- str ) {: at :}
   at LE:U32@ {: family:n :}
   family AF-INET = if at 20 + 4 >str exit then
   family AF-INET6 = if at 24 + 16 >str exit then
   at 0 >str ;


\ curl_socket_t opensocket(void *state, curlsocktype, struct curl_sockaddr *).
\ CURL_SOCKET_BAD, -1, makes libcurl try its next address; a throw answers it.
CALLBACK: OPEN-SOCKET ( n n ^u8 -- i32 ) -1 FALLBACK ;CALLBACK

\ A public address gets the socket libcurl's own opener would make.
: SOCKET-CHECK ( n n ^u8 -- n ) {: state:n kind:n at :}
   at SOCKADDR-BYTES PUBLIC-ADDRESS? 0= if
      1 state STATE-REJECTED! -1 exit
   then
   at LE:U32@ at 4 + LE:U32@ at 8 + LE:U32@ SOCKET-NEW ;
' SOCKET-CHECK OPEN-SOCKET-BODY !


\ libcurl calls OPEN-SOCKET on whichever task drives the handle.
: CHECK-SINK ( n -- n ) {: easy:n :}
   OPEN-SOCKET TASK:CALLER-CONTEXT FFI-CB:ENTRY {: entry:n :}
   easy OPT-OPEN-SOCKET entry SETOPT-NUM dup CURLE-OK <> if exit then drop
   easy OPT-OPEN-SOCKET-DATA easy STATE-GET SETOPT-NUM ;


: HTTPS-ONLY ( n -- n ) {: easy:n :}
   easy OPT-PROTOCOLS PROTO-HTTPS SETOPT-NUM dup CURLE-OK <> if exit then drop
   easy OPT-REDIR-PROTO PROTO-HTTPS SETOPT-NUM ;

public

\ The file's header says what this guarantees. An empty proxy is libcurl's
\ way to take none, and a fresh connection is one whose address was checked.
: PUBLIC-ONLY! ( handle -- status ) {: subject:handle :}
   subject HANDLE-CELL {: easy:n :}
   easy HTTPS-ONLY
   [: easy OPT-FOLLOW 0 SETOPT-NUM ;] OK-THEN
   [: subject OPT-PROXY s" " SET-TEXT-RAW ;] OK-THEN
   [: easy OPT-FRESH-CONNECT 1 SETOPT-NUM ;] OK-THEN
   [: easy CHECK-SINK ;] OK-THEN CODE>STATUS ;


\ libcurl's static text for the code, never freed and valid for the process;
\ "Unknown error" for a code libcurl does not know. NOT-PUBLIC's is this file's.
: ERROR$ ( code -- str )
   CODE>N dup NOT-PUBLIC-RC = if drop s" Address not public" exit then
   EASY-STRERROR dup ZLEN >str ;


private

$400 constant FD-SETSIZE
$80 constant FD-SET-BYTES
100 constant IDLE-MS                      \ the turn to take when libcurl names none
1000 constant LONGEST-MS                  \ the longest turn to take at all
1 constant SHORTEST-MS                    \ and the shortest, so zero is not a spin
\ Bounds a stream's memory.
$100000 constant STREAM-HOLD-BYTES

0 constant CURLM-OK
1 constant MSG-DONE                       \ CURLMSG_DONE
42 constant CURLE-ABORTED                 \ CURLE_ABORTED_BY_CALLBACK
1 constant CURLPAUSE-RECV
0 constant CURLPAUSE-CONT
0 constant SEEK-SET

\ struct CURLMsg {int msg; CURL *easy_handle; union {void *whatever; CURLcode
\ result;} data;}, on AArch64 with its int padded.
$00 constant MSG.KIND
$08 constant MSG.EASY
$10 constant MSG.RESULT
$18 constant MSG-BYTES

\ Only the submitter moves FREE -> CLAIMING, and only with one
\ atomic-cas; every other move is made under the facility below.
0 constant STATE-FREE                     \ nobody owns this record
1 constant STATE-CLAIMING                 \ a submitter owns it and is filling it
2 constant STATE-CLAIMED                  \ filled; the loop has not added it yet
3 constant STATE-RUNNING                  \ the loop added its handle to the multi handle
4 constant STATE-CANCEL                   \ the owner asked for it to end early
5 constant STATE-ABANDONED                \ the owner ended; the loop frees it
6 constant STATE-DONE                     \ the result is stored and the owner woken
7 constant STATE-LEAVING                  \ the halted owner waits for the loop to let go
8 constant STATE-LEFT                     \ the loop let go; the woken owner frees it

0 constant KIND-RESPONSE                  \ which fetch-result AWAIT builds
1 constant KIND-TRUNCATED
2 constant KIND-FAILED

0 constant MODE-WHOLE
1 constant MODE-STREAM
2 constant MODE-CALLER                    \ PERFORM's record, outside the table

\ A whole body's window, the header's machine: the loop moves open -> full and
\ open -> closed in the callback and ready -> open, the owner full -> ready.
0 constant WINDOW-OPEN
1 constant WINDOW-FULL
2 constant WINDOW-READY
3 constant WINDOW-CLOSED
0 constant REQUEST-NONE
1 constant REQUEST-WAITING
2 constant REQUEST-CHUNK
3 constant REQUEST-RESPONSE
4 constant REQUEST-FAILED

BEGIN-STRUCTURE REC-BYTES
   CELL +FIELD R.STATE
   CELL +FIELD R.EASY
   CELL +FIELD R.CAP                      \ the limit, or the armed span's length
   CELL +FIELD R.STREAM
   CELL +FIELD R.HSTREAM
   CELL +FIELD R.ADDED                    \ the handle is in the multi handle
   CELL +FIELD R.KIND
   CELL +FIELD R.STATUS
   CELL +FIELD R.LEN                      \ a whole body's bytes appended
   CELL +FIELD R.CODE
   CELL +FIELD R.MODE
   CELL +FIELD R.REQUEST
   CELL +FIELD R.OFFSET
   CELL +FIELD R.BODY
   CELL +FIELD R.DELIVERED
   CELL +FIELD R.PAUSED                   \ the loop paused the handle's receive
   CELL +FIELD R.OWNER                    \ the TCB pointer
   CELL +FIELD R.TARGET                   \ the span NEXT-ARM armed
   CELL +FIELD R.VEC                      \ a whole body's vector
   CELL +FIELD R.WINDOW                   \ a WINDOW- state
   CELL +FIELD R.WANTED                   \ the room a full window waits for
   CELL +FIELD R.THROW                    \ what the callback's append threw
   CELL +FIELD R.PRIVATE                  \ the handle's state record
   \ open_memstream's buffer and length, for the body and for the header
   \ capture, because the loop is what closes the streams and the opening
   \ task's row is not where it can read.
   CELL +FIELD R.BUF
   CELL +FIELD R.BUF-LEN
   CELL +FIELD R.HBUF
   CELL +FIELD R.HLEN
END-STRUCTURE

\ One record per transfer, in cells the loop reads with atomic@ and atomic!.
\ The records live in a chain of chunks: a link cell, then the
\ records. The first chunk is static and each grown one holds as many records
\ as all before it plus RECS-FIRST, so REC passes at most log2 links. A chunk
\ never moves or goes back, so a record's index is stable for the loop and for
\ the owners that read a record without the facility.
$20 constant RECS-FIRST
CELL constant CHUNK-HEAD

\ BUFFER: and SCRATCH-BUFFER: allot zeroed storage on a cell-rounded address and
\ a grown chunk is a mapping, page-aligned, which is the alignment every row
\ below wants - the atomic record fields, and the fd_sets, the CURLMsg copy and
\ the out-parameter cells libcurl reads and writes as aligned C objects. A
\ program reads the first chunk as zero: no grown chunk, every record free.
CHUNK-HEAD RECS-FIRST REC-BYTES * + SCRATCH-BUFFER: CURL-RECS

\ The records the grown chunks hold, so zero is the first chunk alone. Grown
\ under the facility, after the chunk's link; read with atomic@ by REC-COUNT.
SCRATCH-VARIABLE REC-GROWN

FD-SET-BYTES BUFFER: SET-READ
FD-SET-BYTES BUFFER: SET-WRITE
FD-SET-BYTES BUFFER: SET-EXC
FD-SETSIZE BUFFER: SET-KEPT
$20 BUFFER: MULTI-STAGE
MSG-BYTES BUFFER: MSG-BUF

\ One ticket per descriptor libcurl wants, in slots a zero mask says are free.
\ A slot holds the descriptor itself, or -1 for none, so the row is plain cells.
\ Every descriptor comes from the fd_sets, so FD-SETSIZE slots hold them all.
FD-SETSIZE TYPED-BUFFER FD-FDS n
FD-SETSIZE TYPED-BUFFER FD-MASKS n
FD-SETSIZE TYPED-BUFFER FD-TICKETS AIO:ticket SCRATCH-ONLY

variable MULTI-CELL                       \ the CURLM* the loop drives
variable LOOP-LIVE                        \ atomic: a loop is running
variable STOP-FLAG                        \ atomic: the loop takes no new record and ends
variable LOCK-READY                       \ the facility has been initialized once
variable LOOP-THROW                       \ what ended the loop, reported by LOOP-STOP
variable LOOP-MRC                         \ the CURLMcode the loop's own body ended on
TYPED-VARIABLE WAKER AIO:waker             \ the wake pipe the loop is woken through
variable TIMER-MS                         \ the ms the pending timer holds, -1 for none

TASK:FACILITY CURL-LOCK
TASK:MIN-STACK TASK:TASK LOOP-TASK
AIO:GROUP LOOP-GROUP
TYPED-VARIABLE WAKE-TICKET AIO:ticket SCRATCH-ONLY
TYPED-VARIABLE TIMER-TICKET AIO:ticket SCRATCH-ONLY

\ The numbers LOOP-GROUP's own waits carry, outside the fd slots an fd's wait
\ carries.
-1 constant WAKE-WAIT
-2 constant TIMER-WAIT

: COUNT-CELL ( -- ^u8 )    MULTI-STAGE ;
: MAXFD-CELL ( -- ^u8 )    MULTI-STAGE $08 + ;
: TIMEOUT-CELL ( -- ^u8 )  MULTI-STAGE $10 + ;


\ A record chunk, which this module names by address as n: 0 ends the chain.
CAST: CURL-N>PTR ( n -- ^n )

CAST: OWNER-SLOT ( ^n -- ^^n )
CAST: TARGET-SLOT ( ^n -- ^^u8 )
CAST: VEC-SLOT ( ^n -- ^^VEC:vector<u8> )

: CHUNK-FIRST ( -- n )
   CURL-RECS CELL-VIEW FFI:>CELL ;

: CHUNK-NEXT ( n -- n )
   CURL-N>PTR atomic@ ;

: CHUNK-REC ( n n -- ^n ) {: c:n k:n :}
   c CHUNK-HEAD + k REC-BYTES * + CURL-N>PTR ;

: CHUNK-LEN ( n -- NUM:alloc-byte-len )
   REC-BYTES * CHUNK-HEAD + MEM:BYTES-ALLOC-LEN ;

: CHUNK-LAST ( -- n )
   CHUNK-FIRST begin dup CHUNK-NEXT dup 0<> while nip repeat drop ;

: REC-COUNT ( -- n ) REC-GROWN atomic@ RECS-FIRST + ;


: REC-CHECK ( n -- n ) {: idx:n :}
   idx 0 < idx REC-COUNT >= or if E-OPERAND throw then
   idx ;


\ The walk carries the chunk, the index left and the chunk's record count.
: REC ( n -- ^n ) REC-CHECK
   CHUNK-FIRST swap RECS-FIRST
   begin 2dup >= while
      swap over - swap 2 *
      rot CHUNK-NEXT -rot
   repeat
   drop CHUNK-REC ;


: REC-BUF-CELL ( n -- ^u8 )  REC R.BUF BYTE-VIEW ;
: REC-LEN-CELL ( n -- ^u8 )  REC R.BUF-LEN BYTE-VIEW ;
: REC-HBUF-CELL ( n -- ^u8 ) REC R.HBUF BYTE-VIEW ;
: REC-HLEN-CELL ( n -- ^u8 ) REC R.HLEN BYTE-VIEW ;


: REC-STATE@ ( n -- n )     REC R.STATE atomic@ ;
: REC-EASY@ ( n -- n )      REC R.EASY @ ;
: REC-CAP@ ( n -- n )       REC R.CAP @ ;
: REC-STREAM@ ( n -- n )    REC R.STREAM @ ;
: REC-HSTREAM@ ( n -- n )   REC R.HSTREAM @ ;
: REC-MODE@ ( n -- n )      REC R.MODE @ ;
: REC-TARGET@ ( n -- ^u8 ) REC R.TARGET TARGET-SLOT @ ;
: REC-OWNER@ ( n -- ^n ) REC R.OWNER OWNER-SLOT @ ;


: REC-TARGET! ( ^u8 n -- ) {: target idx:n :}
   target idx REC R.TARGET TARGET-SLOT ! ;


: REC-STATE! ( n n -- ) {: state:n idx:n :}
   state idx REC R.STATE atomic! ;


: WINDOW@ ( ^n -- n ) R.WINDOW atomic@ ;

: WINDOW! ( n ^n -- ) {: w:n r:^ :}
   w r R.WINDOW atomic! ;

: CLOSED? ( ^n -- bool ) WINDOW@ WINDOW-CLOSED = ;

: VEC@ ( ^n -- ^VEC:vector<u8> ) R.VEC VEC-SLOT @ ;

: ROOM ( ^VEC:vector<u8> -- n ) dup VEC:CAP swap VEC:COUNT - ;


\ An open window onto v that takes at most limit bytes.
: WINDOW-INIT ( ^n n ^VEC:vector<u8> -- ) {: r:^ limit:n v:^ :}
   v r R.VEC VEC-SLOT !
   limit r R.CAP !
   0 r R.LEN !
   0 r R.WANTED !
   0 r R.THROW !
   WINDOW-OPEN r WINDOW! ;


\ The loop's callback, under CURL-LOCK: only the owner moves a full window.
: WINDOW-WAIT ( ^n n -- n ) {: r:^ k:n :}
   k r R.WANTED !
   WINDOW-FULL r WINDOW!
   r R.OWNER OWNER-SLOT @ TASK:WAKE
   WRITE-PAUSE ;


\ An owner that left is never woken for room, and its vector never touched.
: GONE? ( ^n -- bool )
   R.STATE atomic@ dup STATE-ABANDONED = swap STATE-LEAVING = or ;


\ The loop's record waits for room; PERFORM's grows the vector itself.
: WAITS? ( ^n n -- bool ) {: r:^ k:n :}
   r R.MODE @ MODE-CALLER <>  k r VEC@ ROOM >  and ;


\ What libcurl hears back for the bytes of src: all of them, fewer when the
\ limit cuts them, which ends the transfer, or a pause until the block has
\ room.
: PIECE-PUT ( str ^n -- n ) {: src:str r:^ :}
   r GONE? if 0 exit then
   r WINDOW@ {: w:n :}
   w WINDOW-CLOSED = if 0 exit then
   w WINDOW-OPEN <> if WRITE-PAUSE exit then
   r R.CAP @ r R.LEN @ - src STR:LEN min {: k:n :}
   r k WAITS? if r k WINDOW-WAIT exit then
   src STR:DATA k >str r VEC@ VEC:APPEND
   r R.LEN @ k + r R.LEN !
   k src STR:LEN < if WINDOW-CLOSED r WINDOW! then
   k ;


\ size_t write(char *, size_t, size_t, void *record). A throw answers 0, which
\ ends the transfer, and waits in the record for the owner to rethrow.
CALLBACK: PIECE-WRITE ( ^u8 n n n -- n ) 0 FALLBACK ;CALLBACK

: PIECE-BODY ( ^u8 n n n -- n ) {: src:^ size:n count:n data:n :}
   data CURL-N>PTR {: r:^ :}
   [: src size count * >str r PIECE-PUT ;] catch {: code:n :}
   code 0= if exit then
   drop code r R.THROW !
   0 ;
' PIECE-BODY PIECE-WRITE-BODY !


\ libcurl calls PIECE-WRITE on whichever task drives the handle.
: BODY-SINK ( n ^n -- n ) {: easy:n r:^ :}
   PIECE-WRITE TASK:CALLER-CONTEXT FFI-CB:ENTRY {: entry:n :}
   easy OPT-WRITE-FUNCTION entry SETOPT-NUM dup CURLE-OK <> if exit then drop
   easy OPT-WRITE-DATA r FFI:>CELL SETOPT-NUM ;


\ libcurl 8.18 leaves a handle whose transfer ended while paused blocked, and
\ this limit's default unblocks it; releases after 8.18 fix it.
: TRANSFER-SINK ( n n -- n ) {: easy:n headers:n :}
   easy OPT-MAX-RECV 0 SETOPT-NUM dup CURLE-OK <> if exit then drop
   easy OPT-HEADER-DATA headers SETOPT-NUM ;


: TRANSFER ( n ^n n -- n ) {: easy:n r:^ headers:n :}
   easy r BODY-SINK dup CURLE-OK <> if exit then drop
   easy headers TRANSFER-SINK dup CURLE-OK <> if exit then drop
   easy EASY-PERFORM ;


\ A fresh mapping is zero: every record free. The chunk is linked once it is
\ whole, and REC-GROWN grows after the link, so a reader that sees the count
\ finds the chunk.
: REC-GROW ( -- )
   REC-COUNT RECS-FIRST + {: len:n :}
   len CHUNK-LEN MEM:ALLOC-BYTES drop FFI:>CELL {: c:n :}
   c CHUNK-LAST CURL-N>PTR atomic!
   REC-GROWN @ len + REC-GROWN atomic! ;


\ The first free record of the chunk at c, whose records start at index base,
\ claimed, or -1. CLAIMING is a state the loop passes over, so a record is
\ never added to the multi handle before the submitter has finished filling it.
: CHUNK-CLAIM ( n n n -- n ) {: c:n base:n len:n :}
   len 0 ?do
      STATE-FREE STATE-CLAIMING c i CHUNK-REC R.STATE atomic-cas STATE-FREE = if
         base i + unloop exit
      then
   loop
   -1 ;


\ The walk carries the chunk, its first index and its record count.
: FREE-CLAIM ( -- n )
   CHUNK-FIRST 0 RECS-FIRST
   begin
      >r 2dup r@ CHUNK-CLAIM r> swap
      dup 0 >= if nip nip nip exit then drop
      >r r@ + r> 2 *
      rot CHUNK-NEXT dup 0= if drop 2drop -1 exit then -rot
   again ;


\ Every claim runs under CURL-LOCK, which is what lets REC-GROW append without
\ a race. Answers a code and the index: 0 and the record, or the code the
\ growth threw and -1, which the claim answers because it holds the facility.
: REC-CLAIM ( -- n n )
   FREE-CLAIM dup 0 < if
      drop [: REC-GROW ;] catch dup 0<> if -1 exit then drop
      FREE-CLAIM
   then
   0 swap ;


\ A record is free again only after its handle is cleared, so a scan can never
\ match a record whose transfer is over.
: REC-RELEASE ( n -- ) {: idx:n :}
   0 idx REC R.EASY !
   0 idx REC R.STREAM !
   0 idx REC R.HSTREAM !
   0 idx REC R.BODY !
   MODE-WHOLE idx REC R.MODE !
   REQUEST-NONE idx REC R.REQUEST atomic!
   0 idx REC R.ADDED !
   STATE-FREE idx REC-STATE! ;


\ An owner that left never collects the response, even if FINISH already
\ closed both streams and published it before the halt reached AWAIT. Runs
\ under CURL-LOCK once the handle is out of the multi handle. An owner waiting
\ in ABANDON, halted or in CLEANUP, is woken to free the record itself; the lock
\ it takes to do so keeps it alive until this wake has landed.
: LEAVE-DONE ( n -- ) {: idx:n :}
   idx REC-EASY@ STATE-GET STATE-CLEAR-RESPONSE
   idx REC R.BODY @ idx REC R.LEN @ BYTES-RELEASE
   0 idx REC R.BODY !
   idx REC-STATE@ STATE-LEAVING = if
      STATE-LEFT idx REC-STATE!
      idx REC-OWNER@ TASK:WAKE
      exit
   then
   idx REC-RELEASE ;


: LEAVING? ( n -- bool ) REC GONE? ;


: TABLE-CLEAR ( -- )
   REC-COUNT 0 ?do i REC-RELEASE loop ;


\ A handle is in at most one record at a time - START rejects a second one - so
\ the first match is the only match. This is how a task finds its own transfer:
\ asking libcurl about a handle the loop may be driving is exactly what it must
\ not do.
: REC-FIND ( n -- n ) {: easy:n :}
   REC-COUNT 0 ?do
      i REC-STATE@ STATE-FREE <> if
         i REC-EASY@ easy = if i unloop exit then
      then
   loop
   -1 ;


: ANY-BUSY? ( -- bool )
   REC-COUNT 0 ?do
      i REC-STATE@ STATE-FREE <> if true unloop exit then
   loop
   false ;


: REC-FILL ( n n n -- ) {: idx:n easy:n mode:n :}
   easy idx REC R.EASY !
   0 idx REC R.CAP !
   0 idx REC R.STREAM !
   0 idx REC R.HSTREAM !
   0 idx REC R.ADDED !
   TASK:SELF idx REC R.OWNER OWNER-SLOT !
   KIND-FAILED idx REC R.KIND !
   0 idx REC R.STATUS !
   0 idx REC R.LEN !
   CURLE-ABORTED idx REC R.CODE !
   mode idx REC R.MODE !
   REQUEST-NONE idx REC R.REQUEST atomic!
   0 idx REC R.OFFSET !
   0 idx REC R.BODY !
   0 idx REC R.DELIVERED !
   0 idx REC R.PAUSED ! ;


: REC-STREAM-TAKE ( n -- n n n ) {: idx:n :}
   idx REC-STREAM@ idx REC-BUF-CELL idx REC-LEN-CELL STREAM-TAKE ;

: REC-HEADER-TAKE ( n -- n n n ) {: idx:n :}
   idx REC-HSTREAM@ idx REC-HBUF-CELL idx REC-HLEN-CELL STREAM-TAKE ;


\ The header capture is closed and the handle forgets both streams, so it keeps
\ no pointer to a closed one. The capture is the caller's to free.
: CAPTURE-CLOSE ( n -- n n n ) {: idx:n :}  \ ( idx -- headers headeru rc )
   idx REC-HSTREAM@ 0= if
      0 0 CURLE-OK
   else idx REC-HEADER-TAKE then
   {: headers:n headeru:n headrc:n :}
   idx REC-EASY@ DATA-CLEAR {: clear-rc:n :}
   0 idx REC R.STREAM !
   0 idx REC R.HSTREAM !
   headers headeru headrc clear-rc FIRST-ERROR ;


\ A whole body's vector keeps what it was given; a streamed body is the loop's
\ own buffer and is freed.
: BODY-DROP ( n -- n ) {: idx:n :}
   idx REC-STREAM@ 0= if CURLE-OK exit then
   idx REC-STREAM-TAKE {: body:n bodyu:n bodyrc:n :}
   body bodyu BYTES-RELEASE
   bodyrc ;


: STREAM-DROP ( n -- n ) {: idx:n :}
   idx BODY-DROP {: bodyrc:n :}
   idx CAPTURE-CLOSE {: headers:n headeru:n headrc:n :}
   headers headeru BYTES-RELEASE
   bodyrc headrc FIRST-ERROR ;


: FAILED-STORE ( n n -- ) {: idx:n rc:n :}
   KIND-FAILED idx REC R.KIND !
   rc idx REC R.CODE ! ;


\ FETCH-RESULT's decision, stored as fields because the value belongs to the
\ task that waits.
: RESULT-STORE ( n n bool -- ) {: idx:n status:n full:bool :}
   status idx REC R.STATUS !
   full if KIND-TRUNCATED else KIND-RESPONSE then idx REC R.KIND ! ;


\ The state store is the barrier: every field above is written before it, and
\ AWAIT reads them after its wait.
: SETTLE ( n -- ) {: idx:n :}
   STATE-DONE idx REC-STATE!
   idx REC-MODE@ MODE-WHOLE = if idx REC-OWNER@ TASK:WAKE then ;


\ Failure paths that drop an active stream have no later loop turn to deliver
\ buffered bytes. Answer a read NEXT-ARM left waiting before waking its owner.
: SETTLE-FAILED ( n -- ) {: idx:n :}
   idx REC-MODE@ MODE-STREAM = if
      idx REC R.REQUEST atomic@ REQUEST-WAITING = if
         REQUEST-FAILED idx REC R.REQUEST atomic!
         idx SETTLE
         idx REC-OWNER@ TASK:WAKE
         exit
      then
   then
   idx SETTLE ;


: ADD-ONE ( n -- n ) {: idx:n :}
   MULTI-CELL atomic@ idx REC-EASY@ MULTI-ADD dup CURLM-OK <> if exit then drop
   1 idx REC R.ADDED !
   STATE-RUNNING idx REC-STATE!
   CURLM-OK ;


: REMOVE-ONE ( n -- n ) {: idx:n :}
   idx REC R.PRIVATE @ ENDED-NOW
   idx REC R.ADDED @ 0= if CURLM-OK exit then
   MULTI-CELL atomic@ idx REC-EASY@ MULTI-REMOVE dup CURLM-OK <> if exit then drop
   0 idx REC R.ADDED !
   CURLM-OK ;


: HEADER-STATUS? ( str n -- bool ) {: source:str at:n :}
   at 5 + source STR:LEN > if false exit then
   source STR:DATA at + 5 >str s" HTTP/" STR:= ;


: HEADER-LF ( str n -- n ) {: source:str at:n :}
   at begin dup source STR:LEN < while
      source STR:DATA over + c@ $0A = if exit then
      1+
   repeat drop -1 ;


: HEADER-BLANK? ( ^u8 n -- bool ) {: source at:n :}
   source at + c@ dup $0D = swap $0A = or ;


: HEADER-CANDIDATE ( n -- ) {: at:n :}
   at LEN-CELL LE:U64!
   0 HBUF-CELL LE:U64!
   1 HLEN-CELL LE:U64! ;


\ Task-local scratch. True when the last status line's block reaches a line led
\ by CR or LF, as libcurl ends one; LEN-CELL holds its start, HBUF-CELL its end.
: FINAL-BLOCK? ( str -- bool ) {: source:str :}
   0 BUF-CELL LE:U64!
   0 LEN-CELL LE:U64!
   0 HBUF-CELL LE:U64!
   0 HLEN-CELL LE:U64!
   begin BUF-CELL LE:U64@ source STR:LEN < while
      BUF-CELL LE:U64@ {: at:n :}
      source at HEADER-LF dup 0 < if
         source at HEADER-STATUS? if at HEADER-CANDIDATE then
         drop source STR:LEN BUF-CELL LE:U64!
      else
         {: lf:n :}
         source STR:DATA lf >str at HEADER-STATUS?
         if at HEADER-CANDIDATE then
         HLEN-CELL LE:U64@ 0 <> HBUF-CELL LE:U64@ 0= and if
            source STR:DATA at HEADER-BLANK? if lf 1+ HBUF-CELL LE:U64! then
         then
         lf 1+ BUF-CELL LE:U64!
      then
   repeat
   HBUF-CELL LE:U64@ 0<> ;


\ Only a capture FINAL-BLOCK? accepts is published, so a peer's bytes never
\ reach this E-RESULT.
: FINAL-BLOCK ( str -- n n )
   FINAL-BLOCK? 0= if E-RESULT throw then
   LEN-CELL LE:U64@ HBUF-CELL LE:U64@ ;


\ libcurl answers CURLE_OK for a peer that closes inside the header block
\ (curl 8.23), which was cut as surely as a short body.
: CAPTURE-RC ( n n -- n ) {: headers:n headeru:n :}
   headers >BYTES headeru >str FINAL-BLOCK?
   if CURLE-OK else CURLE-PARTIAL-FILE then ;


\ A finished streamed transfer keeps its body for the reads NEXT-ARM arms. An
\ owner that left gets no result: LEAVE-DONE wakes only an owner still waiting
\ in ABANDON, which keeps this loop from waking a TCB the join released.
: STREAM-FINISH ( n n -- n ) {: idx:n rc:n :}
   idx REC-STREAM-TAKE {: source:n u:n bodyrc:n :}
   idx CAPTURE-CLOSE {: headers:n headeru:n headrc:n :}
   idx LEAVING? if
      source u BYTES-RELEASE headers headeru BYTES-RELEASE
      idx LEAVE-DONE CURLM-OK exit
   then
   rc bodyrc FIRST-ERROR headrc FIRST-ERROR
   headers headeru CAPTURE-RC FIRST-ERROR {: outcome:n :}
   source idx REC R.BODY !
   u idx REC R.LEN !
   idx REC-EASY@ STATUS-TRY {: status:n valid:bool :}
   status idx REC R.STATUS !
   outcome CURLE-OK <> if
      \ Before a body byte, the last block may be a 1xx or a followed 3xx.
      u 0 > headers >BYTES headeru >str FINAL-BLOCK? and if
         idx REC-EASY@ headers headeru VALID-EARLY STATE-PUBLISH
      else headers headeru BYTES-RELEASE then
      idx outcome FAILED-STORE
   else
      valid 0= if headers headeru BYTES-RELEASE E-RESULT throw then
      KIND-RESPONSE idx REC R.KIND !
      idx REC-EASY@ headers headeru VALID-WHOLE STATE-PUBLISH
   then
   idx SETTLE
   CURLM-OK ;


\ The callback already appended the body to the owner's vector, as PERFORM's.
: WHOLE-FINISH ( n n -- n ) {: idx:n rc:n :}
   idx CAPTURE-CLOSE {: headers:n headeru:n headrc:n :}
   idx LEAVING? if
      headers headeru BYTES-RELEASE idx LEAVE-DONE CURLM-OK exit
   then
   idx REC CLOSED? {: rejected:bool :}
   rc rejected BODY-RC headrc FIRST-ERROR
   headers headeru CAPTURE-RC FIRST-ERROR {: outcome:n :}
   outcome CURLE-OK <> if
      headers headeru BYTES-RELEASE
      idx outcome FAILED-STORE
      idx SETTLE
      CURLM-OK exit
   then
   idx REC-EASY@ STATUS-TRY {: status:n valid:bool :}
   valid 0= if headers headeru BYTES-RELEASE E-RESULT throw then
   idx status rejected RESULT-STORE
   idx REC-EASY@ headers headeru VALID-WHOLE STATE-PUBLISH
   idx SETTLE
   CURLM-OK ;


: FINISH ( n n -- n ) {: idx:n rc:n :}
   idx REMOVE-ONE dup CURLM-OK <> if exit then drop
   idx REC-MODE@ MODE-STREAM = if idx rc STREAM-FINISH exit then
   idx rc WHOLE-FINISH ;


: FAIL-RUN ( n n -- n ) {: idx:n rc:n :}
   idx REMOVE-ONE dup CURLM-OK <> if exit then drop
   idx STREAM-DROP drop
   idx rc FAILED-STORE
   idx SETTLE-FAILED
   CURLM-OK ;


\ libcurl ends the final block before the first body byte, so the first chunk
\ publishes this copy; STREAM-FINISH publishes the capture, still open, over it.
: HEADERS-PUBLISH ( n -- n ) {: idx:n :}
   idx REC R.PRIVATE @ STATE-VALID@ 0<> if CURLE-OK exit then
   idx REC-HSTREAM@ STREAM-FLUSH 0<> if CURLE-WRITE-ERROR exit then
   idx REC-HLEN-CELL LE:U64@ {: u:n :}
   u 1 max 1 NEW-STATE {: copy:n :}
   copy 0= if CURLE-OUT-OF-MEMORY exit then
   u 0 > if copy >BYTES idx REC-HBUF-CELL LE:U64@ u COPY-OUT drop then
   idx REC-EASY@ copy u VALID-EARLY STATE-PUBLISH
   CURLE-OK ;


\ The loop alone calls fflush; past the claim, readers hold CURL-LOCK, as the
\ copy does until REQUEST-CHUNK; then the loop leaves the span until NEXT-ARM.
: STREAM-DELIVER ( n -- n ) {: idx:n :}
   idx REC-MODE@ MODE-STREAM <> if CURLM-OK exit then
   idx REC R.REQUEST atomic@ REQUEST-WAITING <> if CURLM-OK exit then
   idx REC-STATE@ STATE-DONE = if
      idx REC R.BODY @ idx REC R.LEN @ CURLM-OK
   else
      idx REC-STREAM@ STREAM-FLUSH 0= if
         idx REC-BUF-CELL LE:U64@ idx REC-LEN-CELL LE:U64@ CURLM-OK
      else 0 0 CURLE-WRITE-ERROR then
   then
   {: source:n u:n frc:n :}
   frc CURLE-OK <> if idx frc FAIL-RUN exit then
   u idx REC R.OFFSET @ > if
      idx REC-STATE@ STATE-DONE <> if
         idx HEADERS-PUBLISH {: hrc:n :}
         hrc CURLE-OK <> if idx hrc FAIL-RUN exit then
      then
      idx REC-CAP@ u idx REC R.OFFSET @ - min {: count:n :}
      idx REC-STATE@ STATE-DONE = if
         idx REC R.STATUS @
      else
         idx REC-EASY@ STATUS-TRY 0= if drop E-RESULT throw then
      then
      idx REC R.STATUS !
      idx REC-TARGET@ source idx REC R.OFFSET @ + count BODY-COPY
      idx REC R.OFFSET @ count + idx REC R.OFFSET !
      count idx REC R.DELIVERED !
      REQUEST-CHUNK idx REC R.REQUEST atomic!
      idx REC-OWNER@ TASK:WAKE
      CURLM-OK exit
   then
   idx REC-STATE@ STATE-DONE = if
      idx REC R.KIND @ KIND-FAILED = if REQUEST-FAILED
      else REQUEST-RESPONSE then
      idx REC R.REQUEST atomic!
      idx REC-OWNER@ TASK:WAKE
   then
   CURLM-OK ;


\ A rewind first wipes what reads NEXT-ARM armed copied, before the resume, so
\ what libcurl held lands at start.
: PACE-STEP ( n -- n ) {: idx:n :}
   idx REC-STREAM@ STREAM-FLUSH 0<> if CURLE-WRITE-ERROR exit then
   idx REC-LEN-CELL LE:U64@ {: held:n :}
   held idx REC R.OFFSET @ > if
      held STREAM-HOLD-BYTES < if CURLE-OK exit then
      idx REC R.PAUSED @ 0<> if CURLE-OK exit then
      idx REC-EASY@ CURLPAUSE-RECV EASY-PAUSE dup CURLE-OK <> if exit then
      1 idx REC R.PAUSED ! exit
   then
   idx REC-BUF-CELL LE:U64@ idx REC R.OFFSET @ BYTES-WIPE
   idx REC-STREAM@ 0 SEEK-SET STREAM-SEEK 0<> if CURLE-WRITE-ERROR exit then
   0 idx REC R.OFFSET !
   idx REC R.PAUSED @ 0= if CURLE-OK exit then
   0 idx REC R.PAUSED !
   idx REC-EASY@ CURLPAUSE-CONT EASY-PAUSE ;


: STREAM-PACE ( n -- n ) {: idx:n :}
   idx REC-MODE@ MODE-STREAM <> if CURLM-OK exit then
   idx REC-STATE@ STATE-RUNNING <> if CURLM-OK exit then
   idx PACE-STEP {: rc:n :}
   rc CURLE-OK = if CURLM-OK exit then
   idx rc FAIL-RUN ;


\ The loop's side of a ready window: open again, then the resume, inside which
\ libcurl may hand the kept piece straight back.
: WINDOW-RESUME ( n -- n ) {: idx:n :}
   idx REC-MODE@ MODE-WHOLE <> if CURLM-OK exit then
   idx REC-STATE@ STATE-RUNNING <> if CURLM-OK exit then
   idx REC WINDOW@ WINDOW-READY <> if CURLM-OK exit then
   WINDOW-OPEN idx REC WINDOW!
   idx REC-EASY@ CURLPAUSE-CONT EASY-PAUSE {: rc:n :}
   rc CURLE-OK = if CURLM-OK exit then
   idx rc FINISH ;


: CANCEL-RUN ( n -- n ) {: idx:n :}
   idx CURLE-ABORTED FAIL-RUN ;


: LEAVE-RUN ( n -- n ) {: idx:n :}
   idx REMOVE-ONE dup CURLM-OK <> if exit then drop
   idx STREAM-DROP drop
   idx LEAVE-DONE
   CURLM-OK ;


: SERVICE-ONE ( n -- n ) {: idx:n :}
   idx REC-STATE@ {: st:n :}
   st STATE-FREE = st STATE-CLAIMING = or st STATE-LEFT = or if CURLM-OK exit then
   st STATE-CLAIMED = if idx ADD-ONE exit then
   st STATE-CANCEL = if idx CANCEL-RUN exit then
   idx LEAVING? if idx LEAVE-RUN exit then
   idx WINDOW-RESUME dup CURLM-OK <> if exit then drop
   idx STREAM-DELIVER dup CURLM-OK <> if exit then drop
   idx STREAM-PACE ;


: SERVICE-RECORDS ( -- n )
   REC-COUNT 0 ?do
      i SERVICE-ONE dup CURLM-OK <> if unloop exit then drop
   loop
   CURLM-OK ;


\ CURLMsg is libcurl's memory, so the struct is copied into this loop's own
\ bytes and read from the copy.
: MSG-TAKE ( n -- n ) {: msg:n :}
   MSG-BUF msg MSG-BYTES COPY-OUT drop
   MSG-BUF MSG.KIND + LE:U32@ MSG-DONE <> if CURLM-OK exit then
   MSG-BUF MSG.EASY + LE:U64@ {: easy:n :}
   MSG-BUF MSG.RESULT + LE:U32@ {: rc:n :}
   easy REC-FIND dup 0 < if drop CURLM-OK exit then
   rc easy ERRNO-SETTLE
   dup REC R.PRIVATE @ rc REJECTED-RC FINISH ;


: REAP ( -- n )
   begin
      MULTI-CELL atomic@ COUNT-CELL MULTI-INFO-READ dup 0= if drop CURLM-OK exit then
      MSG-TAKE dup CURLM-OK <> if exit then drop
   again ;


: TRANSFERS-RUN ( -- n )
   MULTI-CELL atomic@ COUNT-CELL MULTI-PERFORM dup CURLM-OK <> if exit then drop
   REAP dup CURLM-OK <> if exit then drop
   SERVICE-RECORDS ;


\ A throw out of either locked body still holds CURL-LOCK: LOOP-BODY's FAIL-ALL,
\ whose GET is idempotent for the loop task, releases it.
: LOCKED-SERVICE ( -- n )
   CURL-LOCK TASK:GET
   SERVICE-RECORDS
   CURL-LOCK TASK:RELEASE ;


: LOCKED-TRANSFERS ( -- n )
   CURL-LOCK TASK:GET
   TRANSFERS-RUN
   CURL-LOCK TASK:RELEASE ;


\ An fd_set is a bitmap of FD_SETSIZE bits, bit i in byte i/8, which is the same
\ byte whatever the word size the C library reads it in. An fd at or above
\ FD_SETSIZE cannot appear in one at all, so the sets bound this loop at 1024
\ descriptors and that ceiling is libcurl's own.

: SET-CLEAR ( ^u8 -- ) {: target :}
   FD-SET-BYTES 0 do 0 target i + c! loop ;


: SET-BIT? ( ^u8 n -- bool ) {: target fd:n :}
   fd 0 < fd FD-SETSIZE >= or if false exit then
   target fd 8 / + c@ 1 fd 7 and lshift and 0 <> ;


: KEPT-CLEAR ( n -- ) {: maxfd:n :}
   maxfd 1 + 0 ?do 0 SET-KEPT i + c! loop ;


: KEPT! ( n -- ) {: fd:n :}
   1 SET-KEPT fd + c! ;


: KEPT? ( n -- bool ) {: fd:n :}
   SET-KEPT fd + c@ 0 <> ;


\ An exception is neither readable nor writable to the kernel this loop polls
\ with, so it is asked for as both.
: WANT-MASK ( n -- n ) {: fd:n :}
   SET-EXC fd SET-BIT? if AIO:READABLE AIO:WRITABLE or exit then
   0
   SET-READ fd SET-BIT? if AIO:READABLE or then
   SET-WRITE fd SET-BIT? if AIO:WRITABLE or then ;


: FD-FD@ ( n -- n ) FD-FDS @ ;


: FD-FD! ( n n -- ) {: fd:n slot:n :}
   fd slot FD-FDS ! ;


: FD-MASK@ ( n -- n ) FD-MASKS @ ;


: FD-MASK! ( n n -- ) {: mask:n slot:n :}
   mask slot FD-MASKS ! ;


: FD-TABLE-CLEAR ( -- )
   FD-SETSIZE 0 ?do 0 i FD-MASK! -1 i FD-FD! loop ;


\ An fd FD-REVIEW arms holds no slot, and every fd that does is another one
\ below FD-SETSIZE, so a slot is always free.
: FD-FREE-SLOT ( -- n )
   0 begin dup FD-MASK@ 0<> while 1+ repeat ;


: FD-RELEASE ( n -- ) {: slot:n :}
   0 slot FD-MASK!
   -1 slot FD-FD! ;


: OUTCOME-DROP ( AIO:outcome -- )
   MATCH AIO:outcome
      ready OF drop ENDOF
      timed-out OF ENDOF
      cancelled OF ENDOF
      rejected OF drop ENDOF
   ;MATCH ;


\ A wait the loop no longer wants leaves the group and is awaited here, so it
\ never comes back with a number reused since.
: UNWAIT ( AIO:ticket -- ) {: t:AIO:ticket :}
   t LOOP-GROUP AIO:GROUP-
   t AIO:CANCEL
   t AIO:AWAIT OUTCOME-DROP ;


: FD-DROP ( n -- ) {: slot:n :}
   slot FD-TICKETS @ UNWAIT
   slot FD-RELEASE ;


: FD-ARM ( n n -- ) {: fd:n mask:n :}
   FD-FREE-SLOT {: slot:n :}
   fd >FD mask -1 >MS AIO:POLL {: t:AIO:ticket :}
   t slot LOOP-GROUP AIO:GROUP+
   t slot FD-TICKETS !
   fd slot FD-FD!
   mask slot FD-MASK! ;


\ max_fd is the one foreign int read signed: curl_multi_fdset reports an empty
\ set as -1.
: SETS-READ ( -- n n )                    \ ( -- CURLMcode max-fd )
   SET-READ SET-CLEAR
   SET-WRITE SET-CLEAR
   SET-EXC SET-CLEAR
   MAXFD-CELL CELL-CLEAR
   MULTI-CELL atomic@ SET-READ SET-WRITE SET-EXC MAXFD-CELL MULTI-FDSET
   dup CURLM-OK <> if -1 exit then drop
   CURLM-OK MAXFD-CELL LE:S32@ ;


: SLOT-REVIEW ( n -- ) {: slot:n :}
   slot FD-MASK@ dup 0= if drop exit then {: mask:n :}
   slot FD-FD@ {: fd:n :}
   fd WANT-MASK mask <> if slot FD-DROP exit then
   fd KEPT! ;


: FD-REVIEW ( n -- ) {: fd:n :}
   fd KEPT? if exit then
   fd WANT-MASK dup 0= if drop exit then
   fd swap FD-ARM ;


: SETS-REBUILD ( -- n )
   SETS-READ {: mrc:n maxfd:n :}
   mrc CURLM-OK <> if mrc exit then
   maxfd KEPT-CLEAR
   FD-SETSIZE 0 ?do i SLOT-REVIEW loop
   maxfd 1 + 0 ?do i FD-REVIEW loop
   CURLM-OK ;


: WANT-MS ( -- n n )                      \ ( -- CURLMcode ms )
   TIMEOUT-CELL CELL-CLEAR
   MULTI-CELL atomic@ TIMEOUT-CELL MULTI-TIMEOUT dup CURLM-OK <> if IDLE-MS exit then
   drop
   TIMEOUT-CELL LE:U64@ {: ms:n :}
   ms 0 < if CURLM-OK IDLE-MS exit then
   CURLM-OK ms SHORTEST-MS max LONGEST-MS min ;


: TIMER-ARM ( n -- ) {: ms:n :}
   ms >MS AIO:TIMEOUT {: t:AIO:ticket :}
   t TIMER-WAIT LOOP-GROUP AIO:GROUP+
   t TIMER-TICKET !
   ms TIMER-MS ! ;


\ One timer ticket at a time. A shorter answer than the pending one replaces it;
\ a longer one waits, because the pending timer fires first and asks again.
: TIMER-REVIEW ( -- n )
   WANT-MS {: mrc:n ms:n :}
   mrc CURLM-OK <> if mrc exit then
   TIMER-MS @ 0 < if ms TIMER-ARM CURLM-OK exit then
   ms TIMER-MS @ >= if CURLM-OK exit then
   TIMER-TICKET @ UNWAIT
   -1 TIMER-MS !
   ms TIMER-ARM
   CURLM-OK ;


: WAKE-ARM ( -- )
   WAKER AIO:WAKER-POLL {: t:AIO:ticket :}
   t WAKE-WAIT LOOP-GROUP AIO:GROUP+
   t WAKE-TICKET ! ;


: TURN-ANSWER ( n -- n ) {: wait:n :}
   wait WAKE-WAIT = if WAKER AIO:WOKE WAKE-ARM LOCKED-SERVICE exit then
   wait TIMER-WAIT = if -1 TIMER-MS ! CURLM-OK exit then
   wait FD-RELEASE CURLM-OK ;


: TURN ( -- n )
   LOOP-GROUP AIO:AWAIT-ANY OUTCOME-DROP
   TURN-ANSWER dup CURLM-OK <> if exit then drop
   LOCKED-TRANSFERS dup CURLM-OK <> if exit then drop
   SETS-REBUILD dup CURLM-OK <> if exit then drop
   TIMER-REVIEW ;


: LOOP-RUN ( -- n )
   WAKE-ARM
   IDLE-MS TIMER-ARM
   LOCKED-TRANSFERS dup CURLM-OK <> if exit then drop
   SETS-REBUILD dup CURLM-OK <> if exit then drop
   begin
      STOP-FLAG atomic@ 0 <> if CURLM-OK exit then
      TURN dup CURLM-OK <> if exit then drop
   again ;


: FAIL-ONE ( n -- ) {: idx:n :}
   idx REC-STATE@ {: st:n :}
   st STATE-FREE = st STATE-CLAIMING = or st STATE-LEFT = or if exit then
   st STATE-DONE = if
      idx REC-MODE@ MODE-WHOLE = if exit then
      idx REC R.BODY @ idx REC R.LEN @ BYTES-RELEASE
      0 idx REC R.BODY !
      idx REC R.OFFSET @ idx REC R.LEN !
      idx CURLE-ABORTED FAILED-STORE
      idx REC R.REQUEST atomic@ REQUEST-WAITING = if
         REQUEST-FAILED idx REC R.REQUEST atomic!
         idx REC-OWNER@ TASK:WAKE
      then
      exit
   then
   idx REMOVE-ONE drop
   idx STREAM-DROP drop
   idx LEAVING? if idx LEAVE-DONE exit then
   idx CURLE-ABORTED FAILED-STORE
   idx SETTLE-FAILED ;


: FAIL-ALL ( -- )
   CURL-LOCK TASK:GET
   1 STOP-FLAG atomic!
   REC-COUNT 0 ?do i FAIL-ONE loop
   CURL-LOCK TASK:RELEASE ;


: GROUP-DRAIN ( -- )
   FD-SETSIZE 0 ?do i FD-MASK@ 0 <> if i FD-DROP then loop
   WAKE-TICKET @ UNWAIT
   TIMER-MS @ 0 >= if TIMER-TICKET @ UNWAIT -1 TIMER-MS ! then ;


: LOOP-RUN-STORE ( -- )
   LOOP-RUN LOOP-MRC ! ;


\ However the loop ends - a multi call that failed, or a throw out of AIO - no
\ owner is left parked on a loop that is gone: every transfer in flight is ended
\ first and what ended the loop is the task's answer, which LOOP-STOP rethrows.
\ A loop that ended by a throw leaves its tickets to AIO's own per-task cleanup,
\ because the wait is what just failed.
: LOOP-BODY ( -- )
   CURLM-OK LOOP-MRC !
   [: LOOP-RUN-STORE ;] catch {: rc:n :}
   LOOP-MRC @ {: mrc:n :}
   rc 0 <> mrc CURLM-OK <> or if FAIL-ALL then
   rc 0 <> if rc throw then
   GROUP-DRAIN
   mrc CURLM-OK <> if E-RESULT throw then
   0 TASK:RETURN ;


\ The handle is written into the record before the facility is given back, so a
\ second START on it - from this task or another - already finds it in flight.
: CLAIM-BODY ( n -- n n ) {: easy:n :}    \ ( easy -- rc idx )
   easy REC-FIND 0 >= if E-STATE -1 exit then
   REC-CLAIM {: rc:n idx:n :}
   rc 0<> if rc -1 exit then
   easy idx REC R.EASY !
   0 idx ;


: START-CLAIM ( n -- n )
   CURL-LOCK TASK:GET
   CLAIM-BODY
   CURL-LOCK TASK:RELEASE
   {: rc:n idx:n :}
   rc 0 <> if rc throw then
   idx ;


\ The record of a transfer on easy whose owner has not left, or -1: an
\ ABANDONED, LEAVING or LEFT one is no task's, whatever task now has its TCB.
: LIVE-FIND ( n -- n )
   REC-FIND dup 0 < if exit then
   dup LEAVING? over REC-STATE@ STATE-LEFT = or if drop -1 then ;


: OWNED-INDEX ( n -- n ) {: easy:n :}
   CURL-LOCK TASK:GET
   easy LIVE-FIND
   CURL-LOCK TASK:RELEASE
   dup 0 < if drop E-STATE throw then
   {: idx:n :}
   idx REC-OWNER@ FFI:>CELL TASK:SELF-N <> if E-STATE throw then
   idx ;


: RESULT-BUILD ( n n n n -- fetch-result ) {: kind:n status:n u:n rc:n :}
   kind KIND-FAILED = if rc >CODE CURL-FETCH--RESULT:FAILED exit then
   kind KIND-TRUNCATED = if
      status >HTTP-STATUS u >LEN CURL-FETCH--RESULT:TRUNCATED exit
   then
   status >HTTP-STATUS u >LEN CURL-FETCH--RESULT:RESPONSE ;


: RESULT-TAKE ( n -- fetch-result ) {: idx:n :}
   CURL-LOCK TASK:GET
   idx REC R.KIND @ idx REC R.STATUS @ idx REC R.LEN @ idx REC R.CODE @
   idx REC R.THROW @ {: fault:n :}
   idx REC-RELEASE
   CURL-LOCK TASK:RELEASE
   fault 0<> if fault throw then
   RESULT-BUILD ;


\ An owner that leaves, halted or in CLEANUP, gives its record up and returns
\ only once the loop holds no part of it: the loop takes the handle out of the
\ multi handle, cleans it up and marks it LEFT before the vector or span is the
\ owner's to free or reuse. The wait is a TASK:WAIT loop, which parks normally
\ once the halt's hint is taken. A DONE record is already out of the multi handle with
\ nothing left to write, and is freed here without the loop, which after a
\ FAIL-ALL is no longer there to answer.
: ABANDON ( n -- ) {: idx:n :}
   CURL-LOCK TASK:GET
   idx REC-STATE@ STATE-DONE = if
      idx LEAVE-DONE
      CURL-LOCK TASK:RELEASE
      exit
   then
   STATE-LEAVING idx REC-STATE!
   CURL-LOCK TASK:RELEASE
   WAKER AIO:WAKE
   begin idx REC-STATE@ STATE-LEFT <> while TASK:WAIT repeat
   CURL-LOCK TASK:GET
   idx REC-RELEASE
   CURL-LOCK TASK:RELEASE ;

\ With a halt pending, gives the record up and serves the halt; PAUSE returns
\ only when termination is deferred, and the caller must not touch the record.
: HALT-LEFT? ( n -- bool ) {: idx:n :}
   TASK:HALT-PENDING? 0= if false exit then
   idx ABANDON
   TASK:PAUSE
   true ;


: OWNER-MARK ( ^n n -- bool ) {: owner:^ idx:n :}
   idx REC-STATE@ dup STATE-FREE = swap STATE-CLAIMING = or if false exit then
   idx REC-OWNER@ FFI:>CELL owner FFI:>CELL <> if false exit then
   STATE-ABANDONED idx REC-STATE!
   true ;

\ Every task exit precedes release of its TCB. Marking its records under the
\ loop's lock stops a later copy or wake, but this runs after the task's
\ cleanups, so it gives no vector or span back: each must outlive its record.
\ It wakes the loop before releasing the lock, so the loop cannot stop and
\ close the waker under that wake.
: OWNER-END ( -- )
   TASK:SELF {: owner:^ :}
   CURL-LOCK TASK:GET
   false REC-COUNT 0 ?do owner i OWNER-MARK or loop
   if WAKER AIO:WAKE then
   CURL-LOCK TASK:RELEASE ;


: CANCEL-MARK ( n -- ) {: idx:n :}
   idx REC-STATE@ {: st:n :}
   st STATE-CLAIMED = st STATE-RUNNING = or 0= if exit then
   STATE-CANCEL idx REC-STATE! ;


: LOOP-LINE ( str -- )
   LOG:ERROR s" curl" LOG:LINE LOG:TEXT+ ;


: LOOP-FAILED ( -- )  LOG:;LINE E-LOOP throw ;


: GLOBAL-FAILED ( n -- )
   s" curl_global_init failed: " LOOP-LINE
   >CODE ERROR$ LOG:TEXT+ LOOP-FAILED ;


: PIPE-FAILED ( n n -- ) {: code:n e:n :}
   s" the wake pipe was not made: " LOOP-LINE
   code LOG:CODE+ e CAUSE+ LOOP-FAILED ;


: THREAD-FAILED ( n n -- ) {: code:n e:n :}
   s" the loop's thread did not start: " LOOP-LINE
   code LOG:CODE+ e CAUSE+ LOOP-FAILED ;


\ Gives the multi handle and the wake pipe back, answering curl_multi_cleanup's
\ code.
: LOOP-RELEASE ( -- n )
   MULTI-CELL atomic@ MULTI-CLEANUP
   0 MULTI-CELL atomic!
   WAKER AIO:WAKER-CLOSE ;


: MULTI-FAILED ( -- )
   s" curl_multi_init answered NULL" LOOP-LINE LOOP-FAILED ;

public

\ Starts the task that drives every multiplexed transfer. A failed libcurl,
\ wake pipe or thread setup is logged, then E-LOOP.
: LOOP-START ( -- )
   LOOP-LIVE atomic@ 0 <> if E-STATE throw then
   GLOBAL-READY dup CURLE-OK <> if GLOBAL-FAILED then drop
   LOCK-READY @ 0= if CURL-LOCK TASK:FACILITY-INIT 1 LOCK-READY ! then
   FS:CAUSE-CLEAR [: WAKER AIO:WAKER-OPEN ;] catch FS:ERRNO {: pcode:n e:n :}
   pcode 0 <> if pcode e PIPE-FAILED then
   MULTI-INIT dup 0= if drop WAKER AIO:WAKER-CLOSE MULTI-FAILED then
   MULTI-CELL atomic!
   TABLE-CLEAR
   FD-TABLE-CLEAR
   -1 TIMER-MS !
   0 LOOP-THROW !
   0 STOP-FLAG atomic!
   FS:CAUSE-CLEAR [: ['] LOOP-BODY LOOP-TASK TASK:ACTIVATE ;] catch FS:ERRNO {: tcode:n te:n :}
   tcode 0 <> if LOOP-RELEASE drop tcode te THREAD-FAILED then
   1 LOOP-LIVE atomic! ;


\ Ends the loop and gives the multi handle and the pipe back. Every transfer
\ must have been awaited first: a record that is not free is E-STATE. What
\ ended the loop is rethrown here. After a stop the loop can be started again.
: LOOP-STOP ( -- )
   LOOP-LIVE atomic@ 0= if E-STATE throw then
   CURL-LOCK TASK:GET
   ANY-BUSY? dup 0= if 1 STOP-FLAG atomic! then
   CURL-LOCK TASK:RELEASE
   if E-STATE throw then
   0 LOOP-LIVE atomic!
   WAKER AIO:WAKE
   LOOP-TASK TASK:JOIN MATCH result
      ok OF drop ENDOF
      err OF LOOP-THROW ! ENDOF
   ;MATCH
   LOOP-RELEASE {: mrc:n :}
   LOOP-THROW @ {: rc:n :}
   rc 0 <> if rc throw then
   mrc CURLM-OK <> if E-RESULT throw then ;


\ Runs the step with the transfer loop started and stops it on every path; a
\ transfer left in flight is E-STATE.
: WITH-LOOP ( R [ R -- S ] -- S )
   LOOP-START [: LOOP-STOP ;] finally ;


private

\ A whole body's sink is a window onto the owner's vector; a streamed one grows
\ in the record's memstream until the loop copies it into a span NEXT-ARM armed.
: WHOLE-SINK ( n n ^VEC:vector<u8> -- n ) {: idx:n limit:n v:^ :}
   idx REC limit v WINDOW-INIT
   idx REC-EASY@ idx REC BODY-SINK ;


: STREAM-SINK ( n -- n ) {: idx:n :}
   idx REC-BUF-CELL idx REC-LEN-CELL STREAM-OPEN {: stream:n :}
   stream 0= if CURLE-OUT-OF-MEMORY exit then
   stream idx REC R.STREAM !
   idx REC-EASY@ {: easy:n :}
   easy OPT-WRITE-FUNCTION 0 SETOPT-NUM dup CURLE-OK <> if exit then drop
   easy OPT-WRITE-DATA stream SETOPT-NUM ;


: START-WITH-BODY ( handle n [ n -- n ] -- status )
   {: subject:handle mode:n sink :}
   subject HANDLE-CELL {: easy:n :}
   LOOP-LIVE atomic@ 0= if E-STATE throw then
   TASK:SELF dup FFI:>CELL 0<> if ['] OWNER-END swap TASK:AT-EXIT else drop then
   easy START-CLAIM {: idx:n :}
   easy STATE-GET {: state:n :}
   state STATE-BEGIN
   easy ERRNO-MARK
   idx easy mode REC-FILL
   state idx REC R.PRIVATE !
   idx REC-HBUF-CELL idx REC-HLEN-CELL STREAM-OPEN dup 0= if
      drop idx REC-RELEASE OUT-OF-MEMORY exit
   then
   {: headers:n :}
   headers idx REC R.HSTREAM !
   idx sink execute
   [: easy headers TRANSFER-SINK ;] OK-THEN dup CURLE-OK <> if
      idx STREAM-DROP drop
      idx REC-RELEASE
      CODE>STATUS exit
   then drop
   CURL-LOCK TASK:GET
   STOP-FLAG atomic@ 0= {: live:bool :}
   live if STATE-CLAIMED idx REC-STATE! then
   CURL-LOCK TASK:RELEASE
   live 0= if idx STREAM-DROP drop idx REC-RELEASE E-STATE throw then
   WAKER AIO:WAKE
   CURL-STATUS:OK ;


\ No halt may leave a half-initialized transfer behind. Once published, the
\ task's exit cleanup owns abandonment until a terminal result is collected.
: START-WITH ( handle n [ n -- n ] -- status )
   TASK:DEFER-ENTER
   [: START-WITH-BODY ;] [: TASK:DEFER-LEAVE ;] finally ;


: STREAM-RESULT-BUILD ( n n n n -- chunk-result ) {: kind:n status:n u:n rc:n :}
   kind REQUEST-FAILED = if rc >CODE CURL-CHUNK--RESULT:FAILED exit then
   kind REQUEST-RESPONSE = if
      status >HTTP-STATUS CURL-CHUNK--RESULT:RESPONSE exit
   then
   status >HTTP-STATUS u >LEN CURL-CHUNK--RESULT:CHUNK ;


: STREAM-RESULT-TAKE ( n -- chunk-result ) {: idx:n :}
   CURL-LOCK TASK:GET
   idx REC R.REQUEST atomic@ {: kind:n :}
   idx REC R.STATUS @ idx REC R.DELIVERED @ idx REC R.CODE @
      {: status:n u:n rc:n :}
   kind REQUEST-CHUNK = if
      REQUEST-NONE idx REC R.REQUEST atomic!
   else
      idx REC R.BODY @ idx REC R.LEN @ BYTES-RELEASE
      idx REC-RELEASE
   then
   CURL-LOCK TASK:RELEASE
   kind status u rc STREAM-RESULT-BUILD ;

\ The owner's side of a full window, on its own task: the room, then ready
\ under CURL-LOCK. A rejected RESERVE gives the transfer up, then rethrows.
: WINDOW-GROW ( n -- ) {: idx:n :}
   idx REC {: r:^ :}
   r VEC@ {: v:^ :}
   [: v  v VEC:COUNT r R.WANTED @ +  VEC:RESERVE ;] catch {: code:n :}
   code 0<> if idx ABANDON code throw then
   CURL-LOCK TASK:GET
   WINDOW-READY r WINDOW!
   CURL-LOCK TASK:RELEASE
   WAKER AIO:WAKE ;

public

\ Hands one prepared handle to the loop, which appends at most len body bytes
\ to the vector, and answers as soon as the record is queued. Every per-handle
\ option is set before this and holds for that transfer alone.
\ From here until AWAIT answers, the handle and the vector belong to the
\ transfer: no other task may touch either. Body bytes within len that pass the
\ vector's room pause the transfer until this handle's AWAIT grows it, so a
\ vector reserved to its count plus len before START never waits. A START with
\ no loop running, and a second START on a handle already in flight, are
\ E-STATE. The records grow with the transfers in flight, so no count of them
\ is rejected.
: START ( handle len ^VEC:vector<u8> -- status )
   {: subject:handle limit:len v:^ :}
   limit LEN>N 0 AT-LEAST
   subject MODE-WHOLE [: limit LEN>N v WHOLE-SINK ;] START-WITH ;


\ Queues the handle for incremental receive. The loop may write each span NEXT
\ or NEXT-ARM gives until that read is taken or the task exits, after cleanups.
: STREAM-START ( handle -- status ) {: subject:handle :}
   subject MODE-STREAM [: STREAM-SINK ;] START-WITH ;


\ Arms the next read into the span. The loop may write it until NEXT-TAKE
\ answers or the task's exit, after its cleanups: none may free it.
: NEXT-ARM ( handle ^u8 len -- )
   {: subject:handle target capacity:len :}
   subject HANDLE-CELL OWNED-INDEX {: idx:n :}
   idx REC-MODE@ MODE-STREAM <> if E-STATE throw then
   capacity LEN>N 1 AT-LEAST
   CURL-LOCK TASK:GET
   idx REC R.REQUEST atomic@ REQUEST-NONE <> if
      CURL-LOCK TASK:RELEASE E-STATE throw
   then
   target idx REC-TARGET!
   capacity LEN>N idx REC R.CAP !
   idx REC-STATE@ STATE-DONE =
      idx REC R.OFFSET @ idx REC R.LEN @ >= and if
      idx REC R.KIND @ KIND-FAILED = if REQUEST-FAILED else REQUEST-RESPONSE then
      true
   else REQUEST-WAITING false then
   {: request:n ready:bool :}
   request idx REC R.REQUEST atomic!
   CURL-LOCK TASK:RELEASE
   ready if exit then
   WAKER AIO:WAKE ;


\ Answers whether the armed read holds a chunk or the end; it never waits.
: NEXT-READY? ( handle -- bool )
   {: subject:handle :}
   subject HANDLE-CELL OWNED-INDEX {: idx:n :}
   idx REC R.REQUEST atomic@ {: request:n :}
   request REQUEST-NONE = if E-STATE throw then
   request REQUEST-WAITING <> ;


\ Takes the armed read's answer, waiting for it if it has none yet. A pending
\ halt comes first: the record is given up even when the answer is ready.
: NEXT-TAKE ( handle -- chunk-result )
   {: subject:handle :}
   subject HANDLE-CELL OWNED-INDEX {: idx:n :}
   idx REC R.REQUEST atomic@ {: request:n :}
   request REQUEST-NONE = if E-STATE throw then
   begin
      idx HALT-LEFT? if CURLE-ABORTED >CODE CURL-CHUNK--RESULT:FAILED exit then
      idx REC R.REQUEST atomic@ REQUEST-WAITING <> if
         idx STREAM-RESULT-TAKE exit
      then
      TASK:WAIT
   again ;


: NEXT ( handle ^u8 len -- chunk-result )
   {: subject:handle target capacity:len :}
   subject target capacity NEXT-ARM
   subject NEXT-TAKE ;


\ Waits for that handle's transfer and answers the same fetch-result PERFORM
\ would have. It gives the record back, so every started transfer is awaited
\ once, cancelled ones included, unless its owner's CLEANUP gives it up. A
\ handle with no transfer in flight, and one another task started, are E-STATE.
\ A pending halt comes before a ready result: the record is given up and the
\ task ends, or answers failed CURLE-ABORTED where termination is deferred.
\ The vector grows here, on this task; what its allocator or VEC throws is
\ rethrown once the transfer is given up.
: AWAIT ( handle -- fetch-result ) {: subject:handle :}
   subject HANDLE-CELL OWNED-INDEX {: idx:n :}
   idx REC-MODE@ MODE-WHOLE <> if E-STATE throw then
   begin
      idx HALT-LEFT? if CURLE-ABORTED FETCH-FAILED exit then
      idx REC-STATE@ STATE-DONE = if idx RESULT-TAKE exit then
      idx REC WINDOW@ WINDOW-FULL = if idx WINDOW-GROW else TASK:WAIT then
   again ;


\ Ends a transfer in flight with CURLE_ABORTED_BY_CALLBACK unless it finished
\ first; AWAIT, or NEXT for a stream, still collects it. No transfer: E-STATE.
: CANCEL ( handle -- ) {: subject:handle :}
   subject HANDLE-CELL {: easy:n :}
   CURL-LOCK TASK:GET
   easy REC-FIND dup 0 >= if dup CANCEL-MARK WAKER AIO:WAKE then
   CURL-LOCK TASK:RELEASE
   0 < if E-STATE throw then ;


private

: HANDLE-BUSY? ( n -- bool ) {: easy:n :}
   LOOP-LIVE atomic@ 0= if false exit then
   CURL-LOCK TASK:GET
   easy REC-FIND 0 >=
   CURL-LOCK TASK:RELEASE ;

public

\ The TIME:MONO-NS the handle's last transfer ended, 0 if none has since its
\ START or PERFORM; one paused for its owner ends after the owner's take.
\ A handle in flight is E-STATE.
: ENDED-NS ( handle -- n )
   {: subject:handle :}
   subject HANDLE-CELL {: easy:n :}
   easy HANDLE-BUSY? if E-STATE throw then
   easy STATE-GET STATE-ENDED@ ;


\ Drops every option set since INIT, header list included, and the captured
\ response; libcurl keeps its connections, DNS and TLS caches and cookies.
: RESET ( handle -- status ) {: subject:handle :}
   subject HANDLE-CELL {: easy:n :}
   easy HANDLE-BUSY? if E-STATE throw then
   easy STATE-GET {: state:n :}
   easy EASY-RESET
   state STATE-CLEAR-LIST
   state STATE-CLEAR-RESPONSE
   easy OPT-PRIVATE state SETOPT-NUM dup CURLE-OK <> if
      CODE>STATUS exit
   then drop
   easy DEFAULTS CODE>STATUS ;

private


: HEADER-BLOCK ( n ^VEC:vector<u8> -- )
   {: state:n v:^ :}
   state STATE-RESP@ >BYTES state STATE-LEN@ >str FINAL-BLOCK
      {: at:n finish:n :}
   state STATE-RESP@ >BYTES at +  finish at - >str  v VEC:APPEND ;


\ A streamed transfer this task started and has not left.
: OWN-STREAM? ( n -- bool ) {: idx:n :}
   idx LEAVING? idx REC-STATE@ STATE-LEFT = or if false exit then
   idx REC-MODE@ MODE-STREAM <> if false exit then
   idx REC-OWNER@ FFI:>CELL TASK:SELF-N = ;


\ A handle with no transfer in flight answers only a finished
\ transfer's capture.
: IDLE-HEADERS ( n ^VEC:vector<u8> -- )
   {: easy:n v:^ :}
   easy STATE-GET {: state:n :}
   state STATE-VALID@ VALID-WHOLE <> if E-STATE throw then
   state v HEADER-BLOCK ;


\ Runs under CURL-LOCK, which the loop holds to publish and replace a response;
\ the loop drives a handle in flight unlocked, so only its record is read.
: LOCKED-HEADERS ( n ^VEC:vector<u8> -- )
   {: easy:n v:^ :}
   easy REC-FIND {: idx:n :}
   idx 0 < if easy v IDLE-HEADERS exit then
   idx OWN-STREAM? 0= if E-STATE throw then
   idx REC R.PRIVATE @ {: state:n :}
   state STATE-VALID@ 0= if E-STATE throw then
   state v HEADER-BLOCK ;

public

\ Appends an idle handle's final header block, or this task's stream's once its
\ first chunk or response is ready, to the vector; E-STATE leaves it untouched.
: HEADERS ( handle ^VEC:vector<u8> -- )
   {: subject:handle v:^ :}
   subject HANDLE-CELL {: easy:n :}
   LOOP-LIVE atomic@ 0= if easy v IDLE-HEADERS exit then
   CURL-LOCK TASK:GET
   [: easy v LOCKED-HEADERS ;]
   [: CURL-LOCK TASK:RELEASE ;] finally ;


private

\ The long or curl_off_t an idle handle's last transfer left under the info
\ id. A handle in flight, which the loop drives, is E-STATE.
: IDLE-INFO ( handle n -- n )
   {: subject:handle id:n :}
   subject HANDLE-CELL {: easy:n :}
   easy HANDLE-BUSY? if E-STATE throw then
   INFO-CELL CELL-CLEAR
   easy id INFO-CELL GETINFO-CELL CURLE-OK <> if E-RESULT throw then
   INFO-CELL LE:U64@ ;

public

\ The seconds an idle handle's last reply asked in Retry-After to wait, 0 for
\ none: libcurl turns an HTTP date into the seconds until it, below 0 for one
\ past.
: RETRY-AFTER ( handle -- n ) INFO-RETRY IDLE-INFO 0 max ;

\ The id of the connection an idle handle's last transfer last
\ tried or used, below 0 for none; RESET keeps it.
: CONNECTION-ID ( handle -- n )
   {: subject:handle :}
   subject HANDLE-CELL {: easy:n :}
   easy HANDLE-BUSY? if E-STATE throw then
   easy STATE-GET STATE-CONNECTION@ ;

\ The connections an idle handle's last transfer opened, 0 when it reused one
\ or connected none.
: CONNECTS ( handle -- n ) INFO-CONNECTS IDLE-INFO ;

\ The errno the idle handle's last transfer's own failing socket call
\ set, 0 when none did.
: OS-ERRNO ( handle -- n )
   {: subject:handle :}
   subject HANDLE-CELL {: easy:n :}
   easy HANDLE-BUSY? if E-STATE throw then
   easy STATE-GET S.ERRNO STATE-FIELD LE:U64@ ;

\ The request bytes an idle handle's last transfer sent, 0 when it sent
\ none. libcurl 8.23 times a refused connect's pretransfer, so a time cannot
\ tell.
: SENT ( handle -- n ) INFO-SENT IDLE-INFO ;

\ The HTTP status of an idle handle's last reply, 0 when no status came.
: RESPONSE-STATUS ( handle -- n ) INFO-STATUS IDLE-INFO ;

\ The HTTP version of an idle handle's last reply, libcurl's
\ CURL_HTTP_VERSION_*: 1 1.0, 2 1.1, 3 2, 30 3; 0 for none.
: HTTP-VERSION ( handle -- n ) INFO-VERSION IDLE-INFO ;

\ The body bytes an idle handle's last transfer received.
: RECEIVED ( handle -- n ) INFO-RECEIVED IDLE-INFO ;

\ The microseconds from an idle handle's last transfer's start to its first
\ byte received, 0 when a sent request got none; meaningless when SENT is 0.
: FIRST-BYTE-US ( handle -- n ) INFO-FIRST-BYTE IDLE-INFO ;


private

\ PERFORM's record is its own, outside the table, and the callback appends on
\ this task, growing the vector; what that growth throws is rethrown here.
: PERFORM-IN ( ^n n n ^VEC:vector<u8> -- fetch-result )
   {: r:^ easy:n limit:n v:^ :}
   r limit v WINDOW-INIT
   MODE-CALLER r R.MODE !
   HBUF-CELL HLEN-CELL STREAM-OPEN dup 0= if
      drop CURLE-OUT-OF-MEMORY FETCH-FAILED exit
   then
   {: headers:n :}
   easy r headers TRANSFER {: code:n :}
   code easy ERRNO-SETTLE
   easy STATE-GET code REJECTED-RC {: rc:n :}
   easy STATE-GET ENDED-NOW
   headers HBUF-CELL HLEN-CELL STREAM-TAKE {: captured:n capturedu:n headrc:n :}
   easy DATA-CLEAR {: clear-rc:n :}
   r R.THROW @ {: fault:n :}
   fault 0<> if captured capturedu BYTES-RELEASE fault throw then
   rc r CLOSED? BODY-RC headrc FIRST-ERROR clear-rc FIRST-ERROR
   captured capturedu CAPTURE-RC FIRST-ERROR {: outcome:n :}
   outcome CURLE-OK <> if
      captured capturedu BYTES-RELEASE
      outcome FETCH-FAILED exit
   then
   easy STATUS-TRY {: status:n valid:bool :}
   valid 0= if captured capturedu BYTES-RELEASE E-RESULT throw then
   easy captured capturedu VALID-WHOLE STATE-PUBLISH
   status r R.LEN @ r CLOSED? FETCH-RESULT ;

public

\ Runs the transfer on this task, appending at most len body bytes to the
\ vector.
: PERFORM ( handle len ^VEC:vector<u8> -- fetch-result )
   {: subject:handle limit:len v:^ :}
   subject HANDLE-CELL {: easy:n :}
   limit LEN>N 0 AT-LEAST
   easy HANDLE-BUSY? if E-STATE throw then
   easy STATE-GET STATE-BEGIN
   easy ERRNO-MARK
   REC-BYTES MEM:BYTES-ALLOC-LEN
   [: drop CELL-VIEW easy limit LEN>N v PERFORM-IN ;] MEM:WITH-BYTES ;


\ Gives up the caller's uncollected transfer as a halted owner does; another
\ task's is E-STATE. A later use is a use-after-free the type does not catch.
: CLEANUP ( handle -- ) {: subject:handle :}
   subject HANDLE-CELL {: easy:n :}
   easy HANDLE-BUSY? if easy OWNED-INDEX ABANDON then
   easy STATE-GET {: state:n :}
   easy EASY-CLEANUP
   state STATE-DESTROY ;

;package
