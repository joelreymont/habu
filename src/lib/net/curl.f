\ curl.f - HTTPS client over libcurl's easy interface: one request and one
\ response, with no retry policy, payload format or URL construction, and no
\ credential but one a URL or header line carries, a proxy's sent under
\ PROXY-AUTH-ANY! only once a 407 on the handle has asked for it. A socks5
\ proxy is offered no authentication and, with its URL's credentials, user
\ and password only, never GSS-API, so never the logged-on user's Kerberos
\ credentials. TLS, redirects, proxies and the CA bundle are libcurl's, but
\ no proxy carries a request to localhost,
\ 127.0.0.0/8 or ::1, nor to a host that NO-PROXY!, else no_proxy and NO_PROXY
\ as the process started, names. Every setter but BORROW-BODY! copies its span
\ before it returns.
\
\ A handle under HTTPS-DIRECT! speaks HTTPS alone, follows no redirect, takes
\ no proxy, whatever the environment names, and no pooled connection, and
\ leaves the address check as it was. A handle under PUBLIC-ONLY! does all that
\ and connects only to a public address: libcurl hands each address it would
\ connect to, resolved, to a check before any socket exists, so a name that
\ resolves or rebinds to one that is not public fails as NOT-PUBLIC before a
\ byte is sent. The URL's host stays the name TLS verifies. A later FOLLOW!, PROXY!,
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
\ A COMPRESSED! handle's body arrives decoded, and the limit and a stream count
\ decoded bytes.
\
\ A handle IMPERSONATE-INIT makes is libcurl-impersonate's, a second libcurl
\ on BoringSSL whose curl_easy_impersonate presents a browser's TLS ClientHello,
\ HTTP/2 settings and header lines, loaded at the first such handle; every
\ other handle is the plain libcurl's. A CURL* reaches only the library that
\ made it, so the loop drives a multi handle of each and polls the plain one
\ with the other's descriptors joined. Such a handle decodes the body the
\ browser's Accept-Encoding line asks for, as a COMPRESSED! one does. It
\ sends GREASE for ECH, whatever the target, so its ClientHello waits for no DNS
\ HTTPS record.
\
\ A whole body lands in the caller's vector through a write callback, at most
\ the limit START or PERFORM was given. An HTTP error status is a `response`,
\ not `failed`. A body longer than the limit is `truncated` with exactly the
\ limit appended; len is the bytes the transfer appended. A followed redirect's
\ own body never reaches the vector; a `failed` or cancelled transfer may leave
\ part of its body there. The first libcurl error wins; an otherwise successful
\ transfer whose reply was cut inside its header block is 18.
\
\ A handle under HEADER-GATE! asks its gate, on PERFORM's task, at the empty
\ line ending each header block that is not 1xx: a false answer ends the
\ transfer before any body byte, and PERFORM answers a response with the
\ reply's status and an empty body, which GATED? tells apart. START and
\ STREAM-START refuse a gated handle; RESET clears the gate.
\
\ RETRY-AFTER, CONNECTION-ID, CONNECTS, SENT, SENT-COOKIES, UPLOADED,
\ RESPONSE-STATUS, CONNECT-STATUS, USED-PROXY?, PROXY-AUTH-USED,
\ HEADERS-ENDED?, GATED?, HTTP-VERSION, RECEIVED, FIRST-BYTE-US, CAUSE$ and
\ EFFECTIVE-URL$ read an idle handle's last transfer, a failed one included.
\
\ PERFORM's callback grows the vector on the calling task. The loop task never
\ calls a whole body's allocator, so each whole-body record holds a window: open,
\ the callback appends a piece that fits the block's room; full, a piece did
\ not fit, the callback answered CURL_WRITEFUNC_PAUSE and woke the owner;
\ ready, AWAIT reserved the room on the owner's task and woke the loop, which
\ reopens the window and resumes the transfer, and libcurl hands the kept piece
\ back; closed, the limit cut a piece short, which ends the transfer.
\
\ Header lines land through a callback in a vector the handle keeps, each
\ obs-fold unfolded onto its field line, and the final block is appended to a
\ caller's vector. A streamed body lands through a callback in a vector the
\ record keeps, copied from there into caller spans. The loop task wakes a
\ stream's owner for every chunk and end. It
\ holds CURL-LOCK to serve the table and to collect ended transfers, and parks
\ in curl_multi_poll, drives transfers in curl_multi_perform and takes a
\ handle out in curl_multi_remove_handle outside it: a callback there takes it
\ only for what another task also reads or writes.
\ curl_multi_poll returns once a socket either library waits on is ready, one
\ of its timers is due, PROCESS:STOP-FD is readable, curl_multi_wakeup was
\ called or its wait (WAIT-MS) ends.
\
\ A stream's pace is a machine whose state, RECORD-PAUSED, is flowing or held. A
\ piece arriving while flowing is appended whole if the vector holds fewer than
\ STREAM-HOLD-BYTES; otherwise the callback answers CURL_WRITEFUNC_PAUSE,
\ libcurl keeps the piece, and the stream is held. Once the owner has copied
\ all the vector holds into spans NEXT-ARM armed, the loop empties it in either
\ state, and a held stream resumes: libcurl hands the kept piece back and it
\ is flowing. A vector the loop finds still empty gives back its room past
\ STREAM-KEPT-BYTES. A fast server waits in the kernel's window, and a stream
\ not COMPRESSED! holds at most the hold and one piece (CURL_MAX_WRITE_SIZE,
\ 16384 bytes).
\
\ curl_multi_wakeup says "a record changed": a START, a NEXT-ARM, a ready
\ window, a CANCEL, an abandoned record or the loop's stop; the loop scans the
\ table after each poll. LISTEN-AGAIN's wake, once a stop is answered, has the
\ next poll carry STOP-FD again. A wake with no poll running ends the next
\ poll at once.
\
\ The poll carries PROCESS:STOP-FD, off Windows, until it is readable; the
\ loop then wakes the main thread, whose AWAIT, NEXT-TAKE or STOP-ASK runs
\ PROCESS:STOP there and has the poll carry STOP-FD again.
\
\ The plain library is of one of two classes, chosen by the target as the
\ program is built. Pinned, on Linux and Windows, it is the build
\ docs/bootstrap.md pins for the target, opened from the program's own
\ directory and from nowhere else: libcurl-x64.dll, curl's curl-for-win
\ build, on Windows; libcurl.so.4, upstream curl 8.24.0 built on the host
\ against its OpenSSL, on Linux. hb-build copies it beside the program from
\ the bundle directory. The first INIT or LOOP-START throws E-VERSION when the
\ library opened is not the version pinned, and the first IMPERSONATE-INIT
\ when libcurl-impersonate is not; this class's rules are 8.24's. System, on
\ macOS, where no build is pinned, it is the system's libcurl, unpinned and
\ unchecked, under the rules older releases need: the errno mark, the
\ cleared message, the pause limit, the obs-fold join and a rejection named
\ by the check's mark alone. Each word the classes define apart is chosen by
\ `HB-TARGET-MACOS?` and says its class. On
\ Windows TLS is Windows' own (Schannel): its protocol versions, cipher policy
\ and trust, TLS 1.3 only where Windows has it; CA! and PROXY-CA! trust their
\ certificates alone; IDN is Windows'; and there is no impersonating handle. No
\ target checks a certificate's revocation.
require src/lib/error.f
require src/lib/base64.f
require src/lib/string.f
require src/lib/le.f
require src/lib/be.f
require src/lib/ffi-abi.f
require src/lib/ffi-callback.f
require src/lib/type/deftype.f
require src/lib/memory.f
require src/lib/span.f
require src/lib/number/types.f
require src/lib/task.f
require src/lib/time.f
require src/lib/fs.f
require src/lib/os-socket.f
require src/lib/log.f
require src/lib/adt/result.f
require src/lib/vector.f
require src/lib/adt/nullable.f
require src/lib/adt/option.f
require src/lib/allocator.f
require src/lib/heap.f
require src/lib/pool.f
require src/lib/map-core.f
require src/lib/map.f
require src/lib/reason.f
require src/lib/fmt.f
require src/lib/process.f
require src/os/env-base.f

package CURL
public

NEWTYPE handle nullable<u8>
DEFTYPE CODE
DEFTYPE HTTP-STATUS

private
CAST: >HANDLE ( nullable<u8> -- handle )
CAST: HANDLE>ADDR ( handle -- nullable<u8> )
public

\ The handle a closed or never-opened holder keeps; every use of it, CLEANUP
\ included, throws E-STATE.
: EMPTY-HANDLE ( -- handle ) NULLABLE:NONE >HANDLE ;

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
E-CURL-VERSION constant E-VERSION

\ A C long option's largest value: 32 bits on Windows, 64 elsewhere.
HB-TARGET-WINDOWS? [if] $7FFFFFFF constant MAX-TIMEOUT [then]
HB-TARGET-WINDOWS? 0= [if] MEM-MAX-N constant MAX-TIMEOUT [then]

private

0 constant OPT-LONG                       \ CURLOPTTYPE_LONG
10000 constant OPT-OBJECT                 \ CURLOPTTYPE_OBJECTPOINT
20000 constant OPT-FUNCTION               \ CURLOPTTYPE_FUNCTIONPOINT
30000 constant OPT-OFF                    \ CURLOPTTYPE_OFF_T
40000 constant OPT-BLOB                   \ CURLOPTTYPE_BLOB
$100000 constant INFO-STRING              \ CURLINFO_STRING
$200000 constant INFO-LONG                \ CURLINFO_LONG
$600000 constant INFO-OFF                 \ CURLINFO_OFF_T
$400000 constant INFO-SLIST               \ CURLINFO_SLIST

OPT-OBJECT 1 + constant OPT-WRITE-DATA    \ CURLOPT_WRITEDATA
OPT-FUNCTION 11 + constant OPT-WRITE-FUNCTION  \ CURLOPT_WRITEFUNCTION
OPT-FUNCTION 79 + constant OPT-HEADER-FUNCTION \ CURLOPT_HEADERFUNCTION
OPT-OBJECT 29 + constant OPT-HEADER-DATA  \ CURLOPT_HEADERDATA
OPT-FUNCTION 12 + constant OPT-READ-FUNCTION   \ CURLOPT_READFUNCTION
OPT-OBJECT 9 + constant OPT-READ-DATA     \ CURLOPT_READDATA
OPT-FUNCTION 167 + constant OPT-SEEK-FUNCTION  \ CURLOPT_SEEKFUNCTION
OPT-OBJECT 168 + constant OPT-SEEK-DATA   \ CURLOPT_SEEKDATA
OPT-OBJECT 2 + constant OPT-URL           \ CURLOPT_URL
OPT-OBJECT 4 + constant OPT-PROXY         \ CURLOPT_PROXY
OPT-OBJECT 177 + constant OPT-NOPROXY     \ CURLOPT_NOPROXY
OPT-OBJECT 10 + constant OPT-ERROR-BUFFER \ CURLOPT_ERRORBUFFER
OPT-OBJECT 18 + constant OPT-AGENT        \ CURLOPT_USERAGENT
OPT-OBJECT 23 + constant OPT-HTTP-HEADER  \ CURLOPT_HTTPHEADER
OPT-OBJECT 31 + constant OPT-COOKIE-FILE  \ CURLOPT_COOKIEFILE
OPT-OBJECT 36 + constant OPT-METHOD       \ CURLOPT_CUSTOMREQUEST
OPT-OBJECT 82 + constant OPT-COOKIE-JAR   \ CURLOPT_COOKIEJAR
OPT-OBJECT 135 + constant OPT-COOKIE-LIST \ CURLOPT_COOKIELIST
OPT-OBJECT 102 + constant OPT-ACCEPT-ENCODING \ CURLOPT_ACCEPT_ENCODING
OPT-OBJECT 103 + constant OPT-PRIVATE     \ CURLOPT_PRIVATE
OPT-OBJECT 165 + constant OPT-COPY-BODY   \ CURLOPT_COPYPOSTFIELDS
OPT-OBJECT 15 + constant OPT-BODY        \ CURLOPT_POSTFIELDS
OPT-LONG 19 + constant OPT-LOW-SPEED-LIMIT \ CURLOPT_LOW_SPEED_LIMIT
OPT-LONG 20 + constant OPT-LOW-SPEED-TIME  \ CURLOPT_LOW_SPEED_TIME
OPT-LONG 52 + constant OPT-FOLLOW         \ CURLOPT_FOLLOWLOCATION
OPT-LONG 74 + constant OPT-FRESH-CONNECT  \ CURLOPT_FRESH_CONNECT
OPT-LONG 80 + constant OPT-HTTPGET        \ CURLOPT_HTTPGET
OPT-LONG 99 + constant OPT-NO-SIGNAL      \ CURLOPT_NOSIGNAL
OPT-LONG 111 + constant OPT-PROXY-AUTH    \ CURLOPT_PROXYAUTH
OPT-LONG 267 + constant OPT-SOCKS5-AUTH   \ CURLOPT_SOCKS5_AUTH
OPT-LONG 155 + constant OPT-TIMEOUT-MS    \ CURLOPT_TIMEOUT_MS
OPT-LONG 156 + constant OPT-CONNECT-MS    \ CURLOPT_CONNECTTIMEOUT_MS
OPT-LONG 227 + constant OPT-EXPECT-100-MS \ CURLOPT_EXPECT_100_TIMEOUT_MS
OPT-LONG 280 + constant OPT-UPLOAD-BUFFER \ CURLOPT_UPLOAD_BUFFERSIZE
OPT-LONG 181 + constant OPT-PROTOCOLS     \ CURLOPT_PROTOCOLS
OPT-LONG 182 + constant OPT-REDIR-PROTO   \ CURLOPT_REDIR_PROTOCOLS
OPT-LONG 213 + constant OPT-KEEPALIVE     \ CURLOPT_TCP_KEEPALIVE
OPT-LONG 214 + constant OPT-KEEP-IDLE     \ CURLOPT_TCP_KEEPIDLE
OPT-LONG 215 + constant OPT-KEEP-INTERVAL \ CURLOPT_TCP_KEEPINTVL
OPT-LONG 216 + constant OPT-SSL-OPTIONS   \ CURLOPT_SSL_OPTIONS
OPT-LONG 261 + constant OPT-PROXY-SSL-OPTIONS \ CURLOPT_PROXY_SSL_OPTIONS
\ A proxy's answer to CONNECT is never a reply's header block.
OPT-LONG 265 + constant OPT-NO-CONNECT-HEADERS \ CURLOPT_SUPPRESS_CONNECT_HEADERS
2 constant SSL-NO-REVOKE                  \ CURLSSLOPT_NO_REVOKE
\ CURLAUTH_ANY: all but CURLAUTH_DIGEST_IE and CURLAUTH_HTTPSIG, in libcurl's
\ 32 bits.
16 256 or invert $FFFFFFFF and constant AUTH-ANY
1 constant AUTH-BASIC                     \ CURLAUTH_BASIC
OPT-FUNCTION 148 + constant OPT-SOCKOPT   \ CURLOPT_SOCKOPTFUNCTION
OPT-OBJECT 149 + constant OPT-SOCKOPT-DATA \ CURLOPT_SOCKOPTDATA
OPT-FUNCTION 163 + constant OPT-OPEN-SOCKET    \ CURLOPT_OPENSOCKETFUNCTION
OPT-OBJECT 164 + constant OPT-OPEN-SOCKET-DATA \ CURLOPT_OPENSOCKETDATA
OPT-FUNCTION 94 + constant OPT-DEBUG      \ CURLOPT_DEBUGFUNCTION
OPT-OBJECT 95 + constant OPT-DEBUG-DATA   \ CURLOPT_DEBUGDATA
\ libcurl calls the debug function only on a verbose handle.
OPT-LONG 41 + constant OPT-VERBOSE        \ CURLOPT_VERBOSE
OPT-FUNCTION 312 + constant OPT-PREREQ    \ CURLOPT_PREREQFUNCTION, libcurl 7.80.0
OPT-OBJECT 313 + constant OPT-PREREQ-DATA \ CURLOPT_PREREQDATA
OPT-BLOB 309 + constant OPT-CA-BLOB       \ CURLOPT_CAINFO_BLOB, libcurl 7.77.0
OPT-BLOB 310 + constant OPT-PROXY-CA-BLOB \ CURLOPT_PROXY_CAINFO_BLOB, libcurl 7.77.0
OPT-OBJECT 325 + constant OPT-ECH         \ CURLOPT_ECH, libcurl 8.8.0
OPT-OFF 120 + constant OPT-BODY-SIZE      \ CURLOPT_POSTFIELDSIZE_LARGE
OPT-OFF 146 + constant OPT-MAX-RECV       \ CURLOPT_MAX_RECV_SPEED_LARGE
INFO-LONG 2 + constant INFO-STATUS        \ CURLINFO_RESPONSE_CODE
INFO-LONG 22 + constant INFO-CONNECT-CODE \ CURLINFO_HTTP_CONNECTCODE
INFO-STRING 1 + constant INFO-URL         \ CURLINFO_EFFECTIVE_URL
INFO-STRING 21 + constant INFO-PRIVATE    \ CURLINFO_PRIVATE
INFO-STRING 61 + constant INFO-CA-FILE    \ CURLINFO_CAINFO, libcurl 7.84.0
INFO-OFF 57 + constant INFO-RETRY         \ CURLINFO_RETRY_AFTER
INFO-OFF 64 + constant INFO-CONNECTION    \ CURLINFO_CONN_ID, libcurl 8.2.0
INFO-LONG 26 + constant INFO-CONNECTS     \ CURLINFO_NUM_CONNECTS
INFO-LONG 46 + constant INFO-VERSION      \ CURLINFO_HTTP_VERSION
INFO-OFF 8 + constant INFO-RECEIVED       \ CURLINFO_SIZE_DOWNLOAD_T
INFO-OFF 7 + constant INFO-UPLOADED       \ CURLINFO_SIZE_UPLOAD_T
INFO-OFF 54 + constant INFO-FIRST-BYTE    \ CURLINFO_STARTTRANSFER_TIME_T
INFO-LONG 12 + constant INFO-SENT         \ CURLINFO_REQUEST_SIZE
INFO-LONG 25 + constant INFO-OS-ERRNO     \ CURLINFO_OS_ERRNO
INFO-LONG 20 + constant INFO-REDIRECTS    \ CURLINFO_REDIRECT_COUNT
INFO-SLIST 28 + constant INFO-COOKIE-LIST \ CURLINFO_COOKIELIST
INFO-LONG 66 + constant INFO-USED-PROXY   \ CURLINFO_USED_PROXY, libcurl 8.7.0
INFO-LONG 70 + constant INFO-PROXY-AUTH-USED \ CURLINFO_PROXYAUTH_USED, libcurl 8.12.0

3 constant GLOBAL-DEFAULT                 \ CURL_GLOBAL_DEFAULT
0 constant CURLE-OK
2 constant CURLE-FAILED-INIT
27 constant CURLE-OUT-OF-MEMORY
23 constant CURLE-WRITE-ERROR
18 constant CURLE-PARTIAL-FILE
7 constant CURLE-COULDNT-CONNECT
48 constant CURLE-UNKNOWN-OPTION          \ an option or info id the library lacks
1000 constant NOT-PUBLIC-RC               \ past every CURLcode, which libcurl numbers up from 0
$10000001 constant WRITE-PAUSE            \ CURL_WRITEFUNC_PAUSE
$FFFFFFFF constant WRITE-ERROR            \ CURL_WRITEFUNC_ERROR, libcurl 7.87.0
2 constant HEADER-OUT                     \ CURLINFO_HEADER_OUT

1 constant PROTO-HTTP                     \ CURLPROTO_HTTP
2 constant PROTO-HTTPS                    \ CURLPROTO_HTTPS
PROTO-HTTP PROTO-HTTPS or constant PROTO-WEB

999 constant MAX-STATUS
$08 constant CELL-BYTES

\ Per-task cells that foreign calls read or fill.
$48 TASK:+USERS IO-STORAGE u8
: INFO-CELL ( -- ^u8 ) 0 IO-STORAGE ;
: BUF-CELL ( -- ^u8 ) $08 IO-STORAGE ;
: LEN-CELL ( -- ^u8 ) $10 IO-STORAGE ;
: BLOCK-END-CELL ( -- ^u8 ) $18 IO-STORAGE ;
: STATUS-SEEN-CELL ( -- ^u8 ) $20 IO-STORAGE ;
: OPTION-CELL ( -- ^u8 ) $28 IO-STORAGE ;
: BLOB-CELL ( -- ^u8 ) $30 IO-STORAGE ;
: RUNNING-CELL ( -- ^u8 ) $38 IO-STORAGE ;


\ CURL* and curl_slist* are opaque and declared `n`, which every host ABI passes
\ as it passes a pointer. The two fixed arguments precede a variadic value.
\ CURLM* is opaque like CURL*; every multi answer is a CURLMcode.
package LIBCURL
public
HB-TARGET-WINDOWS? [if] LIBRARY $ORIGIN/libcurl-x64.dll [then]
HB-TARGET-LINUX? [if] LIBRARY $ORIGIN/libcurl.so.4 [then]
\ System class (macOS): the system's libcurl, wherever the loader finds it.
HB-TARGET-MACOS? [if] VERSIONED-LIBRARY curl 4 [then]

FUNCTION: GLOBAL-INIT curl_global_init ( n -- i32 ) ;FUNCTION
\ Pinned class (Linux, Windows): the version check's.
HB-TARGET-MACOS? 0= [if]
FUNCTION: VERSION-INFO curl_version_info ( n -- ^u8 ) ;FUNCTION
[then]
FUNCTION: EASY-INIT curl_easy_init ( -- n ) ;FUNCTION
FUNCTION: EASY-CLEANUP curl_easy_cleanup ( n -- ) ;FUNCTION
FUNCTION: EASY-RESET curl_easy_reset ( n -- ) ;FUNCTION
FUNCTION: SETOPT-NUM curl_easy_setopt ( n n n -- i32 ) 2 VARIADIC ;FUNCTION
FUNCTION: SETOPT-SPAN curl_easy_setopt ( n n ^u8 -- i32 ) 2 VARIADIC ;FUNCTION
FUNCTION: SLIST-APPEND curl_slist_append ( n n -- n ) ;FUNCTION
FUNCTION: SLIST-FREE curl_slist_free_all ( n -- ) ;FUNCTION
FUNCTION: EASY-STRERROR curl_easy_strerror ( n -- ^u8 ) ;FUNCTION
FUNCTION: EASY-PAUSE curl_easy_pause ( n n -- i32 ) ;FUNCTION

FUNCTION: GETINFO-CELL curl_easy_getinfo ( n n ^u8 -- i32 )
   2 VARIADIC
;FUNCTION

FUNCTION: MULTI-INIT curl_multi_init ( -- n ) ;FUNCTION
FUNCTION: MULTI-CLEANUP curl_multi_cleanup ( n -- i32 ) ;FUNCTION
FUNCTION: MULTI-ADD curl_multi_add_handle ( n n -- i32 ) ;FUNCTION
FUNCTION: MULTI-REMOVE curl_multi_remove_handle ( n n -- i32 ) ;FUNCTION
FUNCTION: MULTI-PERFORM curl_multi_perform ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: MULTI-INFO-READ curl_multi_info_read ( n ^u8 -- n ) ;FUNCTION
FUNCTION: MULTI-POLL curl_multi_poll ( n n n n ^u8 -- i32 ) ;FUNCTION
FUNCTION: MULTI-WAKEUP curl_multi_wakeup ( n -- i32 ) ;FUNCTION
FUNCTION: MULTI-SETOPT curl_multi_setopt ( n n n -- i32 ) 2 VARIADIC ;FUNCTION
;package


\ libcurl-impersonate, libcurl built on BoringSSL whose curl_easy_impersonate
\ sets the options that make a handle's TLS ClientHello, HTTP/2 settings and
\ headers a named browser's. It is opened at the first IMPERSONATE-INIT, so a
\ program that never calls it never loads it. Its CURL* and CURLM* reach only
\ its own functions.
package IMPERSONATE
public
VERSIONED-LIBRARY curl-impersonate 4

FUNCTION: GLOBAL-INIT curl_global_init ( n -- i32 ) ;FUNCTION
\ Pinned class (Linux, Windows): the version check's.
HB-TARGET-MACOS? 0= [if]
FUNCTION: VERSION-INFO curl_version_info ( n -- ^u8 ) ;FUNCTION
[then]
FUNCTION: EASY-INIT curl_easy_init ( -- n ) ;FUNCTION
FUNCTION: EASY-IMPERSONATE curl_easy_impersonate ( n ^u8 i32 -- i32 ) ;FUNCTION
FUNCTION: EASY-CLEANUP curl_easy_cleanup ( n -- ) ;FUNCTION
FUNCTION: EASY-RESET curl_easy_reset ( n -- ) ;FUNCTION
FUNCTION: SETOPT-NUM curl_easy_setopt ( n n n -- i32 ) 2 VARIADIC ;FUNCTION
FUNCTION: SETOPT-SPAN curl_easy_setopt ( n n ^u8 -- i32 ) 2 VARIADIC ;FUNCTION
FUNCTION: SLIST-FREE curl_slist_free_all ( n -- ) ;FUNCTION
FUNCTION: EASY-PAUSE curl_easy_pause ( n n -- i32 ) ;FUNCTION

FUNCTION: GETINFO-CELL curl_easy_getinfo ( n n ^u8 -- i32 )
   2 VARIADIC
;FUNCTION

FUNCTION: MULTI-INIT curl_multi_init ( -- n ) ;FUNCTION
FUNCTION: MULTI-CLEANUP curl_multi_cleanup ( n -- i32 ) ;FUNCTION
FUNCTION: MULTI-ADD curl_multi_add_handle ( n n -- i32 ) ;FUNCTION
FUNCTION: MULTI-REMOVE curl_multi_remove_handle ( n n -- i32 ) ;FUNCTION
FUNCTION: MULTI-PERFORM curl_multi_perform ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: MULTI-INFO-READ curl_multi_info_read ( n ^u8 -- n ) ;FUNCTION
FUNCTION: MULTI-POLL curl_multi_poll ( n n n n ^u8 -- i32 ) ;FUNCTION
FUNCTION: MULTI-TIMEOUT curl_multi_timeout ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: MULTI-WAITFDS curl_multi_waitfds ( n n n ^u8 -- i32 ) ;FUNCTION
FUNCTION: MULTI-SETOPT curl_multi_setopt ( n n n -- i32 ) 2 VARIADIC ;FUNCTION
;package


\ An impersonating handle's cell is its CURL* with bit 0 set, so each call
\ below reaches the library that made it: libcurl allocates a CURL* with
\ calloc, whose addresses are aligned for any object, so bit 0 of one is 0.
: IMPERSONATING? ( n -- bool ) 1 and 0<> ;
: >EASY ( n -- n ) -2 and ;
: >IMPERSONATING ( n -- n ) 1 or ;

: EASY-CLEANUP ( n -- )
   dup IMPERSONATING? if >EASY IMPERSONATE:EASY-CLEANUP exit then
   LIBCURL:EASY-CLEANUP ;

: EASY-RESET ( n -- )
   dup IMPERSONATING? if >EASY IMPERSONATE:EASY-RESET exit then
   LIBCURL:EASY-RESET ;

: SETOPT-NUM ( n n n -- n ) {: easy:n option:n value:n :}
   easy IMPERSONATING? if
      easy >EASY option value IMPERSONATE:SETOPT-NUM exit
   then
   easy option value LIBCURL:SETOPT-NUM ;

: SETOPT-SPAN ( n n ^u8 -- n ) {: easy:n option:n value :}
   easy IMPERSONATING? if
      easy >EASY option value IMPERSONATE:SETOPT-SPAN exit
   then
   easy option value LIBCURL:SETOPT-SPAN ;

: EASY-PAUSE ( n n -- n ) {: easy:n how:n :}
   easy IMPERSONATING? if easy >EASY how IMPERSONATE:EASY-PAUSE exit then
   easy how LIBCURL:EASY-PAUSE ;

: GETINFO-CELL ( n n ^u8 -- n ) {: easy:n info:n cell :}
   easy IMPERSONATING? if
      easy >EASY info cell IMPERSONATE:GETINFO-CELL exit
   then
   easy info cell LIBCURL:GETINFO-CELL ;

\ A list libcurl answered for the handle goes back to the library that made it.
: SLIST-FREE-OF ( n n -- ) {: easy:n list:n :}
   easy IMPERSONATING? if list IMPERSONATE:SLIST-FREE exit then
   list LIBCURL:SLIST-FREE ;


: WITHIN-RANGE ( n n n -- ) {: value:n minimum:n maximum:n :}
   value minimum < value maximum > or if E-OPERAND throw then ;


\ A request body, a destination span, a string option and a header line are the
\ caller's own storage, bounded only by what the caller allocated.
: AT-LEAST ( n n -- ) {: value:n minimum:n :}
   value minimum < if E-OPERAND throw then ;


\ A window of 0 or more in libcurl's ms, 1 ms, its smallest bound, for 0, which
\ has passed.
: LIBCURL-MS ( ms -- n ) MS>N 1 max ;


\ Every foreign cell here is little-endian.
: CELL-CLEAR ( ^u8 -- ) {: target :}
   CELL-BYTES 0 do 0 target i + c! loop ;


: HANDLE-CELL ( handle -- n )
   HANDLE>ADDR MATCH nullable
      none OF E-STATE throw ENDOF
      some OF PTR>N ENDOF
   ;MATCH ;


: CODE>STATUS ( n -- status ) {: rc:n :}
   rc CURLE-OK = if CURL-STATUS:OK exit then
   rc >CODE CURL-STATUS:FAILED ;


: OUT-OF-MEMORY ( -- status )
   CURLE-OUT-OF-MEMORY >CODE CURL-STATUS:FAILED ;


CAST: >BYTES ( n -- ^u8 )


\ A URL or a header line can carry a credential, so every copy of one and every
\ request list this file frees is zeroed first; libcurl's own buffers are not.
: WIPE ( n -- )
   >BYTES {: bytes :}
   bytes ZLEN 0 ?do 0 bytes i + c! loop ;


\ libcurl reads a NUL-terminated copy and duplicates it for itself, so the copy
\ is a scope that lasts only for the call.
: TEXT-ROOM ( n -- NUMBER:alloc-byte-len )
   {: u:n :}
   u FFI:CSTR-ROOM MEM:BYTES-ALLOC-LEN ;


: TEXT-WIPE ( SPAN:span<u8> -- ) 0 swap SPAN:FILL ;


\ A request list is curl_slist { char *data; struct curl_slist *next; }.
: SLIST-WIPE ( n -- )
   begin dup 0 <> while
      dup >BYTES LE:U64@ WIPE
      >BYTES CELL-BYTES + LE:U64@
   repeat drop ;

: SLIST-RELEASE ( n -- )
   dup SLIST-WIPE LIBCURL:SLIST-FREE ;

\ The cookie list the handle's library answered.
: COOKIE-LIST-RELEASE ( n n -- ) {: easy:n list:n :}
   list SLIST-WIPE easy list SLIST-FREE-OF ;


\ Appends each node's text, LF-ended.
: SLIST-LINES+ ( n ^VEC:vector<u8> -- )
   {: list:n v:^ :}
   list begin dup 0 <> while
      dup >BYTES LE:U64@ >BYTES dup ZLEN >str v VEC:APPEND
      s\" \n" v VEC:APPEND
      >BYTES CELL-BYTES + LE:U64@
   repeat drop ;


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


\ struct curl_blob {void *data; size_t len; unsigned int flags;}, its int
\ padded. Under CURL_BLOB_COPY libcurl copies the bytes before it returns.
1 constant BLOB-COPY                      \ CURL_BLOB_COPY

: SET-BLOB-RAW ( handle n str -- n )
   {: subject:handle option:n bytes:str :}
   bytes STR:DATA FFI:>CELL BLOB-CELL LE:U64!
   bytes STR:LEN BLOB-CELL $08 + LE:U64!
   BLOB-COPY BLOB-CELL $10 + LE:U64!
   subject HANDLE-CELL option BLOB-CELL SETOPT-SPAN ;


\ The path of the CA bundle libcurl reads by default, empty when it has none.
\ Schannel reads none, whatever CURLINFO_CAINFO answers: the pinned Windows
\ build answers "none", which would name a file in the working directory.
: BUNDLE$ ( handle -- str ) {: subject:handle :}
   HB-TARGET-WINDOWS? if s" " exit then
   INFO-CELL CELL-CLEAR
   subject HANDLE-CELL INFO-CA-FILE INFO-CELL GETINFO-CELL
   CURLE-OK <> if s" " exit then
   INFO-CELL LE:U64@ dup 0= if drop s" " exit then
   >BYTES dup ZLEN >str ;


\ libcurl reads a CA blob, the origin's or the proxy's option, in the default
\ bundle's place, which serves both, so the bundle goes into the blob first; a
\ bundle path that names nothing adds nothing.
: CA-JOIN ( handle n str ^VEC:vector<u8> -- n )
   {: subject:handle option:n pem:str v:^ :}
   subject BUNDLE$ {: path:str :}
   path STR:LEN 0 > if path v FS:READ-FILE+ drop then
   S\" \n" v VEC:APPEND
   pem v VEC:APPEND
   subject option v VEC:BYTES SET-BLOB-RAW ;


\ The CA blob option set to the bundle and the PEM text, or cleared by an empty
\ text.
: CA-SET ( handle n str -- status ) {: subject:handle option:n pem:str :}
   pem STR:LEN 0= if subject option 0 SET-NUM-RAW CODE>STATUS exit then
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   [: subject option pem v CA-JOIN ;] [: v VEC:DELETE ;] finally CODE>STATUS ;


\ Runs the next setter only while every earlier one answered CURLE_OK.
: OK-THEN ( n [ -- n ] -- n )
   swap dup CURLE-OK <> if nip exit then
   drop execute ;


\ A zero 100-continue wait sends a body past 1 MiB at once; libcurl still
\ stops sending it if the server first answers a status of 300 or more.
: BODY-LEN! ( handle n -- n ) {: subject:handle len:n :}
   subject OPT-BODY-SIZE len SET-NUM-RAW
   [: subject OPT-EXPECT-100-MS 0 SET-NUM-RAW ;] OK-THEN ;


: LOOPBACK-LIST ( -- str ) s" 127.0.0.0/8,::1,localhost" ;


: ENV-NOPROXY ( -- str )
   s" no_proxy" GETENV drop dup STR:LEN 0= if drop s" NO_PROXY" GETENV drop then ;


: NOPROXY-JOIN ( handle str SPAN:span<u8> -- n ) {: subject:handle list:str buf :}
   LOOPBACK-LIST STR:LEN {: k:n :}
   LOOPBACK-LIST buf SPAN:COPY
   s" ," buf k SPAN:SKIP SPAN:COPY
   list buf k 1+ SPAN:SKIP SPAN:COPY
   subject OPT-NOPROXY  buf k 1+ list STR:LEN + SPAN:TAKE SPAN:$  SET-TEXT-RAW ;


\ One record per CURL*, lasting exactly as long.
0 constant S.LIST
8 constant S.HEADERS        \ the current or last transfer's header lines
16 constant S.ENDED
\ 0 none, VALID-WHOLE a response's, VALID-EARLY a stream's once its body began
24 constant S.VALID
\ Pinned class (Linux, Windows; the header says why): libcurl 8.24 keeps
\ the transfer's own errno, so the record holds no errno and no mark.
HB-TARGET-MACOS? 0= [if]
\ 1 + the connections the transfer had made when the check last rejected an
\ address in it, 0 when it rejected none
32 constant S.REJECTED
40 constant S.CONNECTION
48 constant S.PUBLIC        \ 1 while the handle is under PUBLIC-ONLY!
56 constant S.TARGET        \ an impersonating handle's browser target
64 constant S.TYPE          \ TYPE!'s one-line list, 0 when unset
72 constant S.SENT          \ the list a typed transfer sends, 0 when none
80 constant S.COOKIES       \ the cookie pairs the last request carried
88 constant S.SCAN          \ where the scan of the request's header lines is
96 constant S.NOPROXY       \ NO-PROXY!'s list, none for the environment's
104 constant S.GATE         \ HEADER-GATE!'s quotation, 0 when none
112 constant S.GATE-ARG     \ the ^x HEADER-GATE! gave with it
120 constant S.GATED        \ 1 once the gate refused this transfer's reply
128 constant S.PERFORM      \ PERFORM's record while its transfer runs, else 0
136 constant S.BODY         \ 1 once BODY!, BORROW-BODY! or BORROW-PARTS! set a body
144 constant S.TEXTS       \ BORROW-PARTS!'s vector of texts
152 constant S.CODED       \ its vector of which of them are sent as base64
160 constant S.TEXT        \ the text libcurl's next read of them starts in
168 constant S.TEXT-AT     \ ... and the offset in what is sent of it, or past that
176 constant S.GROUP       \ the base64 of a group a read starts or ends inside
184 constant S.MULTI        \ PERFORM's CURLM*, 0 before its first PERFORM
192 constant S.CAUSE        \ libcurl's message for the transfer, NUL-ended
[then]
\ System class (macOS): the record keeps the transfer's errno and its mark.
HB-TARGET-MACOS? [if]
32 constant S.REJECTED      \ 1 once the check rejected an address in this transfer
40 constant S.CONNECTION
48 constant S.ERRNO         \ the transfer's own OS errno, as it ended
\ libcurl's OS errno as the transfer began, last made a socket or was about to
\ send its request
56 constant S.ERRNO-MARK
64 constant S.PUBLIC        \ 1 while the handle is under PUBLIC-ONLY!
72 constant S.TARGET        \ an impersonating handle's browser target
80 constant S.TYPE          \ TYPE!'s one-line list, 0 when unset
88 constant S.SENT          \ the list a typed transfer sends, 0 when none
96 constant S.COOKIES       \ the cookie pairs the last request carried
104 constant S.SCAN         \ where the scan of the request's header lines is
112 constant S.NOPROXY      \ NO-PROXY!'s list, none for the environment's
120 constant S.GATE         \ HEADER-GATE!'s quotation, 0 when none
128 constant S.GATE-ARG     \ the ^x HEADER-GATE! gave with it
136 constant S.GATED        \ 1 once the gate refused this transfer's reply
144 constant S.PERFORM      \ PERFORM's record while its transfer runs, else 0
152 constant S.BODY         \ 1 once BODY!, BORROW-BODY! or BORROW-PARTS! set a body
160 constant S.TEXTS       \ BORROW-PARTS!'s vector of texts
168 constant S.CODED       \ its vector of which of them are sent as base64
176 constant S.TEXT        \ the text libcurl's next read of them starts in
184 constant S.TEXT-AT     \ ... and the offset in what is sent of it, or past that
192 constant S.GROUP       \ the base64 of a group a read starts or ends inside
200 constant S.MULTI        \ PERFORM's CURLM*, 0 before its first PERFORM
208 constant S.CAUSE        \ libcurl's message for the transfer, NUL-ended
[then]
256 constant CAUSE-BYTES    \ CURL_ERROR_SIZE
S.CAUSE CAUSE-BYTES + constant STATE-BYTES
1 constant VALID-WHOLE
2 constant VALID-EARLY

CAST: VEC-SLOT ( ^n -- ^^VEC:vector<u8> )
CAST: TEXT-SLOT ( ^n -- ^nullable<VEC:vector<u8>> )
CAST: TEXTS-SLOT ( ^n -- ^^VEC:vector<str> )
CAST: CODED-SLOT ( ^n -- ^^VEC:vector<bool> )
CAST: GATE-SLOT ( ^n -- ^[ ^x http-status str -- bool ] )
CAST: GATE-ARG-SLOT ( ^n -- ^^x )

: STATE-GET ( n -- n ) {: easy:n :}
   INFO-CELL CELL-CLEAR
   easy INFO-PRIVATE INFO-CELL GETINFO-CELL CURLE-OK <> if E-RESULT throw then
   INFO-CELL LE:U64@ dup 0= if E-STATE throw then ;

: STATE-FIELD ( n n -- ^u8 )
   {: state:n offset:n :}
   state >BYTES offset + ;

: STATE-LIST@ ( n -- n ) S.LIST STATE-FIELD LE:U64@ ;
: STATE-HEADERS@ ( n -- ^VEC:vector<u8> )
   S.HEADERS STATE-FIELD CELL-VIEW VEC-SLOT @ ;
: STATE-VALID@ ( n -- n ) S.VALID STATE-FIELD LE:U64@ ;
: STATE-VALID! ( n n -- ) S.VALID STATE-FIELD LE:U64! ;
: STATE-ENDED@ ( n -- n ) S.ENDED STATE-FIELD LE:U64@ ;
: ENDED-NOW ( n -- ) TIME:MONO-NS swap S.ENDED STATE-FIELD LE:U64! ;

: STATE-CLEAR-RESPONSE ( n -- ) {: state:n :}
   state STATE-HEADERS@ 0 VEC:RESIZE
   0 state STATE-VALID!
   0 state S.GATED STATE-FIELD LE:U64! ;

: FIELD-RELEASE ( n n -- ) {: state:n offset:n :}
   state offset STATE-FIELD LE:U64@ dup 0 <> if SLIST-RELEASE else drop then
   0 state offset STATE-FIELD LE:U64! ;

: STATE-CLEAR-HEADERS ( n -- ) {: state:n :}
   state S.LIST FIELD-RELEASE
   state S.SENT FIELD-RELEASE
   state S.TYPE FIELD-RELEASE ;

: STATE-REJECTED! ( n n -- ) S.REJECTED STATE-FIELD LE:U64! ;
: STATE-PUBLIC@ ( n -- n ) S.PUBLIC STATE-FIELD LE:U64@ ;
: STATE-PUBLIC! ( n n -- ) S.PUBLIC STATE-FIELD LE:U64! ;
: STATE-TARGET ( n -- ^nullable<VEC:vector<u8>> )
   S.TARGET STATE-FIELD CELL-VIEW TEXT-SLOT ;
: STATE-NOPROXY ( n -- ^nullable<VEC:vector<u8>> )
   S.NOPROXY STATE-FIELD CELL-VIEW TEXT-SLOT ;
: STATE-CONNECTION@ ( n -- n ) S.CONNECTION STATE-FIELD LE:U64@ ;
: STATE-CONNECTION! ( n n -- ) S.CONNECTION STATE-FIELD LE:U64! ;
: GATE? ( n -- bool ) S.GATE STATE-FIELD LE:U64@ 0<> ;
: STATE-GATED@ ( n -- bool ) S.GATED STATE-FIELD LE:U64@ 0<> ;

\ Set before libcurl's body option, which may leave the request a POST even
\ when it fails.
: BODY-SET! ( handle bool -- ) {: subject:handle set:bool :}
   set if 1 else 0 then
   subject HANDLE-CELL STATE-GET S.BODY STATE-FIELD LE:U64! ;

: BODY-TEXTS ( n -- ^^VEC:vector<str> )
   S.TEXTS STATE-FIELD CELL-VIEW TEXTS-SLOT ;

: BODY-CODED ( n -- ^^VEC:vector<bool> )
   S.CODED STATE-FIELD CELL-VIEW CODED-SLOT ;

\ libcurl's next read of the borrowed texts starts at that offset of the body.
: TEXTS-FROM ( n n -- ) {: offset:n state:n :}
   0 state S.TEXT STATE-FIELD LE:U64!
   offset state S.TEXT-AT STATE-FIELD LE:U64! ;

: GATE-CLEAR ( n -- ) {: state:n :}
   0 state S.GATE STATE-FIELD LE:U64!
   0 state S.GATE-ARG STATE-FIELD LE:U64! ;

\ Pinned class (Linux, Windows): libcurl 8.24 starts a transfer's errno and a
\ resend's message afresh; a rejection names a failure with no connection since.
HB-TARGET-MACOS? 0= [if]
\ The connection easy's request goes out on, -1 when libcurl names none.
: CONNECTION-READ ( n -- ) {: easy:n :}
   INFO-CELL CELL-CLEAR
   easy INFO-CONNECTION INFO-CELL GETINFO-CELL
   CURLE-OK = if INFO-CELL LE:U64@ else -1 then
   easy STATE-GET STATE-CONNECTION! ;


\ What a transfer about to start keeps of the handle's last one: nothing.
: STATE-BEGIN ( n -- ) {: state:n :}
   state STATE-CLEAR-RESPONSE
   0 state TEXTS-FROM
   0 state S.ENDED STATE-FIELD LE:U64!
   0 state STATE-REJECTED!
   -1 state STATE-CONNECTION!
   0 state S.COOKIES STATE-FIELD LE:U64!
   0 state S.SCAN STATE-FIELD LE:U64!
   0 state S.CAUSE STATE-FIELD c! ;


\ The connections easy's transfer opened, as CONNECTS answers.
: CONNECTS-NOW ( n -- n ) {: easy:n :}
   INFO-CELL CELL-CLEAR
   easy INFO-CONNECTS INFO-CELL GETINFO-CELL CURLE-OK <> if E-RESULT throw then
   INFO-CELL LE:U64@ ;

\ libcurl answers CURLE_COULDNT_CONNECT once no address it tried connected,
\ and also for a tunnel its proxy refused, once one had; the check's mark
\ names a rejected address only while the transfer has made no connection
\ since, at any hop of it.
: REJECTED-RC ( n n n -- n ) {: easy:n state:n rc:n :}
   rc CURLE-COULDNT-CONNECT <> if rc exit then
   state S.REJECTED STATE-FIELD LE:U64@ {: mark:n :}
   mark 0= if rc exit then
   easy CONNECTS-NOW 1+ mark <> if rc exit then
   NOT-PUBLIC-RC ;
[then]
\ System class (macOS): an older release needs the errno marked and settled,
\ the message cleared at each connection read, and the rejection's mark alone.
HB-TARGET-MACOS? [if]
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

\ libcurl 8.5 keeps a transfer's first message when it sends the request again
\ on another connection; cleared here, it is never a later failure's cause.
: CONNECTION-READ ( n -- ) {: easy:n :}
   INFO-CELL CELL-CLEAR
   easy INFO-CONNECTION INFO-CELL GETINFO-CELL
   CURLE-OK = if INFO-CELL LE:U64@ else -1 then
   easy STATE-GET {: state:n :}
   state STATE-CONNECTION!
   0 state S.CAUSE STATE-FIELD c!
   easy ERRNO-MARK ;


\ What a transfer about to start keeps of the handle's last one: nothing.
: STATE-BEGIN ( n -- ) {: state:n :}
   state STATE-CLEAR-RESPONSE
   0 state TEXTS-FROM
   0 state S.ENDED STATE-FIELD LE:U64!
   0 state STATE-REJECTED!
   -1 state STATE-CONNECTION!
   0 state S.ERRNO STATE-FIELD LE:U64!
   0 state S.COOKIES STATE-FIELD LE:U64!
   0 state S.SCAN STATE-FIELD LE:U64!
   0 state S.CAUSE STATE-FIELD c! ;


\ libcurl answers CURLE_COULDNT_CONNECT once no address it tried connected;
\ the check's mark tells a rejected one apart.
: REJECTED-RC ( n n -- n ) {: state:n rc:n :}
   rc CURLE-COULDNT-CONNECT <> if rc exit then
   state S.REJECTED STATE-FIELD LE:U64@ 0= if rc exit then
   NOT-PUBLIC-RC ;
[then]

: SLOT-DROP ( ^nullable<VEC:vector<u8>> -- ) {: slot:^ :}
   slot @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE slot ! ;


: STATE-DESTROY ( n -- )
   {: state:n :}
   state STATE-CLEAR-HEADERS
   state STATE-HEADERS@ VEC:DELETE
   state STATE-TARGET SLOT-DROP
   state STATE-NOPROXY SLOT-DROP
   HEAP:ALLOCATOR state >BYTES ALLOC:FREE ;


: TEXT-COPY ( str -- ^VEC:vector<u8> ) {: text:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   [: text v VEC:APPEND ;] catch {: code:n :}
   code 0<> if v VEC:DELETE code throw then
   v ;


\ The browser target an impersonating handle keeps for RESET.
: TARGET-KEEP ( n str -- ) {: state:n target:str :}
   target TEXT-COPY NULLABLE:SOME state STATE-TARGET ! ;


\ The list NO-PROXY! named, else the environment's.
: NOPROXY$ ( n -- str )
   STATE-GET STATE-NOPROXY @ MATCH nullable
      none OF ENV-NOPROXY ENDOF
      some OF VEC:BYTES ENDOF
   ;MATCH ;


\ Replaces libcurl's reading of no_proxy, so the list NOPROXY$ answers is
\ appended; libcurl honours * only as the whole list, so it stands alone.
: NOPROXY! ( handle -- n ) {: subject:handle :}
   subject HANDLE-CELL NOPROXY$ {: list:str :}
   list s" *" STR:= if subject OPT-NOPROXY list SET-TEXT-RAW exit then
   subject list  LOOPBACK-LIST STR:LEN 1+ list STR:LEN + MEM:BYTES-ALLOC-LEN
   [: MEM:ALLOCATION>SPAN NOPROXY-JOIN ;] MEM:WITH-BYTES ;


\ A zeroed record whose capture lives over HEAP:WIPING, since a header can
\ carry a credential.
: STATE-NEW ( -- n )
   HEAP:WIPING 0 [type] u8 VEC:NEW {: v:^ :}
   [: HEAP:ALLOCATOR STATE-BYTES ALLOC:BYTES drop ;] catch
   {: code:n :}
   code 0<> if v VEC:DELETE code throw then
   FFI:>CELL {: state:n :}
   v state S.HEADERS STATE-FIELD CELL-VIEW VEC-SLOT !
   state ;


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
   old text copy FFI:CSTR FFI:>CELL LIBCURL:SLIST-APPEND
   copy TEXT-WIPE ;


: LINE-ADD ( n str -- n ) {: old:n text:str :}
   old text text STR:LEN TEXT-ROOM
   [: MEM:ALLOCATION>SPAN TEXT-APPEND ;] MEM:WITH-BYTES ;


: HEADER-APPEND ( n str -- status )
   {: easy:n text:str :}
   easy STATE-GET {: state:n :}
   state STATE-LIST@ {: old:n :}
   old text LINE-ADD {: list:n :}
   list 0= if OUT-OF-MEMORY exit then
   easy state old list HEADER-STORE ;


\ TYPE!'s line as a one-line list, 0 when memory runs out.
: TYPE-JOIN ( str SPAN:span<u8> -- n ) {: media:str buf :}
   s" Content-Type: " {: key:str :}
   key buf SPAN:COPY
   media buf key STR:LEN SPAN:SKIP SPAN:COPY
   0  buf key STR:LEN media STR:LEN + SPAN:TAKE SPAN:$  LINE-ADD
   buf TEXT-WIPE ;

: TYPE-LINE ( str -- n ) {: media:str :}
   media  s" Content-Type: " STR:LEN media STR:LEN + MEM:BYTES-ALLOC-LEN
   [: MEM:ALLOCATION>SPAN TYPE-JOIN ;] MEM:WITH-BYTES ;


\ Answers 0 when memory runs out, with new released.
: LINES-COPY ( n n -- n ) {: new:n list:n :}
   list 0= if new exit then
   list >BYTES LE:U64@ >BYTES dup ZLEN >str {: text:str :}
   [: new text LINE-ADD ;] catch 0<> if drop new SLIST-RELEASE 0 exit then
   {: grown:n :}
   grown 0= if new SLIST-RELEASE 0 exit then
   grown  list >BYTES CELL-BYTES + LE:U64@  RECURSE ;


\ A typed transfer sends TYPE!'s line, then the HEADER+ lines, as a new list;
\ the list sent before is released only once libcurl holds the next.
: HEADERS-SEND ( n n -- n ) {: easy:n state:n :}
   state S.TYPE STATE-FIELD LE:U64@ {: line:n :}
   state S.SENT STATE-FIELD LE:U64@ {: old:n :}
   line 0= old 0= and if CURLE-OK exit then
   line 0= if
      state STATE-LIST@
   else
      0 line LINES-COPY dup 0= if drop CURLE-OUT-OF-MEMORY exit then
      state STATE-LIST@ LINES-COPY dup 0= if drop CURLE-OUT-OF-MEMORY exit then
   then {: list:n :}
   easy OPT-HTTP-HEADER list SETOPT-NUM dup CURLE-OK <> if
      line 0<> if list SLIST-RELEASE then exit
   then drop
   old 0<> if old SLIST-RELEASE then
   line 0<> if list else 0 then state S.SENT STATE-FIELD LE:U64!
   CURLE-OK ;


\ libcurl sends a header line as it is: a CR or LF inside it would end the line
\ early and send the rest as a line of its own.
: ONE-LINE ( str -- )
   {: text:str :}
   text STR:LEN 0 ?do
      text STR:DATA i + c@ dup $0D = swap $0A = or if E-OPERAND throw then
   loop ;


\ libcurl runs these CURLOPT_COOKIELIST texts, in any case, as commands on
\ the whole cookie engine rather than as a cookie.
: COOKIE-COMMAND? ( str -- bool ) {: line:str :}
   line s" ALL" STR:=CI  line s" SESS" STR:=CI or
   line s" FLUSH" STR:=CI or  line s" RELOAD" STR:=CI or ;


\ A body the limit cut short is `truncated` whatever code ends the transfer:
\ 23 over HTTP/1.1, 56 over HTTP/2 on libcurl 8.7.1. A reply the gate refused
\ is a response.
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


: FETCH-RESULT ( n n bool -- fetch-result ) {: status:n u:n full:bool :}
   full if
      status >HTTP-STATUS u >LEN CURL-FETCH--RESULT:TRUNCATED exit
   then
   status >HTTP-STATUS u >LEN CURL-FETCH--RESULT:RESPONSE ;


: FETCH-FAILED ( n -- fetch-result ) {: rc:n :}
   rc >CODE CURL-FETCH--RESULT:FAILED ;


: FLAG>N ( bool -- n )
   if 1 else 0 then ;


TASK:FACILITY CURL-LOCK
CURL-LOCK TASK:FACILITY-INIT

TASK:MIN-STACK TASK:TASK LOOP-TASK

\ 1 while the loop task holds CURL-LOCK; only the loop task reads or writes it.
\ A callback there takes no lock: RELEASE frees it however often GET ran.
variable LOOP-LOCKED

: LOOP-LOCK ( -- )
   CURL-LOCK TASK:GET  1 LOOP-LOCKED ! ;

: LOOP-UNLOCK ( -- )
   0 LOOP-LOCKED !  CURL-LOCK TASK:RELEASE ;

\ True on the loop task outside LOOP-LOCK: a callback there takes CURL-LOCK.
: LOCK-NEEDED? ( -- bool )
   TASK:SELF FFI:>CELL LOOP-TASK FFI:>CELL <> if false exit then
   LOOP-LOCKED @ 0= ;

\ A callback's touch of what another task also reads or writes, under
\ CURL-LOCK on the loop task. PERFORM's record and handle are its calling
\ task's alone, so its callbacks take nothing.
: SHARED ( R [ R -- S ] -- S )
   LOCK-NEEDED? 0= if execute exit then
   LOOP-LOCK [: LOOP-UNLOCK ;] finally ;

\ Process-wide, as curl_global_init requires, and read atomically, one per
\ library. A build leaves the flags out, so a program initialises each library
\ on its first use.
SCRATCH-VARIABLE GLOBAL-DONE
SCRATCH-VARIABLE IMPERSONATE-DONE


\ Pinned class (Linux, Windows; the header says why): the version check.
HB-TARGET-MACOS? 0= [if]
\ The version_num, $XXYYZZ for curl XX.YY.ZZ, of the build docs/bootstrap.md
\ pins: curl 8.24.0, and curl-impersonate 2.4.2's curl 8.23.0.
$081800 constant PINNED
$081700 constant IMPERSONATE-PINNED

\ CURLVERSION_FIRST: every age of the answered record has version_num, a u32,
\ at offset 16 on a 64-bit target.
0 constant VERSION-FIRST
16 constant VERSION-NUM-OFF

\ Appends version_num v as major.minor.patch.
: VERSION-PUT ( n -- ) {: v:n :}
   v 16 rshift FMT:INT$ REASON:APPEND  s" ." REASON:APPEND
   v 8 rshift 255 and FMT:INT$ REASON:APPEND  s" ." REASON:APPEND
   v 255 and FMT:INT$ REASON:APPEND ;

\ Throws E-CURL-VERSION, naming the version found and the version pinned and
\ ending with the fix, unless the curl_version_info record at info, of the
\ library name, holds pinned.
: VERSION-CHECK ( ^u8 n str str -- ) {: info:^ pinned:n name:str fix:str :}
   info VERSION-NUM-OFF + LE:U32@ {: found:n :}
   found pinned = if exit then
   REASON:OPEN
   name REASON:APPEND  s"  " REASON:APPEND  found VERSION-PUT
   s"  opened where " REASON:APPEND  pinned VERSION-PUT
   s"  is pinned" REASON:APPEND  REASON:FIX  fix REASON:APPEND
   E-CURL-VERSION REASON:STOP ;

: LIBCURL-CHECK ( n -- ) {: pin:n :}
   VERSION-FIRST LIBCURL:VERSION-INFO pin s" libcurl"
   s" place the build docs/bootstrap.md pins beside the program" VERSION-CHECK ;
[then]

\ Two curl_global_init calls may not overlap, and no task goes on before the
\ first has ended: the flag is stored after it, under CURL-LOCK. A library
\ that does not open, or on a pinned target is not the version pinned, throws
\ out of the call and leaves the flag clear.
: GLOBAL-INIT-LOCKED ( ^n [ n -- n ] -- n ) {: done:^ init :}
   CURL-LOCK TASK:GET
   [: done atomic@ 0= if
         GLOBAL-DEFAULT init execute
         dup CURLE-OK = if 1 done atomic! then
      else CURLE-OK then ;]
   [: CURL-LOCK TASK:RELEASE ;] finally ;

\ Pinned class (Linux, Windows; the header says why): each library is
\ checked against its pin as it initialises.
HB-TARGET-MACOS? 0= [if]
: GLOBAL-READY ( -- n )
   GLOBAL-DONE atomic@ 0<> if CURLE-OK exit then
   GLOBAL-DONE
   [: LIBCURL:GLOBAL-INIT dup CURLE-OK = if PINNED LIBCURL-CHECK then ;]
   GLOBAL-INIT-LOCKED ;

: IMPERSONATE-READY ( -- n )
   IMPERSONATE-DONE atomic@ 0<> if CURLE-OK exit then
   IMPERSONATE-DONE
   [: IMPERSONATE:GLOBAL-INIT dup CURLE-OK = if
         VERSION-FIRST IMPERSONATE:VERSION-INFO IMPERSONATE-PINNED
         s" libcurl-impersonate"
         s" put the build docs/bootstrap.md pins on the loader path"
         VERSION-CHECK
      then ;]
   GLOBAL-INIT-LOCKED ;
[then]
\ System class (macOS): no library is checked.
HB-TARGET-MACOS? [if]
: GLOBAL-READY ( -- n )
   GLOBAL-DONE atomic@ 0<> if CURLE-OK exit then
   GLOBAL-DONE [: LIBCURL:GLOBAL-INIT ;] GLOBAL-INIT-LOCKED ;

: IMPERSONATE-READY ( -- n )
   IMPERSONATE-DONE atomic@ 0<> if CURLE-OK exit then
   IMPERSONATE-DONE [: IMPERSONATE:GLOBAL-INIT ;] GLOBAL-INIT-LOCKED ;
[then]


\ Only HTTP and HTTPS, for the first URL and for whatever a redirect names, so a
\ file:// or ftp:// URL out of a scraped page fails with CURLE_UNSUPPORTED_PROTOCOL
\ before anything opens. The bitmask options are deprecated in favour of
\ CURLOPT_PROTOCOLS_STR (318) and CURLOPT_REDIR_PROTOCOLS_STR (319), which need
\ libcurl 7.85; the bitmasks are still honoured and need no version floor.
: SCHEMES ( n -- n ) {: easy:n :}
   easy OPT-PROTOCOLS PROTO-WEB SETOPT-NUM dup CURLE-OK <> if exit then drop
   easy OPT-REDIR-PROTO PROTO-WEB SETOPT-NUM ;


\ size_t header(char *, size_t, size_t, void *state). A throw answers 0, which
\ libcurl ends the transfer on with CURLE_WRITE_ERROR. Its body, HEADER-BODY,
\ follows the header block's scan below, which the gate needs.
CALLBACK: HEADER-WRITE ( ^u8 n n n -- n ) 0 FALLBACK ;CALLBACK

: SP-HT? ( u8 -- bool )
   dup $20 = swap $09 = or ;

\ Pinned class (Linux, Windows; the header says why): libcurl 8.24 and
\ the impersonating 8.23 join an obs-fold before the callback.
HB-TARGET-MACOS? 0= [if]
: HEADER-PUT ( str n -- n ) {: src:str state:n :}
   src state STATE-HEADERS@ VEC:APPEND
   src STR:LEN ;
[then]
\ System class (macOS): a release before 8.18 hands an obs-fold over as it
\ came, so the callback joins it.
HB-TARGET-MACOS? [if]
\ The bytes ending a block's last line: 2 for CRLF, 1 for LF, else 0.
: EOL-LEN ( str -- n ) {: s:str :}
   s STR:LEN {: len:n :}
   len 0= if 0 exit then
   s STR:DATA len 1- + c@ $0A <> if 0 exit then
   len 1 = if 1 exit then
   s STR:DATA len 2 - + c@ $0D = if 2 else 1 then ;

\ An obs-fold: a piece led by SP or HT after a line that is not empty.
: FOLD? ( str str -- bool ) {: piece:str block:str :}
   piece STR:LEN 0= if false exit then
   piece STR:DATA c@ SP-HT? 0= if false exit then
   block STR:LEN block EOL-LEN - {: end:n :}
   end 0 > if block STR:DATA end 1- + c@ $0A <> else false then ;

\ Joins an obs-fold to the field line ending the capture with one SP, as
\ libcurl 8.18 and later do before the callback; a blank one adds nothing.
: UNFOLD ( str ^VEC:vector<u8> -- ) {: piece:str v:^ :}
   v VEC:BYTES {: block:str :}
   block EOL-LEN {: eol:n :}
   block STR:LEN eol -
   begin dup 0 > if block STR:DATA over 1- + c@ SP-HT? else false then
   while 1- repeat
   v swap VEC:RESIZE-N
   piece STR:TRIM {: more:str :}
   more STR:LEN 0<> if s"  " v VEC:APPEND more v VEC:APPEND then
   s\" \r\n" 2 eol - eol STR:SLICE v VEC:APPEND ;

: HEADER-PUT ( str n -- n ) {: src:str state:n :}
   state STATE-HEADERS@ {: v:^ :}
   src v VEC:BYTES FOLD? if src v UNFOLD else src v VEC:APPEND then
   src STR:LEN ;
[then]

: HEADER-TAKE ( ^u8 n n n -- n ) {: src:^ size:n count:n state:n :}
   [: src size count * >str state HEADER-PUT ;] catch 0= if exit then
   drop 0 ;



60 constant DEAD-SECONDS                  \ keepalive period, unacknowledged-data limit
0 constant SOCKOPT-OK                     \ CURL_SOCKOPT_OK
1 constant SOCKOPT-ERROR                  \ CURL_SOCKOPT_ERROR
2 constant AF-INET
1 constant SOCK-STREAM
15 constant SOCK-TYPE                     \ the bits below SOCK_CLOEXEC and SOCK_NONBLOCK

: IP? ( n -- bool ) {: family:n :}
   family AF-INET = family OS-SOCKET:AF-INET6 = or ;


\ `: ` and the host's text for errno e; nothing for 0, no host reason.
: CAUSE+ ( n -- ) {: e:n :}
   e 0 <> if s" : " LOG:TEXT+ e FS:ERRNO$ LOG:TEXT+ then ;


: SOCKET-FAILED ( n n str -- n ) {: fd:n e:n call:str :}
   LOG:ERROR s" curl" LOG:LINE
   call LOG:TEXT+ s"  failed on socket " LOG:TEXT+ fd LOG:INT+
   s" , so libcurl fails its connection" LOG:TEXT+
   e CAUSE+ LOG:;LINE SOCKOPT-ERROR ;


: LIMIT-SET ( n -- n ) {: fd:n :}
   DEAD-SECONDS OS-SOCKET:DROP-AFTER OPTION-CELL LE:U32!
   fd OS-SOCKET:IPPROTO-TCP OS-SOCKET:DROP-OPTION OPTION-CELL 4 >str OS-SOCKET:OPTION!
   0= if SOCKOPT-OK exit then
   fd OS-SOCKET:ERRNO s" setsockopt" SOCKET-FAILED ;


\ int sockopt(void *easy, curl_socket_t fd, curlsocktype) on each socket
\ OPEN-SOCKET made, before libcurl connects it; CURL_SOCKOPT_ERROR fails it.
\ Its fd is a 64-bit SOCKET on Windows, a C int elsewhere.
HB-TARGET-WINDOWS? [if]
CALLBACK: SOCKET-SETUP ( n n i32 -- i32 ) SOCKOPT-ERROR FALLBACK ;CALLBACK
[then]
HB-TARGET-WINDOWS? 0= [if]
CALLBACK: SOCKET-SETUP ( n i32 i32 -- i32 ) SOCKOPT-ERROR FALLBACK ;CALLBACK
[then]

\ Keeps the connection's id, a failed one's too.
: SOCKET-CONNECTION ( n n n -- n ) 2drop CONNECTION-READ SOCKOPT-OK ;
' SOCKET-CONNECTION SOCKET-SETUP-BODY !

\ curl_socket_t opensocket(void *easy, curlsocktype, struct curl_sockaddr *).
\ CURL_SOCKET_BAD, -1, makes libcurl try its next address; a throw answers it.
CALLBACK: OPEN-SOCKET ( n n ^u8 -- n ) -1 FALLBACK ;CALLBACK


\ A NAT may drop a flow idle for minutes and tell neither end; a probe after
\ DEAD-SECONDS idle keeps it alive. Unanswered, Linux ends the connection one
\ probe later (TCP_USER_TIMEOUT), Darwin TCP_KEEPCNT probes later.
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

\ libcurl names an ended transfer's connection only once no other uses it, so
\ its id is read here; the cookie scan starts afresh as each request starts.
: REQUEST-START ( n -- ) {: easy:n :}
   easy CONNECTION-READ
   easy STATE-GET {: state:n :}
   0 state S.COOKIES STATE-FIELD LE:U64!
   0 state S.SCAN STATE-FIELD LE:U64! ;

: PREREQ-SEEN ( n n n n n -- n ) 2drop 2drop REQUEST-START 0 ;
' PREREQ-SEEN PREREQ-BODY !


\ A machine over a request's outgoing header bytes, which libcurl hands in any
\ pieces: 0 to 6 bytes of "cookie:" matched at a line's start, else one below.
7 constant SCAN-GAP     \ in a Cookie line, before a pair's first byte
8 constant SCAN-PAIR    \ in a Cookie line, inside a pair counted
9 constant SCAN-OTHER   \ in another line

: COOKIE-NAME$ ( -- str ) s" cookie:" ;

: SCAN-NAME ( n u8 n -- n n ) {: count:n b:u8 k:n :}
   count
   b $0A = if 0 exit then
   b $0D = k 0= and if 0 exit then
   b STR:ASCII-LOWER COOKIE-NAME$ STR:DATA k + c@ <> if
      SCAN-OTHER exit
   then
   k 1+ dup COOKIE-NAME$ STR:LEN = if drop SCAN-GAP then ;

: SCAN-VALUE ( n u8 n -- n n ) {: count:n b:u8 state:n :}
   b $0A = if count 0 exit then
   b [char] ; = if count SCAN-GAP exit then
   state SCAN-PAIR = if count SCAN-PAIR exit then
   b SP-HT? b $0D = or if count SCAN-GAP exit then
   count 1+ SCAN-PAIR ;

: SCAN-BYTE ( n n u8 -- n n ) {: count:n state:n b:u8 :}
   state SCAN-GAP < if count b state SCAN-NAME exit then
   state SCAN-OTHER = if
      count b $0A = if 0 else SCAN-OTHER then exit
   then
   count b state SCAN-VALUE ;

: COOKIE-SCAN ( str n -- ) {: piece:str rec:n :}
   rec S.COOKIES STATE-FIELD LE:U64@
   rec S.SCAN STATE-FIELD LE:U64@
   piece STR:LEN 0 ?do piece STR:DATA i + c@ SCAN-BYTE loop
   rec S.SCAN STATE-FIELD LE:U64!
   rec S.COOKIES STATE-FIELD LE:U64! ;

\ int debug(CURL *, curl_infotype, char *, size_t, void *easy) for each
\ piece a verbose handle logs; only its request header lines are read, and
\ no cookie value is kept. libcurl ignores the answer.
CALLBACK: DEBUG-PIECE ( n i32 str n -- i32 ) 0 FALLBACK ;CALLBACK

\ Only SENT-COOKIES reads the count, on an idle handle.
: DEBUG-SEEN ( n n str n -- n ) {: raw:n kind:n piece:str easy:n :}
   kind HEADER-OUT = if piece easy STATE-GET COOKIE-SCAN then 0 ;
' DEBUG-SEEN DEBUG-PIECE-BODY !


\ size_t read(char *, size_t, size_t, void *state): the borrowed body's next
\ bytes. $10000000, CURL_READFUNC_ABORT, ends the transfer.
CALLBACK: BODY-READ ( ^u8 n n n -- n ) $10000000 FALLBACK ;CALLBACK

\ int seek(void *state, curl_off_t offset, int origin), when libcurl sends the
\ body again; it seeks only from the body's start. 1 fails the transfer.
CALLBACK: BODY-SEEK ( n n i32 -- i32 ) 1 FALLBACK ;CALLBACK

EXPORT BASE64:ENCODE-LEN

\ The bytes sent of a text, as its padded base64 when coded.
: TEXT-LEN ( str bool -- n ) {: t:str coded:bool :}
   t STR:LEN coded if ENCODE-LEN then ;

\ The bytes of t from offset at, at most room, copied to out; how many.
: PLAIN-COPY ( str n ^u8 n -- n ) {: t:str at:n out:^ room:n :}
   room t STR:LEN at - min {: k:n :}
   t STR:DATA at + out k BYTE-COPY
   k ;

\ The bytes of at most k groups of three of t, from group g.
: GROUPS$ ( str n n -- str ) {: t:str g:n k:n :}
   g 3 * {: from:n :}
   t STR:DATA from +  k 3 * t STR:LEN from - min >str ;

\ PLAIN-COPY of t's base64: whole groups are encoded at out, and one that at or
\ room cuts in S.GROUP.
: CODED-COPY ( str n ^u8 n n -- n )
   {: t:str at:n out:^ room:n state:n :}
   at 4 /mod {: cut:n g:n :}
   cut 0= room 4 >= and if
      t g room 4 / GROUPS$ out room SPAN:MAKE BASE64:ENCODE exit
   then
   state S.GROUP STATE-FIELD {: cell:^ :}
   t g 1 GROUPS$ cell 4 SPAN:MAKE BASE64:ENCODE {: u:n :}
   cell u >str cut out room PLAIN-COPY ;

\ One text's part of a read: put bytes of room are filled, and the next lies at
\ offset at of what is sent of text idx, or past its end.
: TEXT-TAKE-STEP ( n n n n ^u8 n -- n n n )
   {: idx:n at:n put:n state:n dst:^ room:n :}
   state BODY-TEXTS @ idx VEC:AT @ {: t:str :}
   state BODY-CODED @ idx VEC:AT @ {: coded:bool :}
   t coded TEXT-LEN {: len:n :}
   at len >= if idx 1+ at len - put exit then
   t at dst put + room put -
   coded if state CODED-COPY else PLAIN-COPY then {: k:n :}
   idx at k + put k + ;

: TEXTS-READ ( ^u8 n n -- n ) {: dst:^ room:n state:n :}
   state BODY-TEXTS @ {: v:^ :}
   state S.TEXT STATE-FIELD LE:U64@
   state S.TEXT-AT STATE-FIELD LE:U64@
   0
   begin {: idx:n at:n put:n :} idx at put
      idx v VEC:COUNT < put room < and
   while state dst room TEXT-TAKE-STEP repeat
   {: idx:n at:n put:n :}
   idx state S.TEXT STATE-FIELD LE:U64!
   at state S.TEXT-AT STATE-FIELD LE:U64!
   put ;

: READ-BODY ( ^u8 n n n -- n ) {: dst:^ size:n count:n state:n :}
   dst size count * state TEXTS-READ ;
' READ-BODY BODY-READ-BODY !

: SEEK-BODY ( n n n -- n ) {: state:n offset:n origin:n :}
   offset state TEXTS-FROM  0 ;
' SEEK-BODY BODY-SEEK-BODY !


\ The bytes libcurl gathers before each send, its least: a transfer keeps a
\ buffer of this size from its request to its end.
16384 constant UPLOAD-BYTES

\ No signals inside a tasked engine. OPEN-SOCKET takes a dead connection out of
\ the pool. TLS, the handle's and its proxy's, checks no revocation on any
\ target, as libcurl on OpenSSL never does; Schannel otherwise would.
\ Verbose, the handle logs to DEBUG-PIECE, never to stderr. A socks5 greeting
\ offers user/password, not libcurl's default GSS-API too, which a libcurl
\ built with GSS-API or SSPI, as Windows' is, would answer with the logged-on
\ user's Kerberos credentials.
: DEFAULTS ( n -- n ) {: easy:n :}
   easy OPT-NO-SIGNAL 1 SETOPT-NUM dup CURLE-OK <> if exit then drop
   easy OPT-SOCKS5-AUTH AUTH-BASIC SETOPT-NUM dup CURLE-OK <> if exit then drop
   easy OPT-SSL-OPTIONS SSL-NO-REVOKE SETOPT-NUM dup CURLE-OK <> if exit then drop
   easy OPT-PROXY-SSL-OPTIONS SSL-NO-REVOKE SETOPT-NUM
   dup CURLE-OK <> if exit then drop
   easy OPT-NO-CONNECT-HEADERS 1 SETOPT-NUM dup CURLE-OK <> if exit then drop
   easy OPT-UPLOAD-BUFFER UPLOAD-BYTES SETOPT-NUM
   dup CURLE-OK <> if exit then drop
   easy KEEPALIVE dup CURLE-OK <> if exit then drop
   easy SOCKET-SETUP OPT-SOCKOPT OPT-SOCKOPT-DATA CB-SINK
   dup CURLE-OK <> if exit then drop
   easy OPEN-SOCKET OPT-OPEN-SOCKET OPT-OPEN-SOCKET-DATA CB-SINK
   dup CURLE-OK <> if exit then drop
   easy OPT-HEADER-FUNCTION
   HEADER-WRITE TASK:CALLER-CONTEXT FFI-CB:ENTRY SETOPT-NUM
   dup CURLE-OK <> if exit then drop
   easy PREREQ OPT-PREREQ OPT-PREREQ-DATA CB-SINK
   dup CURLE-OK <> if exit then drop
   easy DEBUG-PIECE OPT-DEBUG OPT-DEBUG-DATA CB-SINK
   dup CURLE-OK <> if exit then drop
   easy OPT-VERBOSE 1 SETOPT-NUM dup CURLE-OK <> if exit then drop
   easy SCHEMES ;


\ default_headers 1: the browser's own header lines go out, and a caller's line
\ (HEADER+, AGENT!) goes in place of the one of its name.
: IMPERSONATE-CALL ( n str SPAN:span<u8> -- n ) {: easy:n target:str copy :}
   easy >EASY target copy FFI:CSTR 1 IMPERSONATE:EASY-IMPERSONATE ;

: TARGET-APPLY ( n ^VEC:vector<u8> -- n ) {: easy:n v:^ :}
   v VEC:BYTES {: target:str :}
   easy target target STR:LEN TEXT-ROOM
   [: MEM:ALLOCATION>SPAN IMPERSONATE-CALL ;] MEM:WITH-BYTES ;

\ The browser's Accept-Encoding line goes out, so the handle decodes what it
\ asked for: "" turns libcurl's decoding on, and beside the browser's line
\ libcurl sends none of its own.
: DECODING ( n -- n ) {: easy:n :}
   easy OPT-ACCEPT-ENCODING s" " 0 TEXT-ROOM
   [: MEM:ALLOCATION>SPAN TEXT-SETOPT ;] MEM:WITH-BYTES ;

\ A target that turns ECH on holds the ClientHello until the host's DNS HTTPS
\ record is answered; GREASE, a browser's ECH without a record, waits for none.
: ECH-GREASE ( n -- n ) {: easy:n :}
   s" grease" {: text:str :}
   easy OPT-ECH text text STR:LEN TEXT-ROOM
   [: MEM:ALLOCATION>SPAN TEXT-SETOPT ;] MEM:WITH-BYTES ;

\ An impersonating handle's browser options, set after DEFAULTS so that each
\ option both set is the browser's.
: IMPERSONATE-APPLY ( n -- n ) {: easy:n :}
   easy IMPERSONATING? 0= if CURLE-OK exit then
   easy STATE-GET STATE-TARGET @ MATCH nullable
      none OF E-STATE throw ENDOF
      some OF easy swap TARGET-APPLY ENDOF
   ;MATCH dup CURLE-OK <> if exit then drop
   easy ECH-GREASE dup CURLE-OK <> if exit then drop
   easy DECODING ;


\ The handle finds its record, and libcurl writes its message there.
: STATE-ATTACH ( n n -- n ) {: easy:n state:n :}
   easy OPT-PRIVATE state SETOPT-NUM dup CURLE-OK <> if exit then drop
   easy OPT-ERROR-BUFFER state S.CAUSE STATE-FIELD SETOPT-SPAN ;


: STATE-BIND ( n n option<str> -- n ) {: easy:n state:n target:option<str> :}
   easy state STATE-ATTACH dup CURLE-OK <> if exit then drop
   target MATCH option
      none OF CURLE-OK exit ENDOF
      some OF state swap TARGET-KEEP ENDOF
   ;MATCH
   easy IMPERSONATE-APPLY ;


: INIT-FAILED ( n n -- init-result ) {: easy:n rc:n :}
   easy EASY-CLEANUP rc >CODE CURL-INIT--RESULT:FAILED ;


\ A new CURL* made a handle, or cleaned up when that fails; an impersonating
\ one's browser target is some.
: HANDLE-OPEN ( n option<str> -- init-result ) {: easy:n target:option<str> :}
   [: easy DEFAULTS ;] catch dup 0<> if nip easy EASY-CLEANUP throw then drop
   dup CURLE-OK <> if easy swap INIT-FAILED exit then drop
   [: STATE-NEW ;] catch 0<> if
      drop easy CURLE-OUT-OF-MEMORY INIT-FAILED exit
   then
   {: state:n :}
   -1 state STATE-CONNECTION!
   [: easy state target STATE-BIND ;] catch dup 0<> if
      nip easy EASY-CLEANUP state STATE-DESTROY throw
   then drop
   dup CURLE-OK <> if easy swap INIT-FAILED state STATE-DESTROY exit then drop
   easy >BYTES NULLABLE:SOME >HANDLE CURL-INIT--RESULT:READY ;

public

: INIT ( -- init-result )
   GLOBAL-READY dup CURLE-OK <> if >CODE CURL-INIT--RESULT:FAILED exit then drop
   LIBCURL:EASY-INIT dup 0= if
      drop CURLE-FAILED-INIT >CODE CURL-INIT--RESULT:FAILED exit
   then
   OPTION:NONE HANDLE-OPEN ;


\ A handle as INIT makes, from libcurl-impersonate, whose every request,
\ after RESET too, presents the TLS ClientHello, HTTP/2 settings and header
\ lines of the browser the target names, as curl_easy_impersonate spells it
\ ("chrome154"). An unknown target fails as libcurl's 43; a host without the
\ library throws E-FFI-DLOPEN, the loader's report on stderr at the first call,
\ and, on a pinned target, one whose library is not the version pinned throws
\ E-VERSION.
: IMPERSONATE-INIT ( str -- init-result ) {: target:str :}
   target STR:LEN 1 AT-LEAST
   IMPERSONATE-READY dup CURLE-OK <> if
      >CODE CURL-INIT--RESULT:FAILED exit
   then drop
   IMPERSONATE:EASY-INIT dup 0= if
      drop CURLE-FAILED-INIT >CODE CURL-INIT--RESULT:FAILED exit
   then
   >IMPERSONATING target OPTION:SOME HANDLE-OPEN ;


: URL! ( handle str -- status ) {: subject:handle text:str :}
   text STR:LEN 1 AT-LEAST
   subject OPT-URL text SET-TEXT-RAW
   [: subject NOPROXY! ;] OK-THEN CODE>STATUS ;


\ An empty proxy disables proxies, including those named by the environment.
: PROXY! ( handle str -- status )
   {: subject:handle text:str :}
   subject OPT-PROXY text SET-TEXT ;


\ The proxy's credentials, from its URL's user information, go out only once
\ a 407 on the handle has asked for them, in the strongest scheme it offers
\ that libcurl supports, and from then on unasked in every CONNECT or request
\ to the proxy until RESET or a PROXY! of other text, "" included. Without
\ this, and after RESET, libcurl sends them as Basic with the first request or
\ CONNECT.
: PROXY-AUTH-ANY! ( handle -- status ) {: subject:handle :}
   subject OPT-PROXY-AUTH AUTH-ANY SET-NUM-RAW CODE>STATUS ;


\ The hosts no proxy carries the handle's requests to, in CURLOPT_NOPROXY's
\ form, in place of no_proxy and NO_PROXY until RESET; loopback stays on the
\ list, and an empty text names no other host.
: NO-PROXY! ( handle str -- status ) {: subject:handle list:str :}
   subject HANDLE-CELL STATE-GET {: state:n :}
   list TEXT-COPY {: v:^ :}
   state STATE-NOPROXY SLOT-DROP
   v NULLABLE:SOME state STATE-NOPROXY !
   subject NOPROXY! CODE>STATUS ;


\ Set again, the new name replaces the one before, as a HEADER+ line cannot be;
\ a User-Agent line added with HEADER+ is sent in its place.
: AGENT! ( handle str -- status )
   {: subject:handle text:str :}
   text STR:LEN 1 AT-LEAST
   text ONE-LINE
   subject OPT-AGENT text SET-TEXT ;


\ PEM certificates the handle's later requests and their redirects trust beside
\ libcurl's default bundle; on Windows they alone are trusted, as Schannel makes
\ a CA blob the exclusive root. Set again they replace, an empty text removes
\ them.
: CA! ( handle str -- status ) OPT-CA-BLOB swap CA-SET ;


\ PEM certificates trusted for the TLS of an https:// proxy, as CA! trusts
\ them for the origin's: beside libcurl's default bundle, alone on Windows;
\ set again they replace, an empty text removes them. CA! does not reach the
\ proxy, nor this the origin.
: PROXY-CA! ( handle str -- status ) OPT-PROXY-CA-BLOB swap CA-SET ;


\ libcurl picks GET by default and POST once BODY! has been used. METHOD!
\ overrides the verb without changing anything else about the request, and the
\ override is sent on every request, redirected ones included: METHOD! "POST"
\ stays POST across a 302 or 303. A POST that should follow 302 or 303 as GET
\ uses BODY! alone.
: METHOD! ( handle ^u8 n -- status ) {: subject:handle text u:n :}
   u 1 AT-LEAST
   subject OPT-METHOD text u >str SET-TEXT ;


\ Plain GET again: drops the body, its Content-Length and type, and METHOD!'s
\ verb (a null CURLOPT_CUSTOMREQUEST); HEADER+ lines and other options stay.
: GET! ( handle -- status ) {: subject:handle :}
   subject HANDLE-CELL STATE-GET S.TYPE FIELD-RELEASE
   subject OPT-HTTPGET 1 SET-NUM-RAW dup CURLE-OK <> if CODE>STATUS exit then drop
   subject false BODY-SET!
   subject OPT-METHOD 0 SET-NUM-RAW CODE>STATUS ;


: HEADER+ ( handle str -- status ) {: subject:handle text:str :}
   text STR:LEN 1 AT-LEAST
   text ONE-LINE
   subject HANDLE-CELL text HEADER-APPEND ;


\ The span is borrowed for this call: libcurl copies the body out of it, and its
\ declared length is set first because the copy reads that length.
: BODY! ( handle str -- status ) {: subject:handle bytes:str :}
   subject bytes STR:LEN BODY-LEN! dup CURLE-OK <> if CODE>STATUS exit then drop
   subject true BODY-SET!
   subject HANDLE-CELL OPT-COPY-BODY bytes STR:DATA SETOPT-SPAN CODE>STATUS ;


\ The Content-Type line of the body the handle's requests send, replacing
\ libcurl's form type; a HEADER+ Content-Type line is sent beside it.
: TYPE! ( handle str -- status ) {: subject:handle media:str :}
   media STR:LEN 1 AT-LEAST
   media ONE-LINE
   subject HANDLE-CELL STATE-GET {: state:n :}
   media TYPE-LINE {: line:n :}
   line 0= if OUT-OF-MEMORY exit then
   state S.TYPE FIELD-RELEASE
   line state S.TYPE STATE-FIELD LE:U64!
   CURL-STATUS:OK ;


\ No copy: each transfer the handle runs before RESET or a new body reads these
\ bytes, so none changes or frees them in flight, not even a task's cleanup.
: BORROW-BODY! ( handle str -- status ) {: subject:handle bytes:str :}
   subject bytes STR:LEN BODY-LEN! dup CURLE-OK <> if CODE>STATUS exit then drop
   subject true BODY-SET!
   subject HANDLE-CELL OPT-BODY bytes STR:DATA SETOPT-SPAN CODE>STATUS ;


private

\ The bytes sent of the texts, each as base64 where the second vector is true.
: TEXTS-LEN ( ^VEC:vector<str> ^VEC:vector<bool> -- n )
   {: v:^ coded:^ :}
   0 v VEC:COUNT 0 ?do
      v i VEC:AT @ coded i VEC:AT @ TEXT-LEN +
   loop ;

: CB-SET ( n FFI-CB:callback n -- n ) {: easy:n cb opt:n :}
   easy opt cb TASK:CALLER-CONTEXT FFI-CB:ENTRY SETOPT-NUM ;

\ A POST reads its body through the read callback only while no
\ CURLOPT_POSTFIELDS is set, so BODY!'s or BORROW-BODY!'s bytes, set later, are
\ sent in the texts' place.
: TEXTS-SINK ( n n -- n ) {: easy:n state:n :}
   easy OPT-BODY 0 SETOPT-NUM
   [: easy BODY-READ OPT-READ-FUNCTION CB-SET ;] OK-THEN
   [: easy OPT-READ-DATA state SETOPT-NUM ;] OK-THEN
   [: easy BODY-SEEK OPT-SEEK-FUNCTION CB-SET ;] OK-THEN
   [: easy OPT-SEEK-DATA state SETOPT-NUM ;] OK-THEN ;

\ BORROW-BODY! of the texts one after another, each as its base64 where coded is
\ true; both vectors are borrowed as long as the texts are.
: BORROW-PARTS! ( handle ^VEC:vector<str> ^VEC:vector<bool> -- status )
   {: subject:handle texts:^ coded:^ :}
   subject texts coded TEXTS-LEN BODY-LEN! dup CURLE-OK <> if CODE>STATUS exit then drop
   subject true BODY-SET!
   subject HANDLE-CELL {: easy:n :}
   easy STATE-GET {: state:n :}
   texts state BODY-TEXTS !
   coded state BODY-CODED !
   0 state TEXTS-FROM
   easy state TEXTS-SINK CODE>STATUS ;

public


\ Cookies read at request time. An empty path starts the cookie engine with no
\ stored cookies, which is libcurl's own spelling for "keep session cookies".
: COOKIE-FILE! ( handle str -- status ) {: subject:handle path:str :}
   subject OPT-COOKIE-FILE path SET-TEXT ;


\ Cookies written back when the handle is cleaned up.
: COOKIE-JAR! ( handle str -- status ) {: subject:handle path:str :}
   path STR:LEN 1 AT-LEAST
   subject OPT-COOKIE-JAR path SET-TEXT ;


\ Hands one cookie to the handle's engine, starting it if need be: a line as
\ COOKIES+ appends it, without its LF, or a "Set-Cookie:" header line.
: COOKIE+ ( handle str -- status ) {: subject:handle line:str :}
   line STR:LEN 1 AT-LEAST
   line ONE-LINE
   line COOKIE-COMMAND? if E-OPERAND throw then
   subject OPT-COOKIE-LIST line SET-TEXT ;


\ The whole transfer's limit, not one read's; a negative window, or one whose
\ deadline no cell holds, sets none. A window longer than the linked libcurl
\ holds ends at libcurl's own limit.
: TIMEOUT! ( handle ms -- status ) {: subject:handle limit:ms :}
   limit TIME:DEADLINE MEM-MAX-N = if 0 else limit LIBCURL-MS MAX-TIMEOUT min then
   {: raw:n :}
   subject OPT-TIMEOUT-MS raw SET-NUM-RAW CODE>STATUS ;


\ Ends a connect (DNS, TCP, TLS) past ms. A negative window sets MAX-TIMEOUT,
\ since libcurl's 0 is its 300 s default.
: CONNECT-TIMEOUT! ( handle ms -- status ) {: subject:handle limit:ms :}
   limit MS>N 0 < if MAX-TIMEOUT else limit LIBCURL-MS MAX-TIMEOUT min then
   {: raw:n :}
   subject OPT-CONNECT-MS raw SET-NUM-RAW CODE>STATUS ;


\ Ends a transfer under `rate` bytes a second for `seconds` s, and a connect
\ (DNS, TCP, TLS) past `seconds`; zero in either restores libcurl's defaults.
\ `seconds` is at most MAX-TIMEOUT / 1000, so its connect ms fit a C long.
: LOW-SPEED! ( handle n n -- status ) {: subject:handle rate:n seconds:n :}
   rate 0 MAX-TIMEOUT WITHIN-RANGE
   seconds 0 MAX-TIMEOUT 1000 / WITHIN-RANGE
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


\ Offers every encoding libcurl decodes. A paused transfer's decoded rest of
\ the current read waits in libcurl, which fails the transfer past 64 MiB.
: COMPRESSED! ( handle -- status ) {: subject:handle :}
   subject OPT-ACCEPT-ENCODING s" " SET-TEXT ;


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
   family OS-SOCKET:AF-INET6 = if at 24 + 16 >str exit then
   at 0 >str ;


\ libcurl's own opener's socket, under PUBLIC-ONLY! for a public address only;
\ TCP ends once data waits DEAD-SECONDS unacked or, on Linux, unsent.
\ Pinned class (Linux, Windows; the header says why): a rejection marks
\ the connections the transfer has made, for REJECTED-RC.
HB-TARGET-MACOS? 0= [if]
: SOCKET-MAKE ( n n ^u8 -- n ) nip {: easy:n at :}
   easy STATE-GET {: state:n :}
   state STATE-PUBLIC@ 0<> if
      at SOCKADDR-BYTES PUBLIC-ADDRESS? 0= if
         easy CONNECTS-NOW 1+ state STATE-REJECTED! -1 exit
      then
   then
   at LE:U32@ {: family:n :}
   at 4 + LE:U32@ {: kind:n :}
   family kind at 8 + LE:U32@ OS-SOCKET:SOCKET {: fd:n :}
   fd 0< if fd exit then
   family IP? kind SOCK-TYPE and SOCK-STREAM = and 0= if fd exit then
   fd LIMIT-SET SOCKOPT-OK = if fd exit then
   fd OS-SOCKET:CLOSE drop -1 ;
[then]
\ System class (macOS): a rejection marks the transfer.
HB-TARGET-MACOS? [if]
: SOCKET-MAKE ( n n ^u8 -- n ) nip {: easy:n at :}
   easy STATE-GET {: state:n :}
   state STATE-PUBLIC@ 0<> if
      at SOCKADDR-BYTES PUBLIC-ADDRESS? 0= if
         1 state STATE-REJECTED! -1 exit
      then
   then
   at LE:U32@ {: family:n :}
   at 4 + LE:U32@ {: kind:n :}
   family kind at 8 + LE:U32@ OS-SOCKET:SOCKET {: fd:n :}
   fd 0< if fd exit then
   family IP? kind SOCK-TYPE and SOCK-STREAM = and 0= if fd exit then
   fd LIMIT-SET SOCKOPT-OK = if fd exit then
   fd OS-SOCKET:CLOSE drop -1 ;
[then]
' SOCKET-MAKE OPEN-SOCKET-BODY !


: HTTPS-ONLY ( n -- n ) {: easy:n :}
   easy OPT-PROTOCOLS PROTO-HTTPS SETOPT-NUM dup CURLE-OK <> if exit then drop
   easy OPT-REDIR-PROTO PROTO-HTTPS SETOPT-NUM ;


\ An empty proxy is libcurl's way to take none.
: DIRECT ( handle -- n ) {: subject:handle :}
   subject HANDLE-CELL {: easy:n :}
   easy HTTPS-ONLY
   [: easy OPT-FOLLOW 0 SETOPT-NUM ;] OK-THEN
   [: subject OPT-PROXY s" " SET-TEXT-RAW ;] OK-THEN
   [: easy OPT-FRESH-CONNECT 1 SETOPT-NUM ;] OK-THEN ;

public

\ The file's header says what this guarantees.
: HTTPS-DIRECT! ( handle -- status ) DIRECT CODE>STATUS ;


\ The file's header says what this guarantees. A fresh connection is one
\ whose address was checked.
: PUBLIC-ONLY! ( handle -- status ) {: subject:handle :}
   subject DIRECT
   [: 1 subject HANDLE-CELL STATE-GET STATE-PUBLIC! CURLE-OK ;] OK-THEN
   CODE>STATUS ;


\ libcurl's static text for the code, never freed and valid for the process;
\ "Unknown error" for a code libcurl does not know. NOT-PUBLIC's is this file's.
: ERROR$ ( code -- str )
   CODE>N dup NOT-PUBLIC-RC = if drop s" Address not public" exit then
   LIBCURL:EASY-STRERROR dup ZLEN >str ;


private

\ The largest C int, the wait with no transfer in flight: every record change
\ wakes the poll, and libcurl shortens the wait for its own timers.
$7FFFFFFF constant POLL-MS
\ The longest wait while a transfer is in flight. libcurl sets a timer for
\ most of what it waits on, but not all: its TFTP code resends a lost request
\ only when perform runs, and curl_multi_timeout's manual says a -1 answer
\ still means perform must be called within a few seconds. libcurl's easy
\ interface waits at most a second too.
1000 constant TRANSFER-POLL-MS
\ Bounds a stream's memory.
$100000 constant STREAM-HOLD-BYTES
\ The room an idle stream's emptied vector keeps, which a piece of text fits.
4096 constant STREAM-KEPT-BYTES

0 constant CURLM-OK
1 constant MSG-DONE                       \ CURLMSG_DONE
42 constant CURLE-ABORTED                 \ CURLE_ABORTED_BY_CALLBACK
0 constant CURLPAUSE-CONT

\ struct CURLMsg {int msg; CURL *easy_handle; union {void *whatever; CURLcode
\ result;} data;}, on AArch64 with its int padded.
$00 constant MSG.KIND
$08 constant MSG.EASY
$10 constant MSG.RESULT
$18 constant MSG-BYTES

\ Every move is made under the facility below; the submitter moves FREE ->
\ CLAIMING on the entry POOL:CLAIM answered it.
0 constant STATE-FREE                     \ no submitter holds this entry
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

STRUCTURE record DERIVE addr
   FIELD state n
   FIELD easy n
   FIELD cap n                      \ the limit, or the armed span's length
   FIELD added n                    \ the handle is in the multi handle
   FIELD kind n
   FIELD status n
   FIELD len n                      \ a whole body's bytes appended
   FIELD code n
   FIELD mode n
   FIELD request n
   FIELD offset n
   FIELD body n                     \ a streamed body's vector
   FIELD delivered n
   FIELD piece-ns n                 \ the loop's TIME:MONO-NS at its last append
   FIELD chunk-ns n                 \ piece-ns as the loop copied the chunk
   FIELD taken-ns n                 \ chunk-ns of the owner's last take
   FIELD paused n                   \ the pace machine: 0 flowing, 1 held
   FIELD owner n                    \ the TCB pointer
   FIELD target n                   \ the span NEXT-ARM armed
   FIELD vec n                      \ a whole body's vector
   FIELD window n                   \ a WINDOW- state
   FIELD wanted n                   \ the room a full window waits for
   FIELD throw n                    \ what the callback's append threw
   FIELD text n                     \ the text it stated, a vector or none
   FIELD private n                  \ the handle's state record
   FIELD next n                     \ the owner's next record's number plus one, or 0
   FIELD prev n                     \ the owner's record before it, likewise
   FIELD list n                     \ the owner's OWN-FIRST while listed, else none
;STRUCTURE

\ One record per transfer, in cells the loop reads with atomic@ and atomic!: an
\ entry of CURL-RECS, whose number stays its while it is held. A fresh entry
\ is zero, which is STATE-FREE.
TYPED-VARIABLE CURL-RECS POOL:pool<record> SCRATCH-ONLY

\ The records this task owns, from CLAIMED until released or abandoned, are a
\ list through RECORD-NEXT and RECORD-PREV, kept under CURL-LOCK; this is its
\ first record's number plus one, or 0. OWNER-END walks it, so a task's end
\ costs its own records, never the table's.
TASK:+USER OWN-FIRST n

\ Each held record's number by its handle, under CURL-LOCK. Made at the first
\ claim, it lasts the process, as CURL-RECS does.
PTR-VARIABLE CURL-INDEX
CELL SCRATCH-BUFFER: FIND-KEY                     \ REC-FIND's key, under CURL-LOCK

CELL BUFFER: COUNT-CELL
MSG-BYTES BUFFER: MSG-BUF

variable MULTI-CELL                       \ the CURLM* the loop drives
variable IN-FLIGHT                        \ the running handles both multi handles answered last
variable LOOP-LIVE                        \ atomic: a loop is running
variable STOP-FLAG                        \ atomic: the loop takes no new record and ends
variable LOOP-THROW                       \ what ended the loop, reported by LOOP-STOP
variable LOOP-MRC                         \ the CURLMcode the loop's own body ended on

\ libcurl-impersonate's CURLM* and the curl_waitfd array its descriptors are
\ read into, none until the loop adds an impersonating transfer; only the
\ loop task touches them, and LOOP-RELEASE once it ended.
variable IMPERSONATE-MULTI
TYPED-VARIABLE WAIT-FDS nullable<VEC:vector<u8>>
CELL BUFFER: TIMER-CELL

\ struct curl_waitfd {curl_socket_t fd; short events; short revents;}, its
\ socket a SOCKET on Windows.
HB-TARGET-WINDOWS? [if] 16 constant WAITFD-BYTES [then]
HB-TARGET-WINDOWS? 0= [if] 8 constant WAITFD-BYTES [then]
3 constant CURLM-OUT-OF-MEMORY            \ CURLM_OUT_OF_MEMORY
4 constant WAITFD.EVENTS                  \ off Windows, after the C int fd
6 constant WAITFD.REVENTS
1 constant CURL-WAIT-POLLIN               \ CURL_WAIT_POLLIN

\ Atomic: 1 from the loop's poll finding PROCESS:STOP-FD readable until the
\ main thread has answered; while it is 1 the poll leaves STOP-FD out, so a
\ descriptor that stays readable cannot spin the loop.
variable STOP-LATCH
\ The curl_waitfd that carries STOP-FD when no impersonating array does.
WAITFD-BYTES BUFFER: STOP-WAITFD



\ The record a callback's data cell names by address.
CAST: N>RECORD ( n -- ^record )

CAST: OWNER-SLOT ( ^n -- ^^n )
CAST: TARGET-SLOT ( ^n -- ^^u8 )
CAST: LIST-SLOT ( ^n -- ^nullable<n> )

: REC ( n -- ^record )
   CURL-RECS swap POOL:AT ;

: INDEX ( -- ^n ) CURL-INDEX @ ;

\ The record's index key: its RECORD-EASY cell, which holds the handle and
\ stays unchanged while the entry exists.
: REC-KEY ( n -- str )
   REC RECORD-EASY BYTE-VIEW CELL-BYTES >str ;


: REC-STATE@ ( n -- n )     REC RECORD-STATE atomic@ ;
: REC-EASY@ ( n -- n )      REC RECORD-EASY @ ;
: REC-CAP@ ( n -- n )       REC RECORD-CAP @ ;
: REC-MODE@ ( n -- n )      REC RECORD-MODE @ ;
: REC-TARGET@ ( n -- ^u8 ) REC RECORD-TARGET TARGET-SLOT @ ;
: REC-OWNER@ ( n -- ^n ) REC RECORD-OWNER OWNER-SLOT @ ;


: REC-TARGET! ( ^u8 n -- ) {: target idx:n :}
   target idx REC RECORD-TARGET TARGET-SLOT ! ;


: REC-STATE! ( n n -- ) {: state:n idx:n :}
   state idx REC RECORD-STATE atomic! ;


: WINDOW@ ( ^record -- n ) RECORD-WINDOW atomic@ ;

: WINDOW! ( n ^record -- ) {: w:n r:^ :}
   w r RECORD-WINDOW atomic! ;

: CLOSED? ( ^record -- bool ) WINDOW@ WINDOW-CLOSED = ;

: VEC@ ( ^record -- ^VEC:vector<u8> ) RECORD-VEC VEC-SLOT @ ;
: BODY@ ( ^record -- ^VEC:vector<u8> ) RECORD-BODY VEC-SLOT @ ;

: ROOM ( ^VEC:vector<u8> -- n ) dup VEC:CAP swap VEC:COUNT - ;


\ An open window onto v that takes at most limit bytes.
: WINDOW-INIT ( ^record n ^VEC:vector<u8> -- ) {: r:^ limit:n v:^ :}
   v r RECORD-VEC VEC-SLOT !
   limit r RECORD-CAP !
   0 r RECORD-LEN !
   0 r RECORD-WANTED !
   0 r RECORD-THROW !
   NULLABLE:NONE r RECORD-TEXT TEXT-SLOT !
   WINDOW-OPEN r WINDOW! ;


\ The record's text, which it no longer holds.
: TEXT-TAKE ( ^record -- nullable<VEC:vector<u8>> ) {: r:^ :}
   r RECORD-TEXT TEXT-SLOT @  NULLABLE:NONE r RECORD-TEXT TEXT-SLOT ! ;


\ The record's text deleted, if it holds one.
: TEXT-DROP ( ^record -- )
   TEXT-TAKE MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH ;


\ Under CURL-LOCK, which PIECE-BODY holds on the loop task: only the owner
\ moves a full window.
: WINDOW-WAIT ( ^record n -- n ) {: r:^ k:n :}
   k r RECORD-WANTED !
   WINDOW-FULL r WINDOW!
   r RECORD-OWNER OWNER-SLOT @ TASK:WAKE
   WRITE-PAUSE ;


\ An owner that left is never woken for room, and its vector never touched.
: GONE? ( ^record -- bool )
   RECORD-STATE atomic@ dup STATE-ABANDONED = swap STATE-LEAVING = or ;


\ The loop's record waits for room; PERFORM's grows the vector itself.
: WAITS? ( ^record n -- bool ) {: r:^ k:n :}
   r RECORD-MODE @ MODE-CALLER <>  k r VEC@ ROOM >  and ;


\ What libcurl hears back for the bytes of src: all of them, fewer when the
\ limit cuts them, which ends the transfer, or a pause until the block has
\ room.
: PIECE-PUT ( str ^record -- n ) {: src:str r:^ :}
   r GONE? if 0 exit then
   r WINDOW@ {: w:n :}
   w WINDOW-CLOSED = if 0 exit then
   w WINDOW-OPEN <> if WRITE-PAUSE exit then
   r RECORD-CAP @ r RECORD-LEN @ - src STR:LEN min {: k:n :}
   r k WAITS? if r k WINDOW-WAIT exit then
   src STR:DATA k >str r VEC@ VEC:APPEND
   r RECORD-LEN @ k + r RECORD-LEN !
   k src STR:LEN < if WINDOW-CLOSED r WINDOW! then
   k ;


\ size_t write(char *, size_t, size_t, void *record). A throw answers 0, ending
\ the transfer, and waits in the record with its text for the owner.
CALLBACK: PIECE-WRITE ( ^u8 n n n -- n ) 0 FALLBACK ;CALLBACK

\ A callback's throw, kept with its text in the record for the owner; called
\ first after the catch that took it.
: FAULT-KEEP ( n ^record -- ) {: code:n r:^ :}
   code REASON:KEEP {: why :}
   code r RECORD-THROW !
   r TEXT-DROP
   why r RECORD-TEXT TEXT-SLOT ! ;

: PIECE-TAKE ( ^u8 n n ^record -- n ) {: src:^ size:n count:n r:^ :}
   [: src size count * >str r PIECE-PUT ;] catch {: code:n :}
   code 0= if exit then
   drop code r FAULT-KEEP
   0 ;

\ The window, the owner's vector, the state and the wake are the owner's too.
: PIECE-BODY ( ^u8 n n n -- n ) {: src:^ size:n count:n data:n :}
   data N>RECORD {: r:^ :}
   [: src size count r PIECE-TAKE ;] SHARED ;
' PIECE-BODY PIECE-WRITE-BODY !


\ libcurl calls PIECE-WRITE on whichever task drives the handle.
: BODY-SINK ( n ^record -- n ) {: easy:n r:^ :}
   PIECE-WRITE TASK:CALLER-CONTEXT FFI-CB:ENTRY {: entry:n :}
   easy OPT-WRITE-FUNCTION entry SETOPT-NUM dup CURLE-OK <> if exit then drop
   easy OPT-WRITE-DATA r FFI:>CELL SETOPT-NUM ;


\ The pace machine's piece arriving, on the loop task.
: STREAM-PUT ( str ^record -- n ) {: src:str r:^ :}
   r BODY@ {: v:^ :}
   v VEC:COUNT STREAM-HOLD-BYTES >= if
      1 r RECORD-PAUSED !
      WRITE-PAUSE exit
   then
   \ The stamp precedes the bytes, so a reader that sees them sees their
   \ stamp's time at or before it.
   TIME:MONO-NS r RECORD-PIECE-NS !
   src v VEC:APPEND
   src STR:LEN ;


\ size_t write(char *, size_t, size_t, void *record). A throw answers 0, which
\ libcurl ends the transfer on with CURLE_WRITE_ERROR. It takes no lock: no
\ other task touches the vector or the pace while the handle is in the multi.
CALLBACK: STREAM-WRITE ( ^u8 n n n -- n ) 0 FALLBACK ;CALLBACK

: STREAM-BODY ( ^u8 n n n -- n ) {: src:^ size:n count:n data:n :}
   data N>RECORD {: r:^ :}
   [: src size count * >str r STREAM-PUT ;] catch 0= if exit then
   drop 0 ;
' STREAM-BODY STREAM-WRITE-BODY !


\ Pinned class (Linux, Windows; the header says why): libcurl 8.24 and the
\ impersonating 8.23 run again a handle whose transfer ended while paused.
HB-TARGET-MACOS? 0= [if]
: TRANSFER-SINK ( n n -- n ) {: easy:n state:n :}
   easy OPT-HEADER-DATA state SETOPT-NUM ;
[then]
\ System class (macOS): the pause limit's reset.
HB-TARGET-MACOS? [if]
\ libcurl 8.18 leaves a handle whose transfer ended while paused blocked, and
\ this limit's default unblocks it; releases after 8.18 fix it.
: TRANSFER-SINK ( n n -- n ) {: easy:n state:n :}
   easy OPT-MAX-RECV 0 SETOPT-NUM dup CURLE-OK <> if exit then drop
   easy OPT-HEADER-DATA state SETOPT-NUM ;
[then]


43 constant CURLE-BAD-ARGUMENT            \ CURLE_BAD_FUNCTION_ARGUMENT
6 constant MOPT-MAX-CONNECTS              \ CURLMOPT_MAXCONNECTS
\ A handle's CURLOPT_MAXCONNECTS, its default, which no word here changes and
\ no CURLINFO reads.
5 constant HANDLE-CONNECTS

\ Pinned class (Linux, Windows): the plain library resolves on a pool of
\ threads its multi handle owns. curl_multi_cleanup leaves a lookup still
\ running to end on its thread instead of joining it, so a halted transfer's
\ CLEANUP never waits out the lookup, and no lookup queues behind a stalled one:
\ the pool's limit is the largest a long holds on Windows, where it is 32
\ bits, as libcurl has no value for none. Both pinned builds take both
\ options, so their answers are dropped. libcurl-impersonate resolves with
\ c-ares, whose lookups end with their handle, and takes neither.
HB-TARGET-MACOS? 0= [if]
20 constant MOPT-RESOLVE-THREADS           \ CURLMOPT_RESOLVE_THREADS_MAX
21 constant MOPT-QUICK-EXIT                \ CURLMOPT_QUICK_EXIT
2147483647 constant RESOLVE-THREADS-MAX

: RESOLVER-SET ( n -- ) {: multi:n :}
   multi MOPT-QUICK-EXIT 1 LIBCURL:MULTI-SETOPT drop
   multi MOPT-RESOLVE-THREADS RESOLVE-THREADS-MAX LIBCURL:MULTI-SETOPT drop ;
[then]
\ System class (macOS): the system's libcurl may predate 8.20, which added
\ both options, and its cleanup joins a running lookup.
HB-TARGET-MACOS? [if]
: RESOLVER-SET ( n -- ) drop ;
[then]

\ PERFORM's multi handle, from the library that made the handle, lives in the
\ handle's state across PERFORMs, keeping connections and caches as libcurl's own.
: MULTI-OF ( n -- n )
   IMPERSONATING? if IMPERSONATE:MULTI-INIT exit then
   LIBCURL:MULTI-INIT dup 0<> if dup RESOLVER-SET then ;

\ curl_easy_perform gives its multi handle the handle's idle-connection limit
\ and ignores that call's answer.
: CONNECTS-SET ( n n -- ) {: easy:n multi:n :}
   multi MOPT-MAX-CONNECTS HANDLE-CONNECTS
   easy IMPERSONATING? if IMPERSONATE:MULTI-SETOPT drop exit then
   LIBCURL:MULTI-SETOPT drop ;

\ The handle's multi handle, made at its first PERFORM; 0 when none can be.
: OWN-MULTI ( n n -- n ) {: easy:n state:n :}
   state S.MULTI STATE-FIELD LE:U64@ dup 0<> if exit then drop
   easy MULTI-OF {: multi:n :}
   multi 0<> if easy multi CONNECTS-SET then
   multi state S.MULTI STATE-FIELD LE:U64!
   multi ;

: OWN-ADD ( n n -- n ) {: easy:n multi:n :}
   easy IMPERSONATING? if multi easy >EASY IMPERSONATE:MULTI-ADD exit then
   multi easy LIBCURL:MULTI-ADD ;

: OWN-REMOVE ( n n -- n ) {: easy:n multi:n :}
   easy IMPERSONATING? if multi easy >EASY IMPERSONATE:MULTI-REMOVE exit then
   multi easy LIBCURL:MULTI-REMOVE ;

: OWN-POLL ( n n -- n ) {: easy:n multi:n :}
   multi 0 0 TRANSFER-POLL-MS RUNNING-CELL
   easy IMPERSONATING? if IMPERSONATE:MULTI-POLL exit then
   LIBCURL:MULTI-POLL ;

\ RUNNING-CELL holds the transfers still running after it.
: OWN-RUN ( n n -- n ) {: easy:n multi:n :}
   multi RUNNING-CELL
   easy IMPERSONATING? if IMPERSONATE:MULTI-PERFORM exit then
   LIBCURL:MULTI-PERFORM ;

: OWN-MESSAGE ( n n -- n ) {: easy:n multi:n :}
   multi RUNNING-CELL
   easy IMPERSONATING? if IMPERSONATE:MULTI-INFO-READ exit then
   LIBCURL:MULTI-INFO-READ ;

\ The handle stays in its multi after a transfer: CURLINFO_ACTIVESOCKET finds
\ its connection only there, and curl_easy_reset there keeps the old method.
: OWN-DETACH ( n n -- ) {: easy:n state:n :}
   state S.MULTI STATE-FIELD LE:U64@ {: multi:n :}
   multi 0= if exit then
   easy multi OWN-REMOVE drop ;

: OWN-MULTI-FREE ( n n -- ) {: easy:n state:n :}
   easy state OWN-DETACH
   state S.MULTI STATE-FIELD LE:U64@ {: multi:n :}
   multi 0= if exit then
   easy IMPERSONATING? if multi IMPERSONATE:MULTI-CLEANUP drop exit then
   multi LIBCURL:MULTI-CLEANUP drop ;

\ A failed multi call's CURLcode, as curl_easy_perform answers it.
: MULTI>CURLE ( n -- n )
   CURLM-OUT-OF-MEMORY = if CURLE-OUT-OF-MEMORY else CURLE-BAD-ARGUMENT then ;

\ curl_easy_perform's loop, which also ends at a halt pending after a poll of at
\ most TRANSFER-POLL-MS (CURLE_ABORTED_BY_CALLBACK); true once the transfer ended.
: OWN-LOOP ( n n -- n bool ) {: easy:n multi:n :}
   begin
      easy multi OWN-POLL dup CURLM-OK <> if MULTI>CURLE false exit then drop
      TASK:HALT-PENDING? if CURLE-ABORTED false exit then
      easy multi OWN-RUN dup CURLM-OK <> if MULTI>CURLE false exit then drop
      RUNNING-CELL LE:U32@ 0= if
         easy multi OWN-MESSAGE
         dup 0<> if >BYTES MSG.RESULT + LE:U32@ true exit then
         drop
      then
   again ;

\ A transfer the loop left running leaves the multi handle, which ends it.
: OWN-PERFORM ( n n -- n ) {: easy:n state:n :}
   easy state OWN-MULTI {: multi:n :}
   multi 0= if CURLE-OUT-OF-MEMORY exit then
   easy state OWN-DETACH
   easy multi OWN-ADD {: added:n :}
   added CURLM-OUT-OF-MEMORY = if CURLE-OUT-OF-MEMORY exit then
   added CURLM-OK <> if CURLE-FAILED-INIT exit then
   easy multi OWN-LOOP {: rc:n ended:bool :}
   ended 0= if easy multi OWN-REMOVE drop then
   rc ;

: TRANSFER ( n ^record n -- n ) {: easy:n r:^ state:n :}
   easy r BODY-SINK dup CURLE-OK <> if exit then drop
   easy state TRANSFER-SINK dup CURLE-OK <> if exit then drop
   easy state HEADERS-SEND dup CURLE-OK <> if exit then drop
   easy state OWN-PERFORM ;


\ Under CURL-LOCK: 0 and an entry the caller holds, CLAIMING, or the code the
\ claim threw and -1, which the claim answers because it holds the facility.
: REC-CLAIM ( -- n n )
   [: CURL-RECS [type] record POOL:CLAIM ;] catch {: code:n :}
   code 0<> if drop code -1 exit then
   {: idx:n :}
   STATE-CLAIMING idx REC-STATE!
   0 idx ;


\ Under CURL-LOCK, on the owner's task, as the record turns CLAIMED: it joins
\ the front of the task's list.
: LIST-ADD ( n -- ) {: idx:n :}
   OWN-FIRST {: head:^ :}
   head @ {: first:n :}
   first idx REC RECORD-NEXT !
   0 idx REC RECORD-PREV !
   first 0<> if idx 1+ first 1- REC RECORD-PREV ! then
   idx 1+ head !
   head NULLABLE:SOME idx REC RECORD-LIST LIST-SLOT ! ;


\ Under CURL-LOCK: idx leaves the list whose first cell is head.
: LIST-CUT ( ^n n -- ) {: head:^ idx:n :}
   idx REC RECORD-NEXT @ {: next:n :}
   idx REC RECORD-PREV @ {: prev:n :}
   prev 0= if next head ! else next prev 1- REC RECORD-NEXT ! then
   next 0<> if prev next 1- REC RECORD-PREV ! then ;


\ Under CURL-LOCK, on whichever task frees the record: a listed record leaves
\ its owner's list.
: LIST-DROP ( n -- ) {: idx:n :}
   idx REC RECORD-LIST LIST-SLOT @ MATCH nullable
      none OF ENDOF
      some OF idx LIST-CUT ENDOF
   ;MATCH
   NULLABLE:NONE idx REC RECORD-LIST LIST-SLOT ! ;


\ Under CURL-LOCK. A released record reads FREE, which every walk of CURL-RECS skips.
: REC-RELEASE ( n -- ) {: idx:n :}
   idx LIST-DROP
   INDEX idx REC-KEY MAP:REMOVE drop
   0 idx REC RECORD-EASY !
   0 idx REC RECORD-BODY !
   MODE-WHOLE idx REC RECORD-MODE !
   REQUEST-NONE idx REC RECORD-REQUEST atomic!
   0 idx REC RECORD-ADDED !
   idx REC TEXT-DROP
   STATE-FREE idx REC-STATE!
   CURL-RECS idx POOL:RELEASE ;


\ REC-RELEASE for an owner that does not hold CURL-LOCK.
: REC-RELEASE-LOCKED ( n -- )
   CURL-LOCK TASK:GET
   REC-RELEASE
   CURL-LOCK TASK:RELEASE ;


\ A whole body's vector keeps what it was given; a streamed body is the
\ record's own and is freed.
: BODY-DROP ( n -- ) {: idx:n :}
   idx REC BODY@ VEC:DELETE
   0 idx REC RECORD-BODY ! ;


\ Under CURL-LOCK, out of the multi handle; no owner collects this response.
\ An owner in ABANDON is woken to free the record; its lock outlasts the wake.
: LEAVE-DONE ( n -- ) {: idx:n :}
   idx REC-EASY@ STATE-GET STATE-CLEAR-RESPONSE
   idx BODY-DROP
   idx REC-STATE@ STATE-LEAVING = if
      STATE-LEFT idx REC-STATE!
      idx REC-OWNER@ TASK:WAKE
      exit
   then
   idx REC-RELEASE ;


: LEAVING? ( n -- bool ) REC GONE? ;


\ Under CURL-LOCK: easy's held record, or -1. A task finds its own transfer
\ here, never by asking libcurl about a handle the loop may be driving.
: REC-FIND ( n -- n ) {: easy:n :}
   INDEX NULL-PTR = if -1 exit then
   easy FIND-KEY CELL-VIEW !
   INDEX FIND-KEY CELL-BYTES >str MAP:GET MATCH option
     none OF -1 ENDOF
     some OF ENDOF
   ;MATCH ;


: ANY-BUSY? ( -- bool )
   CURL-RECS POOL:BOUNDS ?do
      i REC-STATE@ STATE-FREE <> if true unloop exit then
   loop
   false ;


: REC-FILL ( n n n -- ) {: idx:n easy:n mode:n :}
   easy idx REC RECORD-EASY !
   0 idx REC RECORD-CAP !
   0 idx REC RECORD-ADDED !
   TASK:SELF idx REC RECORD-OWNER OWNER-SLOT !
   KIND-FAILED idx REC RECORD-KIND !
   0 idx REC RECORD-STATUS !
   0 idx REC RECORD-LEN !
   CURLE-ABORTED idx REC RECORD-CODE !
   mode idx REC RECORD-MODE !
   REQUEST-NONE idx REC RECORD-REQUEST atomic!
   0 idx REC RECORD-OFFSET !
   0 idx REC RECORD-BODY !
   0 idx REC RECORD-DELIVERED !
   0 idx REC RECORD-PIECE-NS !
   0 idx REC RECORD-CHUNK-NS !
   0 idx REC RECORD-TAKEN-NS !
   0 idx REC RECORD-PAUSED ! ;


\ The handle forgets the record, so it keeps no pointer to one that is freed.
: SINKS-CLEAR ( n -- n ) {: idx:n :}
   idx REC-EASY@ DATA-CLEAR ;


: STREAM-DROP ( n -- n ) {: idx:n :}
   idx BODY-DROP
   idx SINKS-CLEAR ;


: FAILED-STORE ( n n -- ) {: idx:n rc:n :}
   KIND-FAILED idx REC RECORD-KIND !
   rc idx REC RECORD-CODE ! ;


\ FETCH-RESULT's decision, stored as fields because the value belongs to the
\ task that waits.
: RESULT-STORE ( n n bool -- ) {: idx:n status:n full:bool :}
   status idx REC RECORD-STATUS !
   full if KIND-TRUNCATED else KIND-RESPONSE then idx REC RECORD-KIND ! ;


\ The state store is the barrier: every field above is written before it, and
\ the owner, woken after it in either mode, reads them after its wait.
: SETTLE ( n -- ) {: idx:n :}
   STATE-DONE idx REC-STATE!
   idx REC-OWNER@ TASK:WAKE ;


\ Failure paths that drop an active stream have no later loop turn to deliver
\ buffered bytes. Answer a read NEXT-ARM left waiting before waking its owner.
: SETTLE-FAILED ( n -- ) {: idx:n :}
   idx REC-MODE@ MODE-STREAM =
   idx REC RECORD-REQUEST atomic@ REQUEST-WAITING = and if
      REQUEST-FAILED idx REC RECORD-REQUEST atomic!
   then
   idx SETTLE ;


: MULTI-ADD ( n -- n ) {: easy:n :}
   easy IMPERSONATING? if
      IMPERSONATE-MULTI @ easy >EASY IMPERSONATE:MULTI-ADD exit
   then
   MULTI-CELL atomic@ easy LIBCURL:MULTI-ADD ;

: MULTI-REMOVE ( n -- n ) {: easy:n :}
   easy IMPERSONATING? if
      IMPERSONATE-MULTI @ easy >EASY IMPERSONATE:MULTI-REMOVE exit
   then
   MULTI-CELL atomic@ easy LIBCURL:MULTI-REMOVE ;


\ Room for a few transfers' descriptors, so a turn asks once; WAITFDS grows it.
8 constant WAITFDS-FIRST

: WAITFDS-NEW ( -- ^VEC:vector<u8> )
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   [: v WAITFDS-FIRST WAITFD-BYTES * VEC:RESIZE-N ;] catch {: code:n :}
   code 0<> if v VEC:DELETE code throw then
   v ;

\ libcurl-impersonate's multi handle, made at its first transfer: false when
\ memory or a descriptor for it is short.
: IMPERSONATE-OPEN ( -- bool )
   IMPERSONATE-MULTI @ 0<> if true exit then
   [: WAITFDS-NEW ;] catch 0<> if drop false exit then
   {: v:^ :}
   IMPERSONATE:MULTI-INIT dup 0= if drop v VEC:DELETE false exit then
   IMPERSONATE-MULTI !
   v NULLABLE:SOME WAIT-FDS !
   true ;


\ A transfer no multi handle can take ends failed, as one added that failed
\ at once would; the loop goes on.
: ADD-FAILED ( n -- n ) {: idx:n :}
   idx REC RECORD-PRIVATE @ ENDED-NOW
   idx STREAM-DROP drop
   idx CURLE-OUT-OF-MEMORY FAILED-STORE
   idx SETTLE-FAILED
   CURLM-OK ;


: ADD-ONE ( n -- n ) {: idx:n :}
   idx REC-EASY@ {: easy:n :}
   easy IMPERSONATING? if
      IMPERSONATE-OPEN 0= if idx ADD-FAILED exit then
   then
   easy MULTI-ADD dup CURLM-OK <> if exit then drop
   1 idx REC RECORD-ADDED !
   STATE-RUNNING idx REC-STATE!
   CURLM-OK ;


\ Lets CURL-LOCK go across curl_multi_remove_handle, where macOS's system
\ libcurl joins a running lookup; the caller settles by the state read after.
: REMOVE-ONE ( n -- n ) {: idx:n :}
   idx REC RECORD-PRIVATE @ ENDED-NOW
   idx REC RECORD-ADDED @ 0= if CURLM-OK exit then
   idx REC-EASY@ {: easy:n :}
   LOOP-UNLOCK
   easy MULTI-REMOVE
   LOOP-LOCK
   dup CURLM-OK <> if exit then drop
   0 idx REC RECORD-ADDED !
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
   0 BLOCK-END-CELL LE:U64!
   1 STATUS-SEEN-CELL LE:U64! ;


\ True when the last status line's block reaches a line led by CR or LF, as
\ libcurl ends one. BUF-CELL is the scan offset, LEN-CELL the block's start.
: FINAL-BLOCK? ( str -- bool ) {: source:str :}
   0 BUF-CELL LE:U64!
   0 LEN-CELL LE:U64!
   0 BLOCK-END-CELL LE:U64!
   0 STATUS-SEEN-CELL LE:U64!
   begin BUF-CELL LE:U64@ source STR:LEN < while
      BUF-CELL LE:U64@ {: at:n :}
      source at HEADER-LF dup 0 < if
         source at HEADER-STATUS? if at HEADER-CANDIDATE then
         drop source STR:LEN BUF-CELL LE:U64!
      else
         {: lf:n :}
         source STR:DATA lf >str at HEADER-STATUS?
         if at HEADER-CANDIDATE then
         STATUS-SEEN-CELL LE:U64@ 0 <> BLOCK-END-CELL LE:U64@ 0= and if
            source STR:DATA at HEADER-BLANK? if lf 1+ BLOCK-END-CELL LE:U64! then
         then
         lf 1+ BUF-CELL LE:U64!
      then
   repeat
   BLOCK-END-CELL LE:U64@ 0<> ;


\ Only a capture FINAL-BLOCK? accepts is published, so a peer's bytes never
\ reach this E-RESULT.
: FINAL-BLOCK ( str -- n n )
   FINAL-BLOCK? 0= if E-RESULT throw then
   LEN-CELL LE:U64@ BLOCK-END-CELL LE:U64@ ;


\ libcurl answers CURLE_OK for a peer that closes inside the header block
\ (curl 8.23), which was cut as surely as a short body.
: CAPTURE-RC ( n -- n )
   STATE-HEADERS@ VEC:BYTES FINAL-BLOCK?
   if CURLE-OK else CURLE-PARTIAL-FILE then ;


\ A finished streamed transfer keeps its body for the reads NEXT-ARM arms. An
\ owner that left gets no result: LEAVE-DONE wakes only an owner still waiting
\ in ABANDON, which keeps this loop from waking a TCB the join released.
: STREAM-FINISH ( n n -- n ) {: idx:n rc:n :}
   idx SINKS-CLEAR {: clear-rc:n :}
   idx LEAVING? if idx LEAVE-DONE CURLM-OK exit then
   idx REC RECORD-PRIVATE @ {: state:n :}
   rc clear-rc FIRST-ERROR
   state CAPTURE-RC FIRST-ERROR {: outcome:n :}
   idx REC BODY@ VEC:COUNT {: u:n :}
   u idx REC RECORD-LEN !
   idx REC-EASY@ STATUS-TRY {: status:n valid:bool :}
   status idx REC RECORD-STATUS !
   outcome CURLE-OK <> if
      \ Before a body byte, the last block may be a 1xx or a followed 3xx.
      u 0 > state STATE-HEADERS@ VEC:BYTES FINAL-BLOCK? and if
         VALID-EARLY state STATE-VALID!
      then
      idx outcome FAILED-STORE
   else
      valid 0= if E-RESULT throw then
      KIND-RESPONSE idx REC RECORD-KIND !
      VALID-WHOLE state STATE-VALID!
   then
   idx SETTLE
   CURLM-OK ;


\ The callback already appended the body to the owner's vector, as PERFORM's.
: WHOLE-FINISH ( n n -- n ) {: idx:n rc:n :}
   idx SINKS-CLEAR {: clear-rc:n :}
   idx LEAVING? if idx LEAVE-DONE CURLM-OK exit then
   idx REC RECORD-PRIVATE @ {: state:n :}
   idx REC CLOSED? {: rejected:bool :}
   rc rejected BODY-RC clear-rc FIRST-ERROR
   state CAPTURE-RC FIRST-ERROR {: outcome:n :}
   outcome CURLE-OK <> if
      idx outcome FAILED-STORE
      idx SETTLE
      CURLM-OK exit
   then
   idx REC-EASY@ STATUS-TRY {: status:n valid:bool :}
   valid 0= if E-RESULT throw then
   idx status rejected RESULT-STORE
   VALID-WHOLE state STATE-VALID!
   idx SETTLE
   CURLM-OK ;


\ A failed end, out of the multi handle: an owner that left while REMOVE-ONE
\ let the lock go gets no result.
: FAIL-END ( n n -- n ) {: idx:n rc:n :}
   idx STREAM-DROP drop
   idx LEAVING? if idx LEAVE-DONE CURLM-OK exit then
   idx REC-STATE@ STATE-CANCEL = if CURLE-ABORTED else rc then {: end:n :}
   idx end FAILED-STORE
   idx SETTLE-FAILED
   CURLM-OK ;


: FAIL-RUN ( n n -- n ) {: idx:n rc:n :}
   idx REMOVE-ONE dup CURLM-OK <> if exit then drop
   idx rc FAIL-END ;


: CANCEL-RUN ( n -- n ) {: idx:n :}
   idx CURLE-ABORTED FAIL-RUN ;


\ A CANCEL marked before the loop settles the record wins over libcurl's end.
: FINISH ( n n -- n ) {: idx:n rc:n :}
   idx REMOVE-ONE dup CURLM-OK <> if exit then drop
   idx REC-STATE@ STATE-CANCEL = if idx CURLE-ABORTED FAIL-END exit then
   idx REC-MODE@ MODE-STREAM = if idx rc STREAM-FINISH exit then
   idx rc WHOLE-FINISH ;


\ libcurl ends the final block before the first body byte, so the first chunk
\ publishes the capture; STREAM-FINISH publishes it again once it is whole.
: HEADERS-PUBLISH ( n -- ) {: idx:n :}
   idx REC RECORD-PRIVATE @ {: state:n :}
   state STATE-VALID@ 0<> if exit then
   VALID-EARLY state STATE-VALID! ;


\ Under CURL-LOCK: the loop's STREAM-DELIVER and the owner's NEXT-ARM both copy.
: CHUNK-COPY ( n n -- ) {: idx:n count:n :}
   idx REC BODY@ VEC:BYTES STR:DATA idx REC RECORD-OFFSET @ +
      idx REC-TARGET@ count BYTE-COPY
   idx REC RECORD-OFFSET @ count + idx REC RECORD-OFFSET !
   count idx REC RECORD-DELIVERED !
   idx REC RECORD-PIECE-NS @ idx REC RECORD-CHUNK-NS !
   REQUEST-CHUNK idx REC RECORD-REQUEST atomic! ;


\ An ended stream keeps RECORD-LEN bytes until BODY-DROP; they are copied here
\ only for a read armed before the end, as NEXT-ARM answers a later one.
: STREAM-DELIVER ( n -- n ) {: idx:n :}
   idx REC-MODE@ MODE-STREAM <> if CURLM-OK exit then
   idx REC RECORD-REQUEST atomic@ REQUEST-WAITING <> if CURLM-OK exit then
   idx REC-STATE@ STATE-DONE = if idx REC RECORD-LEN @
   else idx REC BODY@ VEC:COUNT then {: u:n :}
   u idx REC RECORD-OFFSET @ > if
      idx REC-STATE@ STATE-DONE <> if idx HEADERS-PUBLISH then
      idx REC-CAP@ u idx REC RECORD-OFFSET @ - min {: count:n :}
      idx REC-STATE@ STATE-DONE = if
         idx REC RECORD-STATUS @
      else
         idx REC-EASY@ STATUS-TRY 0= if drop E-RESULT throw then
      then
      idx REC RECORD-STATUS !
      idx count CHUNK-COPY
      idx REC-OWNER@ TASK:WAKE
      CURLM-OK exit
   then
   idx REC-STATE@ STATE-DONE = if
      idx REC RECORD-KIND @ KIND-FAILED = if REQUEST-FAILED
      else REQUEST-RESPONSE then
      idx REC RECORD-REQUEST atomic!
      idx REC-OWNER@ TASK:WAKE
   then
   CURLM-OK ;


\ Gives back the emptied vector's room past STREAM-KEPT-BYTES, unless memory is
\ too short to move it.
: STREAM-TRIM ( ^VEC:vector<u8> -- ) {: v:^ :}
   v VEC:CAP STREAM-KEPT-BYTES <= if exit then
   [: v STREAM-KEPT-BYTES VEC:TRIM-N ;] catch {: code:n :}
   code 0<> code E-MEM-MAP <> and if code throw then ;


\ The pace machine's owner-copied-all step, which trims a vector an earlier one
\ emptied. It empties the vector before the resume, inside which libcurl may
\ hand the kept piece back.
: PACE-STEP ( n -- n ) {: idx:n :}
   idx REC {: r:^ :}
   r BODY@ {: v:^ :}
   v VEC:COUNT r RECORD-OFFSET @ > if CURLE-OK exit then
   v VEC:COUNT 0= if v STREAM-TRIM CURLE-OK exit then
   v 0 VEC:RESIZE
   0 r RECORD-OFFSET !
   r RECORD-PAUSED @ 0= if CURLE-OK exit then
   0 r RECORD-PAUSED !
   r RECORD-EASY @ CURLPAUSE-CONT EASY-PAUSE ;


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
   CURL-RECS POOL:BOUNDS ?do
      i SERVICE-ONE dup CURLM-OK <> if unloop exit then drop
   loop
   CURLM-OK ;


\ CURLMsg is libcurl's memory, so the struct is copied into this loop's own
\ bytes and read from the copy. Its CURL* is libcurl-impersonate's when imp.
\ Pinned class (Linux, Windows; the header says why): REJECTED-RC reads
\ the transfer's connections.
HB-TARGET-MACOS? 0= [if]
: MSG-TAKE ( n bool -- n ) {: msg:n imp:bool :}
   msg >BYTES MSG-BUF MSG-BYTES BYTE-COPY
   MSG-BUF MSG.KIND + LE:U32@ MSG-DONE <> if CURLM-OK exit then
   MSG-BUF MSG.EASY + LE:U64@
   imp if >IMPERSONATING then {: easy:n :}
   MSG-BUF MSG.RESULT + LE:U32@ {: rc:n :}
   easy REC-FIND dup 0 < if drop CURLM-OK exit then
   easy over REC RECORD-PRIVATE @ rc REJECTED-RC FINISH ;
[then]
\ System class (macOS): the errno is settled as the transfer ends.
HB-TARGET-MACOS? [if]
: MSG-TAKE ( n bool -- n ) {: msg:n imp:bool :}
   msg >BYTES MSG-BUF MSG-BYTES BYTE-COPY
   MSG-BUF MSG.KIND + LE:U32@ MSG-DONE <> if CURLM-OK exit then
   MSG-BUF MSG.EASY + LE:U64@
   imp if >IMPERSONATING then {: easy:n :}
   MSG-BUF MSG.RESULT + LE:U32@ {: rc:n :}
   easy REC-FIND dup 0 < if drop CURLM-OK exit then
   rc easy ERRNO-SETTLE
   dup REC RECORD-PRIVATE @ rc REJECTED-RC FINISH ;
[then]


: MSG-READ ( bool -- n )
   if IMPERSONATE-MULTI @ COUNT-CELL IMPERSONATE:MULTI-INFO-READ exit then
   MULTI-CELL atomic@ COUNT-CELL LIBCURL:MULTI-INFO-READ ;

: REAP-OF ( bool -- n ) {: imp:bool :}
   begin
      imp MSG-READ dup 0= if drop CURLM-OK exit then
      imp MSG-TAKE dup CURLM-OK <> if exit then drop
   again ;

: REAP ( -- n )
   false REAP-OF dup CURLM-OK <> if exit then drop
   IMPERSONATE-MULTI @ 0= if CURLM-OK exit then
   true REAP-OF ;


\ A throw out of a locked region still holds CURL-LOCK: LOOP-BODY's FAIL-ALL,
\ whose GET is idempotent for the loop task, releases it.
: SERVICE-LOCKED ( -- n )
   LOOP-LOCK SERVICE-RECORDS LOOP-UNLOCK ;

: REAP-LOCKED ( -- n )
   LOOP-LOCK
   REAP dup CURLM-OK = if drop SERVICE-RECORDS then
   LOOP-UNLOCK ;


: TRANSFERS-RUN ( -- n )
   MULTI-CELL atomic@ COUNT-CELL LIBCURL:MULTI-PERFORM
   dup CURLM-OK <> if exit then drop
   COUNT-CELL LE:U32@ IN-FLIGHT !
   IMPERSONATE-MULTI @ dup 0<> if
      COUNT-CELL IMPERSONATE:MULTI-PERFORM dup CURLM-OK <> if exit then
      COUNT-CELL LE:U32@ IN-FLIGHT +!
   then drop
   REAP-LOCKED ;


\ The ask leaves the array's last entry for STOP-FD.
: WAITFDS-ASK ( n ^VEC:vector<u8> -- n ) {: multi:n v:^ :}
   v VEC:BYTES {: room:str :}
   COUNT-CELL CELL-CLEAR
   multi room STR:DATA FFI:>CELL room STR:LEN WAITFD-BYTES / 1-
   COUNT-CELL IMPERSONATE:MULTI-WAITFDS ;

\ Room for twice the descriptors, and at least the count the ask answered
\ and STOP-FD's entry.
: WAITFDS-GROW ( ^VEC:vector<u8> -- ) {: v:^ :}
   v VEC:COUNT WAITFD-BYTES / 2 *  COUNT-CELL LE:U32@ 1+ max
   WAITFD-BYTES * {: bytes:n :}
   v bytes VEC:RESIZE-N ;

\ The descriptors' count and the CURLMcode. A short array answers
\ CURLM_OUT_OF_MEMORY and grows until the ask fits.
: WAITFDS ( n ^VEC:vector<u8> -- n n ) {: multi:n v:^ :}
   begin
      multi v WAITFDS-ASK dup CURLM-OUT-OF-MEMORY =
   while
      drop v WAITFDS-GROW
   repeat
   COUNT-CELL LE:U32@ swap ;

\ libcurl-impersonate's next timer in ms; -1, none, reads on Windows, whose
\ long is 32 bits, as 2^32 - 1, past POLL-MS either way.
: TIMER ( n -- n n ) {: multi:n :}
   TIMER-CELL CELL-CLEAR
   multi TIMER-CELL IMPERSONATE:MULTI-TIMEOUT
   TIMER-CELL LE:U64@ swap ;

\ The longest the next poll may wait.
: WAIT-MS ( -- n )
   IN-FLIGHT @ 0= if POLL-MS else TRANSFER-POLL-MS then ;

\ Never on Windows, whose curl_multi_poll takes only sockets as extra
\ descriptors.
: STOP-LISTEN? ( -- bool )
   HB-TARGET-WINDOWS? if false exit then
   PROCESS:STOP-FD @ PROCESS:NO-FD <>  STOP-LATCH atomic@ 0= and ;

: STOP-ENTRY! ( ^u8 -- ) {: at:^ :}
   PROCESS:STOP-FD @ at LE:U32!
   CURL-WAIT-POLLIN at WAITFD.EVENTS + LE:U16!
   0 at WAITFD.REVENTS + LE:U16! ;

\ The main thread, the null TCB, answers a stop: only it may run DIE-OF.
: STOP-READ ( ^u8 -- ) {: at:^ :}
   at WAITFD.REVENTS + LE:U16@ 0= if exit then
   1 STOP-LATCH atomic!
   NULL-PTR TASK:WAKE ;

\ The poll of count curl_waitfd entries at fds, and of STOP-FD's entry after
\ them while the loop listens for a stop.
: POLL-WITH ( ^u8 n n -- n ) {: fds:^ count:n wait:n :}
   fds count WAITFD-BYTES * + {: stop:^ :}
   STOP-LISTEN? {: listen:bool :}
   listen if stop STOP-ENTRY! then
   MULTI-CELL atomic@ fds FFI:>CELL count listen if 1+ then wait
   COUNT-CELL LIBCURL:MULTI-POLL
   dup CURLM-OK = listen and if stop STOP-READ then ;

: POLL-ALONE ( -- n )
   STOP-WAITFD 0 WAIT-MS POLL-WITH ;

\ The poll of the loop's own multi handle also waits on libcurl-impersonate's
\ descriptors, at most until its next timer.
: POLL-JOINED ( n ^VEC:vector<u8> -- n ) {: multi:n v:^ :}
   multi v WAITFDS dup CURLM-OK <> if nip exit then drop {: count:n :}
   multi TIMER dup CURLM-OK <> if nip exit then drop {: due:n :}
   due 0 < if WAIT-MS else due WAIT-MS min then {: wait:n :}
   v VEC:BYTES STR:DATA count wait POLL-WITH ;

: POLL ( -- n )
   WAIT-FDS @ MATCH nullable
      none OF POLL-ALONE ENDOF
      some OF IMPERSONATE-MULTI @ swap POLL-JOINED ENDOF
   ;MATCH ;


: TURN ( -- n )
   POLL dup CURLM-OK <> if exit then drop
   SERVICE-LOCKED dup CURLM-OK <> if exit then drop
   TRANSFERS-RUN ;


: LOOP-RUN ( -- n )
   begin
      STOP-FLAG atomic@ 0 <> if CURLM-OK exit then
      TURN dup CURLM-OK <> if exit then drop
   again ;


\ An ended transfer keeps its answers: a read armed before the end is answered
\ as the loop would, and NEXT-ARM answers the rest.
: FAIL-ONE ( n -- ) {: idx:n :}
   idx REC-STATE@ {: st:n :}
   st STATE-FREE = st STATE-CLAIMING = or st STATE-LEFT = or if exit then
   st STATE-DONE = if idx STREAM-DELIVER drop exit then
   idx REMOVE-ONE drop
   idx STREAM-DROP drop
   idx LEAVING? if idx LEAVE-DONE exit then
   idx CURLE-ABORTED FAILED-STORE
   idx SETTLE-FAILED ;


: FAIL-ALL ( -- )
   LOOP-LOCK
   1 STOP-FLAG atomic!
   CURL-RECS POOL:BOUNDS ?do i FAIL-ONE loop
   LOOP-UNLOCK ;


: LOOP-RUN-STORE ( -- )
   LOOP-RUN LOOP-MRC ! ;


\ However the loop ends, by a failed multi call or a throw, every transfer in
\ flight is ended first so no owner stays parked; LOOP-STOP rethrows the cause.
: LOOP-BODY ( -- )
   CURLM-OK LOOP-MRC !
   [: LOOP-RUN-STORE ;] catch {: rc:n :}
   LOOP-MRC @ {: mrc:n :}
   rc 0 <> mrc CURLM-OK <> or if FAIL-ALL then
   rc 0 <> if rc throw then
   mrc CURLM-OK <> if E-RESULT throw then
   0 TASK:RETURN ;


\ The handle is in the record and the index before the facility is given
\ back, so a second START on it, from any task, finds it in flight.
: CLAIM-BODY ( n -- n n ) {: easy:n :}    \ ( easy -- rc idx )
   easy REC-FIND 0 >= if E-STATE -1 exit then
   [: CURL-INDEX HEAP:ALLOCATOR MAP:ROOM ;] catch {: code:n :}
   code 0<> if code -1 exit then
   REC-CLAIM {: rc:n idx:n :}
   rc 0<> if rc -1 exit then
   easy idx REC RECORD-EASY !
   idx INDEX idx REC-KEY MAP:SET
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
   idx REC RECORD-KIND @ idx REC RECORD-STATUS @ idx REC RECORD-LEN @ idx REC RECORD-CODE @
   idx REC RECORD-THROW @ {: fault:n :}
   idx REC TEXT-TAKE {: why :}
   idx REC-RELEASE
   CURL-LOCK TASK:RELEASE
   fault 0<> if why fault REASON:THROW-KEPT then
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
   MULTI-CELL atomic@ LIBCURL:MULTI-WAKEUP drop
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

\ With a halt pending, drops the text PERFORM's record kept and serves the halt;
\ PAUSE returns only where termination is deferred.
: PERFORM-HALTED? ( ^record -- bool ) {: r:^ :}
   TASK:HALT-PENDING? 0= if false exit then
   r TEXT-DROP
   TASK:PAUSE
   true ;

: STOP-HEARD? ( -- bool )
   TASK:SELF-N 0=  STOP-LATCH atomic@ 0<> and ;

\ Clear first, or the loop could find the latch set and poll without STOP-FD
\ until its next wake. The wake is under CURL-LOCK and only while no LOOP-STOP
\ has begun, so none frees the multi handle first.
: LISTEN-AGAIN ( -- )
   0 STOP-LATCH atomic!
   CURL-LOCK TASK:GET
   LOOP-LIVE atomic@ 0<>  STOP-FLAG atomic@ 0= and if
      MULTI-CELL atomic@ LIBCURL:MULTI-WAKEUP drop
   then
   CURL-LOCK TASK:RELEASE ;

public

\ On the main thread, with a stop the loop heard on PROCESS:STOP-FD not yet
\ answered, runs PROCESS:STOP, then has the loop listen again however the hook
\ ended; the hook's throw passes on. A hook that returns may have parked and
\ taken a hint the caller's wait was owed, so STOP-ASK then posts the main
\ thread's park: the caller's next TASK:WAIT returns at once and it looks
\ again. Elsewhere it does nothing. A wait on the main thread that CURL's own
\ waits do not cover calls it before each park.
: STOP-ASK ( -- )
   STOP-HEARD? 0= if exit then
   [: PROCESS:STOP ;] [: LISTEN-AGAIN ;] finally
   NULL-PTR TASK:WAKE ;

private

\ A wait's answer to a stop: the hook's throw gives the record up, as
\ HALT-LEFT? does, then passes on with its text.
: STOP-ANSWER ( n -- ) {: idx:n :}
   STOP-HEARD? 0= if exit then
   [: STOP-ASK ;] catch {: code:n :}
   code 0= if exit then
   code REASON:KEEP {: why :}
   idx ABANDON
   why code REASON:THROW-KEPT ;


: OWNER-MARK ( ^n n -- bool ) {: owner:^ idx:n :}
   idx REC-STATE@ dup STATE-FREE = swap STATE-CLAIMING = or if false exit then
   idx REC-OWNER@ FFI:>CELL owner FFI:>CELL <> if false exit then
   STATE-ABANDONED idx REC-STATE!
   true ;

\ One record of the ending task's list marked and unlisted, and the link after
\ it: an abandoned record is no task's, and the loop frees it.
: OWNED-END ( bool ^n n -- bool n ) {: marked:bool owner:^ idx:n :}
   idx REC RECORD-NEXT @ {: next:n :}
   marked owner idx OWNER-MARK or
   NULLABLE:NONE idx REC RECORD-LIST LIST-SLOT !
   next ;

\ Runs after the task's cleanups and frees no vector or span: each must outlive
\ its record. It visits only the task's own records, which leave its list. The
\ wake is under the lock, so no stop frees the multi first.
: OWNER-END ( -- )
   TASK:SELF {: owner:^ :}
   CURL-LOCK TASK:GET
   false OWN-FIRST @
   begin dup 0<> while owner swap 1- OWNED-END repeat drop
   0 OWN-FIRST !
   if MULTI-CELL atomic@ LIBCURL:MULTI-WAKEUP drop then
   CURL-LOCK TASK:RELEASE ;


\ True when it marked: a CLAIMED or RUNNING record under CURL-LOCK keeps
\ LOOP-STOP from freeing the multi handle, so only then may CANCEL wake it.
: CANCEL-MARK ( n -- bool ) {: idx:n :}
   idx REC-STATE@ {: st:n :}
   st STATE-CLAIMED = st STATE-RUNNING = or 0= if false exit then
   STATE-CANCEL idx REC-STATE!
   true ;


: LOOP-LINE ( str -- )
   LOG:ERROR s" curl" LOG:LINE LOG:TEXT+ ;


: LOOP-FAILED ( -- )  LOG:;LINE E-LOOP throw ;


: GLOBAL-FAILED ( n -- )
   s" curl_global_init failed: " LOOP-LINE
   >CODE ERROR$ LOG:TEXT+ LOOP-FAILED ;


: WAKE-FAILED ( n -- ) {: mrc:n :}
   s" the loop cannot be woken: curl_multi_wakeup answered " LOOP-LINE
   mrc LOG:INT+
   s" ; 9 means libcurl made no wake socket for the multi handle, as a full descriptor table causes"
   LOG:TEXT+ LOOP-FAILED ;


: THREAD-FAILED ( n n -- ) {: code:n e:n :}
   s" the loop's thread did not start: " LOOP-LINE
   code LOG:CODE+ e CAUSE+ LOOP-FAILED ;


\ Gives the multi handles back, answering curl_multi_cleanup's first failure.
: IMPERSONATE-RELEASE ( -- n )
   WAIT-FDS @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE WAIT-FDS !
   IMPERSONATE-MULTI @ {: multi:n :}
   0 IMPERSONATE-MULTI !
   multi 0= if CURLM-OK exit then
   multi IMPERSONATE:MULTI-CLEANUP ;

: LOOP-RELEASE ( -- n )
   0 IN-FLIGHT !
   IMPERSONATE-RELEASE
   MULTI-CELL atomic@ LIBCURL:MULTI-CLEANUP FIRST-ERROR
   0 MULTI-CELL atomic! ;


: MULTI-FAILED ( -- )
   s" the loop has no multi handle: curl_multi_init answered NULL, as a full descriptor table or no memory causes"
   LOOP-LINE LOOP-FAILED ;

public

\ Starts the task that drives every multiplexed transfer. A failed libcurl
\ setup, wake or thread start is logged, then E-LOOP.
: LOOP-START ( -- )
   LOOP-LIVE atomic@ 0 <> if E-STATE throw then
   GLOBAL-READY dup CURLE-OK <> if GLOBAL-FAILED then drop
   LIBCURL:MULTI-INIT dup 0= if drop MULTI-FAILED then
   dup RESOLVER-SET
   MULTI-CELL atomic!
   MULTI-CELL atomic@ LIBCURL:MULTI-WAKEUP {: wrc:n :}
   wrc CURLM-OK <> if LOOP-RELEASE drop wrc WAKE-FAILED then
   0 LOOP-THROW !
   0 STOP-FLAG atomic!
   FS:CAUSE-CLEAR [: ['] LOOP-BODY LOOP-TASK TASK:ACTIVATE ;] catch FS:ERRNO {: tcode:n te:n :}
   tcode 0 <> if LOOP-RELEASE drop tcode te THREAD-FAILED then
   1 LOOP-LIVE atomic! ;


\ Ends the loop and rethrows what ended it; a record not yet awaited is E-STATE.
\ After a stop the loop can be started again.
: LOOP-STOP ( -- )
   LOOP-LIVE atomic@ 0= if E-STATE throw then
   CURL-LOCK TASK:GET
   ANY-BUSY? dup 0= if 1 STOP-FLAG atomic! then
   CURL-LOCK TASK:RELEASE
   if E-STATE throw then
   0 LOOP-LIVE atomic!
   MULTI-CELL atomic@ LIBCURL:MULTI-WAKEUP drop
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
\ in the record's vector until the loop copies it into a span NEXT-ARM armed.
: WHOLE-SINK ( n n ^VEC:vector<u8> -- n ) {: idx:n limit:n v:^ :}
   idx REC limit v WINDOW-INIT
   idx REC-EASY@ idx REC BODY-SINK ;


\ The body can carry a credential, so it lives over HEAP:WIPING. libcurl calls
\ STREAM-WRITE on the loop task.
: STREAM-SINK ( n -- n ) {: idx:n :}
   idx REC {: r:^ :}
   [: HEAP:WIPING 0 [type] u8 VEC:NEW r RECORD-BODY VEC-SLOT ! ;] catch
   0<> if CURLE-OUT-OF-MEMORY exit then
   r RECORD-EASY @ {: easy:n :}
   STREAM-WRITE TASK:CALLER-CONTEXT FFI-CB:ENTRY {: entry:n :}
   easy OPT-WRITE-FUNCTION entry SETOPT-NUM dup CURLE-OK <> if exit then drop
   easy OPT-WRITE-DATA r FFI:>CELL SETOPT-NUM ;


\ Pinned class (Linux, Windows; the header says why): no errno mark.
HB-TARGET-MACOS? 0= [if]
: START-WITH-BODY ( handle n [ n -- n ] -- status )
   {: subject:handle mode:n sink :}
   subject HANDLE-CELL {: easy:n :}
   LOOP-LIVE atomic@ 0= if E-STATE throw then
   TASK:SELF dup FFI:>CELL 0<> if ['] OWNER-END swap TASK:AT-EXIT else drop then
   easy START-CLAIM {: idx:n :}
   easy STATE-GET {: state:n :}
   state GATE? if idx REC-RELEASE-LOCKED E-STATE throw then
   state STATE-BEGIN
   easy state OWN-DETACH
   idx easy mode REC-FILL
   state idx REC RECORD-PRIVATE !
   idx sink execute
   [: easy state TRANSFER-SINK ;] OK-THEN
   [: easy state HEADERS-SEND ;] OK-THEN dup CURLE-OK <> if
      idx STREAM-DROP drop
      idx REC-RELEASE-LOCKED
      CODE>STATUS exit
   then drop
   CURL-LOCK TASK:GET
   STOP-FLAG atomic@ 0= {: live:bool :}
   live if STATE-CLAIMED idx REC-STATE! idx LIST-ADD then
   CURL-LOCK TASK:RELEASE
   live 0= if
      idx STREAM-DROP drop idx REC-RELEASE-LOCKED E-STATE throw
   then
   MULTI-CELL atomic@ LIBCURL:MULTI-WAKEUP drop
   CURL-STATUS:OK ;
[then]
\ System class (macOS): the errno is marked as the transfer starts.
HB-TARGET-MACOS? [if]
: START-WITH-BODY ( handle n [ n -- n ] -- status )
   {: subject:handle mode:n sink :}
   subject HANDLE-CELL {: easy:n :}
   LOOP-LIVE atomic@ 0= if E-STATE throw then
   TASK:SELF dup FFI:>CELL 0<> if ['] OWNER-END swap TASK:AT-EXIT else drop then
   easy START-CLAIM {: idx:n :}
   easy STATE-GET {: state:n :}
   state GATE? if idx REC-RELEASE-LOCKED E-STATE throw then
   state STATE-BEGIN
   easy ERRNO-MARK
   easy state OWN-DETACH
   idx easy mode REC-FILL
   state idx REC RECORD-PRIVATE !
   idx sink execute
   [: easy state TRANSFER-SINK ;] OK-THEN
   [: easy state HEADERS-SEND ;] OK-THEN dup CURLE-OK <> if
      idx STREAM-DROP drop
      idx REC-RELEASE-LOCKED
      CODE>STATUS exit
   then drop
   CURL-LOCK TASK:GET
   STOP-FLAG atomic@ 0= {: live:bool :}
   live if STATE-CLAIMED idx REC-STATE! idx LIST-ADD then
   CURL-LOCK TASK:RELEASE
   live 0= if
      idx STREAM-DROP drop idx REC-RELEASE-LOCKED E-STATE throw
   then
   MULTI-CELL atomic@ LIBCURL:MULTI-WAKEUP drop
   CURL-STATUS:OK ;
[then]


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
   idx REC RECORD-REQUEST atomic@ {: kind:n :}
   idx REC RECORD-STATUS @ idx REC RECORD-DELIVERED @ idx REC RECORD-CODE @
      {: status:n u:n rc:n :}
   kind REQUEST-CHUNK = if
      idx REC RECORD-CHUNK-NS @ idx REC RECORD-TAKEN-NS !
      REQUEST-NONE idx REC RECORD-REQUEST atomic!
   else
      idx BODY-DROP
      idx REC-RELEASE
   then
   CURL-LOCK TASK:RELEASE
   kind status u rc STREAM-RESULT-BUILD ;

\ The owner's side of a full window, on its own task: the room, then ready
\ under CURL-LOCK. A rejected RESERVE gives the transfer up, then rethrows.
: WINDOW-GROW ( n -- ) {: idx:n :}
   idx REC {: r:^ :}
   r VEC@ {: v:^ :}
   [: v  v VEC:COUNT r RECORD-WANTED @ +  VEC:RESERVE-N ;] catch {: code:n :}
   code 0<> if idx ABANDON code throw then
   CURL-LOCK TASK:GET
   WINDOW-READY r WINDOW!
   CURL-LOCK TASK:RELEASE
   MULTI-CELL atomic@ LIBCURL:MULTI-WAKEUP drop ;

public

\ Hands one prepared handle to the loop, which appends at most len body bytes
\ to the vector, and answers as soon as the record is queued. Every per-handle
\ option is set before this and holds for that transfer alone.
\ From here until AWAIT answers, the handle and the vector belong to the
\ transfer: no other task may touch either. Body bytes within len that pass the
\ vector's room pause the transfer until this handle's AWAIT grows it, so a
\ vector reserved to its count plus len before START never waits. A START with
\ no loop running, a second START on a handle already in flight, and one on a
\ handle under HEADER-GATE!, are E-STATE. The records grow with the transfers
\ in flight, so no count of them is rejected.
: START ( handle len ^VEC:vector<u8> -- status )
   {: subject:handle limit:len v:^ :}
   limit LEN>N 0 AT-LEAST
   subject MODE-WHOLE [: limit LEN>N v WHOLE-SINK ;] START-WITH ;


\ Queues the handle for incremental receive. The loop may write each span NEXT
\ or NEXT-ARM gives until that read is taken or the task exits, after cleanups.
\ A gated handle is E-STATE, as for START.
: STREAM-START ( handle -- status ) {: subject:handle :}
   subject MODE-STREAM [: STREAM-SINK ;] START-WITH ;


\ The loop may write the span until NEXT-TAKE answers or the task's cleanups
\ end, so none may free it; a read of an ended transfer is answered here.
: NEXT-ARM ( handle ^u8 len -- )
   {: subject:handle target capacity:len :}
   subject HANDLE-CELL OWNED-INDEX {: idx:n :}
   idx REC-MODE@ MODE-STREAM <> if E-STATE throw then
   capacity LEN>N 1 AT-LEAST
   CURL-LOCK TASK:GET
   idx REC RECORD-REQUEST atomic@ REQUEST-NONE <> if
      CURL-LOCK TASK:RELEASE E-STATE throw
   then
   target idx REC-TARGET!
   capacity LEN>N idx REC RECORD-CAP !
   idx REC-STATE@ STATE-DONE <> if
      REQUEST-WAITING idx REC RECORD-REQUEST atomic!
      CURL-LOCK TASK:RELEASE
      MULTI-CELL atomic@ LIBCURL:MULTI-WAKEUP drop
      exit
   then
   idx REC RECORD-LEN @ idx REC RECORD-OFFSET @ - {: left:n :}
   left 0 > if
      idx idx REC-CAP@ left min CHUNK-COPY
   else
      idx REC RECORD-KIND @ KIND-FAILED = if REQUEST-FAILED else REQUEST-RESPONSE then
      idx REC RECORD-REQUEST atomic!
   then
   CURL-LOCK TASK:RELEASE ;


\ Answers whether the armed read holds a chunk or the end; it never waits.
: NEXT-READY? ( handle -- bool )
   {: subject:handle :}
   subject HANDLE-CELL OWNED-INDEX {: idx:n :}
   idx REC RECORD-REQUEST atomic@ {: request:n :}
   request REQUEST-NONE = if E-STATE throw then
   request REQUEST-WAITING <> ;


\ Answers whether this task's transfer on the handle has ended, its result
\ untaken; it never waits or takes. No such transfer in flight: E-STATE.
: ENDED? ( handle -- bool )
   {: subject:handle :}
   subject HANDLE-CELL OWNED-INDEX REC-STATE@ STATE-DONE = ;


\ Waits for the armed read's answer. A halt pending while the transfer runs
\ gives the record up first; STOP-ASK's throw is rethrown once it is given up.
: NEXT-TAKE ( handle -- chunk-result )
   {: subject:handle :}
   subject HANDLE-CELL OWNED-INDEX {: idx:n :}
   idx REC RECORD-REQUEST atomic@ {: request:n :}
   request REQUEST-NONE = if E-STATE throw then
   begin
      idx REC-STATE@ STATE-DONE <> if
         idx HALT-LEFT? if CURLE-ABORTED >CODE CURL-CHUNK--RESULT:FAILED exit then
      then
      idx STOP-ANSWER
      idx REC RECORD-REQUEST atomic@ REQUEST-WAITING <> if
         idx STREAM-RESULT-TAKE exit
      then
      TASK:WAIT
   again ;


: NEXT ( handle ^u8 len -- chunk-result )
   {: subject:handle target capacity:len :}
   subject target capacity NEXT-ARM
   subject NEXT-TAKE ;


\ The TIME:MONO-NS the loop received the newest piece it held as it copied the
\ handle's last chunk: that chunk's last piece unless its span was shorter than
\ the bytes held; 0 before the first. A handle with no stream is E-STATE.
: PIECE-NS ( handle -- n )
   {: subject:handle :}
   subject HANDLE-CELL OWNED-INDEX {: idx:n :}
   idx REC-MODE@ MODE-STREAM <> if E-STATE throw then
   idx REC RECORD-TAKEN-NS @ ;


\ Waits for that handle's transfer and answers the same fetch-result PERFORM
\ would have. It gives the record back, so every started transfer is awaited
\ once, cancelled ones included, unless its owner's CLEANUP gives it up. A
\ handle with no transfer in flight, and one another task started, are E-STATE.
\ A pending halt comes first while the transfer runs: the record is given up
\ and the task ends, or answers failed CURLE-ABORTED where termination is
\ deferred. The result of a transfer that has ended is taken, a halt pending
\ or not, as NEXT-TAKE takes an ended stream's.
\ The vector grows here, on this task; what its allocator or VEC throws is
\ rethrown once the transfer is given up, and so is what PROCESS:STOP throws
\ in STOP-ASK, which comes before a ready result.
: AWAIT ( handle -- fetch-result ) {: subject:handle :}
   subject HANDLE-CELL OWNED-INDEX {: idx:n :}
   idx REC-MODE@ MODE-WHOLE <> if E-STATE throw then
   begin
      idx REC-STATE@ STATE-DONE <> if
         idx HALT-LEFT? if CURLE-ABORTED FETCH-FAILED exit then
      then
      idx STOP-ANSWER
      idx REC-STATE@ STATE-DONE = if idx RESULT-TAKE exit then
      idx REC WINDOW@ WINDOW-FULL = if idx WINDOW-GROW else TASK:WAIT then
   again ;


\ Ends a transfer in flight with CURLE_ABORTED_BY_CALLBACK unless it finished
\ first; AWAIT, or NEXT for a stream, still collects it. No transfer: E-STATE.
: CANCEL ( handle -- ) {: subject:handle :}
   subject HANDLE-CELL {: easy:n :}
   CURL-LOCK TASK:GET
   easy REC-FIND dup 0 >= if
      dup CANCEL-MARK if MULTI-CELL atomic@ LIBCURL:MULTI-WAKEUP drop then
   then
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


\ Drops every option set since INIT, header list and gate included, and the
\ captured response, and sets an impersonating handle's browser options
\ again; libcurl keeps its connections, DNS and TLS caches and cookies.
: RESET ( handle -- status ) {: subject:handle :}
   subject HANDLE-CELL {: easy:n :}
   easy HANDLE-BUSY? if E-STATE throw then
   easy STATE-GET {: state:n :}
   easy state OWN-DETACH
   easy EASY-RESET
   0 state STATE-PUBLIC!
   0 state S.BODY STATE-FIELD LE:U64!
   state STATE-NOPROXY SLOT-DROP
   state STATE-CLEAR-HEADERS
   state STATE-CLEAR-RESPONSE
   state GATE-CLEAR
   easy state STATE-ATTACH dup CURLE-OK <> if
      CODE>STATUS exit
   then drop
   easy DEFAULTS [: easy IMPERSONATE-APPLY ;] OK-THEN CODE>STATUS ;


\ Sets the gate the handle's later PERFORMs ask, on PERFORM's task, at the
\ empty line ending each header block that is not 1xx, a followed redirect's
\ included: the ^x, CURLINFO_RESPONSE_CODE and the block, status line to empty
\ line, valid only during the call. False ends the transfer before any body
\ byte reaches the vector, and PERFORM answers a response with that status and
\ len 0, its headers readable as an idle handle's; true changes nothing. What
\ the gate throws, PERFORM rethrows once the transfer ends. RESET clears the
\ gate; START and STREAM-START on a gated handle are E-STATE, as is this on a
\ handle in flight. The gate reads no local (E-LOCAL-ESCAPE): the ^x carries
\ its context. The gate must not use its handle: libcurl is inside the
\ transfer, which RESET, CLEANUP or PERFORM on it there would corrupt.
: HEADER-GATE! ( handle [ ^x http-status str -- bool ] ^x -- status )
   {: subject:handle gate x:^ :}
   subject HANDLE-CELL {: easy:n :}
   easy HANDLE-BUSY? if E-STATE throw then
   easy STATE-GET {: state:n :}
   gate state S.GATE STATE-FIELD CELL-VIEW GATE-SLOT !
   x state S.GATE-ARG STATE-FIELD CELL-VIEW GATE-ARG-SLOT !
   CURL-STATUS:OK ;


\ Whether the gate refused an idle handle's last reply; false after RESET.
: GATED? ( handle -- bool )
   {: subject:handle :}
   subject HANDLE-CELL {: easy:n :}
   easy HANDLE-BUSY? if E-STATE throw then
   easy STATE-GET STATE-GATED@ ;


\ Whether BODY! or BORROW-BODY! set the body the handle's requests send, an
\ empty one included, since INIT, RESET or GET!. A handle in flight is E-STATE.
: BODY? ( handle -- bool )
   {: subject:handle :}
   subject HANDLE-CELL {: easy:n :}
   easy HANDLE-BUSY? if E-STATE throw then
   easy STATE-GET S.BODY STATE-FIELD LE:U64@ 0<> ;


\ Appends every cookie the handle's engine holds, one Netscape cookie-file
\ line each, LF-ended; nothing while the engine never started. A handle in
\ flight is E-STATE.
: COOKIES+ ( handle ^VEC:vector<u8> -- status )
   {: subject:handle v:^ :}
   subject HANDLE-CELL {: easy:n :}
   easy HANDLE-BUSY? if E-STATE throw then
   INFO-CELL CELL-CLEAR
   easy INFO-COOKIE-LIST INFO-CELL GETINFO-CELL
   dup CURLE-OK <> if CODE>STATUS exit then drop
   INFO-CELL LE:U64@ {: list:n :}
   [: list v SLIST-LINES+ ;] [: easy list COOKIE-LIST-RELEASE ;] finally
   CURL-STATUS:OK ;

private


: STATE-BLOCK ( n -- str )
   STATE-HEADERS@ VEC:BYTES {: source:str :}
   source FINAL-BLOCK {: at:n finish:n :}
   source STR:DATA at +  finish at - >str ;


: HEADER-BLOCK ( n ^VEC:vector<u8> -- )
   {: state:n v:^ :}
   state STATE-BLOCK v VEC:APPEND ;


\ A streamed transfer this task started and has not left.
: OWN-STREAM? ( n -- bool ) {: idx:n :}
   idx LEAVING? idx REC-STATE@ STATE-LEFT = or if false exit then
   idx REC-MODE@ MODE-STREAM <> if false exit then
   idx REC-OWNER@ FFI:>CELL TASK:SELF-N = ;


\ A handle with no transfer in flight answers only a finished
\ transfer's capture.
: IDLE-STATE ( n -- n ) {: easy:n :}
   easy STATE-GET {: state:n :}
   state STATE-VALID@ VALID-WHOLE <> if E-STATE throw then
   state ;


: IDLE-HEADERS ( n ^VEC:vector<u8> -- )
   {: easy:n v:^ :}
   easy IDLE-STATE v HEADER-BLOCK ;


\ Runs under CURL-LOCK, which the loop holds while it appends to and publishes
\ a capture; the loop drives a handle in flight, so only its record is read.
: LOCKED-HEADERS ( n ^VEC:vector<u8> -- )
   {: easy:n v:^ :}
   easy REC-FIND {: idx:n :}
   idx 0 < if easy v IDLE-HEADERS exit then
   idx OWN-STREAM? 0= if E-STATE throw then
   idx REC RECORD-PRIVATE @ {: state:n :}
   state STATE-VALID@ 0= if E-STATE throw then
   state v HEADER-BLOCK ;


\ Whether the line at `at` is the named field: the name in any case, a colon.
: FIELD-AT? ( str n str -- bool ) {: block:str at:n name:str :}
   block STR:LEN at - name STR:LEN > 0= if false exit then
   block STR:DATA at + name STR:LEN + c@ [char] : <> if false exit then
   block STR:DATA at + name STR:LEN >str name STR:=CI ;


\ The start of the first line at or after `at` that is the field, or -1.
: FIELD-NEXT ( str n str -- n ) {: block:str at:n name:str :}
   at begin dup 0 >= while
      block over name FIELD-AT? if exit then
      block swap HEADER-LF dup 0 >= if 1+ then
   repeat ;


\ The text from `from` to its line's end, trimmed, and the next line's start
\ or -1.
: LINE-TEXT ( str n -- str n ) {: block:str from:n :}
   block from HEADER-LF {: lf:n :}
   lf 0 < if block STR:LEN else lf then {: to:n :}
   block STR:DATA from + to from - >str STR:TRIM
   lf 0 < if -1 else lf 1+ then ;


\ Appends the value of the field line at `at` and answers the next line's
\ start or -1.
: FIELD-VALUE+ ( str n str ^VEC:vector<u8> -- n )
   {: block:str at:n name:str v:^ :}
   block at name STR:LEN + 1+ LINE-TEXT {: text:str next:n :}
   text v VEC:APPEND
   next ;

public

\ Appends the values of a header block's field, named without its colon and
\ matched in any case, joined by ", " as HEADER joins them; false when the
\ block has none, the vector untouched. The capture has its obs-folds already
\ unfolded, so a field's value is on its one line.
: FIELD-VALUES+ ( str str ^VEC:vector<u8> -- bool )
   {: block:str name:str v:^ :}
   false 0 begin block swap name FIELD-NEXT dup 0 >= while
      swap if s" , " v VEC:APPEND then
      block swap name v FIELD-VALUE+
      true swap
   repeat drop ;

\ Appends an idle handle's final header block, or this task's stream's once its
\ first chunk or response is ready, to the vector; E-STATE leaves it untouched.
: HEADERS ( handle ^VEC:vector<u8> -- )
   {: subject:handle v:^ :}
   subject HANDLE-CELL {: easy:n :}
   LOOP-LIVE atomic@ 0= if easy v IDLE-HEADERS exit then
   CURL-LOCK TASK:GET
   [: easy v LOCKED-HEADERS ;]
   [: CURL-LOCK TASK:RELEASE ;] finally ;

\ Appends an idle handle's final-block values of the field, any case, joined
\ by ", " as RFC 9110 5.3 combines all but Set-Cookie; none: false, untouched.
: HEADER ( handle str ^VEC:vector<u8> -- bool )
   {: subject:handle name:str v:^ :}
   subject HANDLE-CELL {: easy:n :}
   easy HANDLE-BUSY? if E-STATE throw then
   easy IDLE-STATE STATE-BLOCK name v FIELD-VALUES+ ;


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

\ Ends the reason INFO-MISSING opened, which names the library: it lacks the
\ info name, which libcurl answers from release since, and the fix.
: LACKS-STOP ( str str -- ) {: name:str since:str :}
   s"  lacks " REASON:APPEND  name REASON:APPEND
   s" , which libcurl answers from " REASON:APPEND  since REASON:APPEND
   REASON:FIX  s" load a library of that version or later" REASON:APPEND
   E-VERSION REASON:STOP ;

\ Pinned class (Linux, Windows; the header says why): the reason names the
\ version the library reports.
HB-TARGET-MACOS? 0= [if]
\ The version_num of the library that made easy.
: EASY-VERSION ( n -- n ) {: easy:n :}
   easy IMPERSONATING? if
      VERSION-FIRST IMPERSONATE:VERSION-INFO VERSION-NUM-OFF + LE:U32@ exit
   then
   VERSION-FIRST LIBCURL:VERSION-INFO VERSION-NUM-OFF + LE:U32@ ;

\ Throws E-VERSION: the library that made easy lacks the info name, which
\ libcurl answers from release since.
: INFO-MISSING ( n str str -- ) {: easy:n name:str since:str :}
   REASON:OPEN
   easy IMPERSONATING? if s" libcurl-impersonate " else s" libcurl " then
   REASON:APPEND  easy EASY-VERSION VERSION-PUT
   name since LACKS-STOP ;
[then]
\ System class (macOS): no version is read, so the reason names the library
\ alone.
HB-TARGET-MACOS? [if]
: INFO-MISSING ( n str str -- ) {: easy:n name:str since:str :}
   REASON:OPEN
   easy IMPERSONATING? if s" libcurl-impersonate" else s" libcurl" then
   REASON:APPEND  name since LACKS-STOP ;
[then]

\ IDLE-INFO's answer for the info id name, which libcurl answers from release
\ since, spelled major.minor.patch. An older library answers
\ CURLE_UNKNOWN_OPTION, which throws E-VERSION naming the info, since and, on
\ a pinned target, the version opened, never a value that reads as an answer;
\ only a library on macOS, where none is pinned, can be one.
: IDLE-INFO-SINCE ( handle n str str -- n )
   {: subject:handle id:n since:str name:str :}
   subject HANDLE-CELL {: easy:n :}
   easy HANDLE-BUSY? if E-STATE throw then
   INFO-CELL CELL-CLEAR
   easy id INFO-CELL GETINFO-CELL {: rc:n :}
   rc CURLE-UNKNOWN-OPTION = if easy name since INFO-MISSING then
   rc CURLE-OK <> if E-RESULT throw then
   INFO-CELL LE:U64@ ;

: RETRY-FIELD? ( str -- bool ) {: block:str :}
   block 0 s" retry-after" FIELD-NEXT 0 >= ;


: IDLE-RETRY? ( n -- bool ) {: state:n :}
   state STATE-HEADERS@ VEC:BYTES FINAL-BLOCK? 0= if false exit then
   state STATE-BLOCK RETRY-FIELD? ;


\ A status line is "HTTP/<version> <code>", the code three digits.
: INTERIM? ( str -- bool ) {: block:str :}
   block $20 0 STR:SPLIT-NEXT {: head:str at:n found:bool :}
   at block STR:LEN < 0= if false exit then
   block STR:DATA at + c@ [char] 1 = ;


: FINAL-AT? ( str n -- bool ) {: source:str at:n :}
   source at HEADER-STATUS? 0= if false exit then
   source STR:DATA at + source STR:LEN at - >str INTERIM? 0= ;


\ The final statuses the capture holds: one per redirect libcurl followed,
\ each once its block ended, then the reply's.
: FINALS ( str -- n ) {: source:str :}
   0 0 begin dup 0 >= while
      source over FINAL-AT? if swap 1+ swap then
      source swap HEADER-LF dup 0 >= if 1+ then
   repeat drop ;


: IDLE-ENDED? ( handle n -- bool ) {: subject:handle state:n :}
   state STATE-HEADERS@ VEC:BYTES {: source:str :}
   source FINAL-BLOCK? 0= if false exit then
   source FINALS subject INFO-REDIRECTS IDLE-INFO > ;


\ The block the capture's last empty line just ended, and whether it is one
\ the gate is asked about: not 1xx, and not a trailer's, which ends no block.
: GATE-BLOCK ( n -- str bool ) {: state:n :}
   state STATE-HEADERS@ VEC:BYTES {: source:str :}
   source FINAL-BLOCK? 0= if s" " false exit then
   BLOCK-END-CELL LE:U64@ source STR:LEN <> if s" " false exit then
   LEN-CELL LE:U64@ {: at:n :}
   source STR:DATA at +  source STR:LEN at -  >str {: block:str :}
   block  block INTERIM? 0= ;


: GATE-CALL ( n n str -- bool ) {: easy:n state:n block:str :}
   easy STATUS-TRY 0= if drop E-RESULT throw then {: status:n :}
   state S.GATE-ARG STATE-FIELD CELL-VIEW GATE-ARG-SLOT @
   status >HTTP-STATUS block
   state S.GATE STATE-FIELD CELL-VIEW GATE-SLOT @ execute ;


\ What libcurl hears back for a header line of k bytes the capture took: k,
\ or, at the empty line ending a block the gate refuses, CURL_WRITEFUNC_ERROR,
\ which ends the transfer before its body. Only PERFORM sets S.PERFORM; a
\ gate's throw answers 0 and waits in its record, which PERFORM rethrows.
: GATE-ANSWER ( str n -- n ) {: line:str state:n :}
   line STR:LEN {: k:n :}
   state S.PERFORM STATE-FIELD LE:U64@ {: perform:n :}
   perform 0= if k exit then
   state GATE? 0= if k exit then
   k 0= if k exit then
   line STR:DATA 0 HEADER-BLANK? 0= if k exit then
   state GATE-BLOCK 0= if drop k exit then {: block:str :}
   perform N>RECORD {: r:^ :}
   [: r RECORD-EASY @ state block GATE-CALL ;] catch {: code:n :}
   code 0<> if drop code r FAULT-KEEP 0 exit then
   if k exit then
   1 state S.GATED STATE-FIELD LE:U64!
   WRITE-ERROR ;


\ HEADERS reads the capture on another task; the gate runs on PERFORM's own,
\ outside the lock.
: HEADER-BODY ( ^u8 n n n -- n ) {: src:^ size:n count:n state:n :}
   [: src size count state HEADER-TAKE ;] SHARED {: taken:n :}
   taken size count * <> if taken exit then
   src taken >str state GATE-ANSWER ;
' HEADER-BODY HEADER-WRITE-BODY !

public

\ The seconds the idle handle's last header block asks in Retry-After to wait:
\ -1 for none or a cut block, 0 for now, a past date or unreadable text.
: RETRY-AFTER ( handle -- n ) {: subject:handle :}
   subject INFO-RETRY IDLE-INFO 0 max {: seconds:n :}
   subject HANDLE-CELL STATE-GET IDLE-RETRY? if seconds else -1 then ;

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

\ Pinned class (Linux, Windows; the header says why): libcurl 8.24's own
\ errno for the transfer.
HB-TARGET-MACOS? 0= [if]
\ libcurl's errno for an idle handle's last transfer: that of the last socket
\ call of it that failed, at any address or connection it tried, 0 when none
\ did; libcurl holds the host's code, Winsock's on Windows. It names the
\ failure only beside a code that names a socket's, such as 7 or 56: a
\ transfer refused at ::1 that connected at 127.0.0.1 and then stalled answers
\ 111 beside 28.
: OS-ERRNO ( handle -- n ) INFO-OS-ERRNO IDLE-INFO OS-SOCKET:>ERRNO ;
[then]
\ System class (macOS): the errno the transfer's end settled.
HB-TARGET-MACOS? [if]
\ The errno the idle handle's last transfer's own failing socket call set, 0
\ when none did; libcurl holds the host's code, Winsock's on Windows.
: OS-ERRNO ( handle -- n )
   {: subject:handle :}
   subject HANDLE-CELL {: easy:n :}
   easy HANDLE-BUSY? if E-STATE throw then
   easy STATE-GET S.ERRNO STATE-FIELD LE:U64@ OS-SOCKET:>ERRNO ;
[then]

private

\ A proxy libcurl cannot use is named whole in its message, user and password
\ up to an @, which a message cut to the buffer may have lost.
: CREDENTIAL? ( str -- bool ) {: cause:str :}
   cause s" @" STR:CONTAINS?  cause STR:LEN CAUSE-BYTES 1- = or ;

public

\ libcurl's message for an idle handle's last transfer, until its next one, RESET
\ or CLEANUP; empty when it gave none or one that may hold a credential.
: CAUSE$ ( handle -- str )
   {: subject:handle :}
   subject HANDLE-CELL {: easy:n :}
   easy HANDLE-BUSY? if E-STATE throw then
   easy STATE-GET S.CAUSE STATE-FIELD dup ZLEN >str {: cause:str :}
   cause CREDENTIAL? if s" " else cause then ;

\ The request bytes an idle handle's last transfer sent, 0 when it sent
\ none. libcurl 8.24 times pretransfer only for a transfer that reached DO
\ (multi.c:124), so a refused connect's time is 0; the impersonating 8.23
\ times it too, as other releases may, so only this count tells on each.
: SENT ( handle -- n ) INFO-SENT IDLE-INFO ;

\ The cookie pairs an idle handle's last request sent, a redirect's or a retry's
\ too, else 0; libcurl picks them per request, so the jar's count is not this.
: SENT-COOKIES ( handle -- n )
   {: subject:handle :}
   subject HANDLE-CELL {: easy:n :}
   easy HANDLE-BUSY? if E-STATE throw then
   easy STATE-GET S.COOKIES STATE-FIELD LE:U64@ ;

\ The bytes of the request's body an idle handle's last transfer sent.
: UPLOADED ( handle -- n ) INFO-UPLOADED IDLE-INFO ;

\ The HTTP status of an idle handle's last reply, 0 when no status came.
: RESPONSE-STATUS ( handle -- n ) INFO-STATUS IDLE-INFO ;

\ The status of the proxy's last answer to CONNECT in an idle handle's last
\ transfer, 0 when none came. libcurl clears it as a transfer starts, never
\ between the transfer's CONNECTs, so a CONNECT closed unanswered after a 407
\ in the same transfer leaves 407. A tunnel the proxy refused fails the
\ transfer as CURLE_COULDNT_CONNECT, one it closed unanswered as
\ CURLE_RECV_ERROR, on the pinned libcurl 8.24 and libcurl-impersonate's 8.23
\ alike, and macOS's system libcurl fails either with a code its version
\ picks; RESPONSE-STATUS is 0.
: CONNECT-STATUS ( handle -- n ) INFO-CONNECT-CODE IDLE-INFO ;

\ Whether an idle handle's last transfer went through a proxy, a refused
\ tunnel's included, since libcurl marks it as it picks the connection: false
\ for one PROXY! named but that went direct, as to loopback or a host
\ NO-PROXY! names. libcurl answers it from 8.7.0, so an older one, which only
\ a library on macOS can be, throws E-VERSION.
: USED-PROXY? ( handle -- bool )
   INFO-USED-PROXY s" 8.7.0" s" CURLINFO_USED_PROXY" IDLE-INFO-SINCE 0<> ;

\ The CURLAUTH bit (1 Basic, 2 Digest, 4 Negotiate) of the scheme whose
\ credentials an idle handle's last transfer's last CONNECT or request to the
\ proxy carried, 0 when it carried none or none went to the proxy; a transfer
\ that ended after a 407 picked a scheme and before the CONNECT or request it
\ asked for went out answers that scheme. A transfer failed as
\ CURLE_RECV_ERROR with CONNECT-STATUS 407 answers the scheme when it failed
\ on a CONNECT carrying credentials, closed unanswered or its own 407 cut,
\ and 0 when the cut 407 answered a CONNECT without them. libcurl answers it
\ from 8.12.0, so an older one, which only a library on macOS can be, throws
\ E-VERSION.
: PROXY-AUTH-USED ( handle -- n )
   INFO-PROXY-AUTH-USED s" 8.12.0" s" CURLINFO_PROXYAUTH_USED" IDLE-INFO-SINCE ;

\ Whether an idle handle's last transfer received its reply's whole header
\ block; a 1xx block, a followed redirect's or a proxy's is not the reply's.
: HEADERS-ENDED? ( handle -- bool )
   {: subject:handle :}
   subject HANDLE-CELL {: easy:n :}
   easy HANDLE-BUSY? if E-STATE throw then
   subject easy STATE-GET IDLE-ENDED? ;

\ The HTTP version of an idle handle's last reply, libcurl's
\ CURL_HTTP_VERSION_*: 1 1.0, 2 1.1, 3 2, 30 3; 0 for none.
: HTTP-VERSION ( handle -- n ) INFO-VERSION IDLE-INFO ;

\ The still-coded body bytes an idle handle's last transfer received, less
\ the read a limit or failure cut short.
: RECEIVED ( handle -- n ) INFO-RECEIVED IDLE-INFO ;

\ The microseconds from an idle handle's last transfer's start to its first
\ byte received, 0 when a sent request got none; meaningless when SENT is 0.
: FIRST-BYTE-US ( handle -- n ) INFO-FIRST-BYTE IDLE-INFO ;

\ The address an idle handle's last transfer ended at, after every redirect
\ libcurl followed; with no transfer yet, the URL! address, empty with none.
\ The text is libcurl's, valid until the handle's next URL!, request, RESET
\ or CLEANUP.
: EFFECTIVE-URL$ ( handle -- str )
   {: subject:handle :}
   subject HANDLE-CELL {: easy:n :}
   easy HANDLE-BUSY? if E-STATE throw then
   INFO-CELL CELL-CLEAR
   easy INFO-URL INFO-CELL GETINFO-CELL CURLE-OK <> if E-RESULT throw then
   INFO-CELL LE:U64@ dup 0= if drop s" " exit then
   >BYTES dup ZLEN >str ;


private

\ Pinned class (Linux, Windows; the header says why): no errno mark, and
\ REJECTED-RC reads the transfer's connections.
HB-TARGET-MACOS? 0= [if]
\ PERFORM's record is its own, outside the table, and the callback appends on
\ this task, growing the vector; what that growth throws is rethrown here.
: PERFORM-IN ( ^record n n ^VEC:vector<u8> -- fetch-result )
   {: r:^ easy:n limit:n v:^ :}
   r limit v WINDOW-INIT
   MODE-CALLER r RECORD-MODE !
   easy r RECORD-EASY !
   easy STATE-GET {: state:n :}
   r FFI:>CELL state S.PERFORM STATE-FIELD LE:U64!
   [: easy r state TRANSFER ;]
   [: 0 state S.PERFORM STATE-FIELD LE:U64! ;] finally {: code:n :}
   easy state code REJECTED-RC {: rc:n :}
   state ENDED-NOW
   easy DATA-CLEAR {: clear-rc:n :}
   r PERFORM-HALTED? if CURLE-ABORTED FETCH-FAILED exit then
   r RECORD-THROW @ {: fault:n :}
   fault 0<> if r TEXT-TAKE fault REASON:THROW-KEPT then
   rc r CLOSED? state STATE-GATED@ or BODY-RC clear-rc FIRST-ERROR
   state CAPTURE-RC FIRST-ERROR {: outcome:n :}
   outcome CURLE-OK <> if outcome FETCH-FAILED exit then
   easy STATUS-TRY {: status:n valid:bool :}
   valid 0= if E-RESULT throw then
   VALID-WHOLE state STATE-VALID!
   status r RECORD-LEN @ r CLOSED? FETCH-RESULT ;

public

\ Runs the transfer on this task, appending at most len body bytes to the
\ vector; a gate HEADER-GATE! set may end it at the reply's header block. A
\ TASK:HALT ends it within about a second, before its result: the task unwinds,
\ or answers failed CURLE_ABORTED_BY_CALLBACK where termination is deferred.
: PERFORM ( handle len ^VEC:vector<u8> -- fetch-result )
   {: subject:handle limit:len v:^ :}
   subject HANDLE-CELL {: easy:n :}
   limit LEN>N 0 AT-LEAST
   easy HANDLE-BUSY? if E-STATE throw then
   easy STATE-GET STATE-BEGIN
   [type] record [: easy limit LEN>N v PERFORM-IN ;] MEM:WITH-RECORD ;
[then]
\ System class (macOS): the errno is marked as the transfer starts and
\ settled as it ends.
HB-TARGET-MACOS? [if]
\ PERFORM's record is its own, outside the table, and the callback appends on
\ this task, growing the vector; what that growth throws is rethrown here.
: PERFORM-IN ( ^record n n ^VEC:vector<u8> -- fetch-result )
   {: r:^ easy:n limit:n v:^ :}
   r limit v WINDOW-INIT
   MODE-CALLER r RECORD-MODE !
   easy r RECORD-EASY !
   easy STATE-GET {: state:n :}
   r FFI:>CELL state S.PERFORM STATE-FIELD LE:U64!
   [: easy r state TRANSFER ;]
   [: 0 state S.PERFORM STATE-FIELD LE:U64! ;] finally {: code:n :}
   code easy ERRNO-SETTLE
   state code REJECTED-RC {: rc:n :}
   state ENDED-NOW
   easy DATA-CLEAR {: clear-rc:n :}
   r PERFORM-HALTED? if CURLE-ABORTED FETCH-FAILED exit then
   r RECORD-THROW @ {: fault:n :}
   fault 0<> if r TEXT-TAKE fault REASON:THROW-KEPT then
   rc r CLOSED? state STATE-GATED@ or BODY-RC clear-rc FIRST-ERROR
   state CAPTURE-RC FIRST-ERROR {: outcome:n :}
   outcome CURLE-OK <> if outcome FETCH-FAILED exit then
   easy STATUS-TRY {: status:n valid:bool :}
   valid 0= if E-RESULT throw then
   VALID-WHOLE state STATE-VALID!
   status r RECORD-LEN @ r CLOSED? FETCH-RESULT ;

public

\ Runs the transfer on this task, appending at most len body bytes to the
\ vector; a gate HEADER-GATE! set may end it at the reply's header block. A
\ TASK:HALT ends it within about a second, before its result: the task unwinds,
\ or answers failed CURLE_ABORTED_BY_CALLBACK where termination is deferred.
: PERFORM ( handle len ^VEC:vector<u8> -- fetch-result )
   {: subject:handle limit:len v:^ :}
   subject HANDLE-CELL {: easy:n :}
   limit LEN>N 0 AT-LEAST
   easy HANDLE-BUSY? if E-STATE throw then
   easy STATE-GET STATE-BEGIN
   easy ERRNO-MARK
   [type] record [: easy limit LEN>N v PERFORM-IN ;] MEM:WITH-RECORD ;
[then]


\ Gives up the caller's uncollected transfer as a halted owner does; another
\ task's is E-STATE. A later use is a use-after-free the type does not catch.
: CLEANUP ( handle -- ) {: subject:handle :}
   subject HANDLE-CELL {: easy:n :}
   easy HANDLE-BUSY? if easy OWNED-INDEX ABANDON then
   easy STATE-GET {: state:n :}
   easy state OWN-MULTI-FREE
   easy EASY-CLEANUP
   state STATE-DESTROY ;

;package
