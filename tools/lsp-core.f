\ lsp-core.f - the Habu language server: the Language Server Protocol on stdin
\ and stdout, for any client. MAIN reads framed messages, holds each until its
\ turn, sorts it and acts on it, until the client's exit or the end of input.
\ Full sync, positions in UTF-16 units. PROCESS-GLOBAL: the reader, the
\ buffers and the documents belong to the server's one task.
\
\ Messages are served in the order they came, and the first one held is served
\ only once no more input waits, so the messages behind a request are read
\ before its work starts. A running server answers a request -32800, doing none
\ of its work, when a $/cancelRequest naming its id was read behind it (a string
\ id by its decoded text, a number by its JSON text), and a request about a
\ document's text -32801 when a didChange of that document was. References and
\ rename read the waiting input again before each file check and before the
\ answer, serving none: -32800 for a cancel of them, else -32801 for a change of
\ any open document, since each check reads them all. The check under way
\ finishes and a message begun is read whole, so how soon such a request stops
\ has no bound. A cancel is otherwise an unknown notification and stops no
\ running check. The end of input and a framing fault come after the messages
\ held, even when a request read them: it is answered and those served first.
\
\ A running server checks the documents and publishes their diagnostics; each
\ check reads every other open document's text in place of its file. Opening
\ or changing a document leaves it waiting, with every open document whose
\ last completed check read its file. A save leaves every open document
\ waiting: the loader finds files on disk, and a saved file may be one a check
\ could not find or one that now precedes the file it found. Closing one
\ publishes an empty list, drops its definitions and leaves waiting each
\ document whose last check read its file. The document to check now is the
\ next one waiting after the last checked, while the server runs, no message
\ waits or is held and reading is not over. A check then takes a document's
\ newest text, and the versions published only rise.

require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/span.f
require src/lib/memory.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/byte-buffer.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/fd.f
require src/lib/process.f
require src/lib/adt/option.f
require src/lib/uri.f
require src/lib/content-length.f
require src/lib/json.f
require src/lib/json-rpc.f
require src/lib/reason.f
require tools/lsp-docs.f
require tools/lsp-text.f
require tools/lsp-defs.f
require tools/lsp-diag.f
require tools/lsp-check.f
require tools/lsp-symbols.f
require tools/lsp-outline.f
require tools/lsp-definition.f
require tools/lsp-hover.f
require tools/lsp-highlight.f
require tools/lsp-tokens.f
require tools/lsp-completion.f
require tools/lsp-links.f
require tools/lsp-workspace.f
require tools/lsp-references.f
require tools/lsp-rename.f
require src/core/exit-status.f
require src/lib/adt/nullable.f
require src/lib/json/write.f
require src/lib/json/read.f
require src/lib/json/value.f

package LSP
using SPAN
using MEM
using JSON
using JSON-RPC
using CONTENT-LENGTH
using LSP-DOCS

public

-9400 constant E-LSP-FIRST
-9401 constant E-LSP-LAST
-9400 s" params lack a member the server reads, hold one of another kind or one it does not take"
   ERROR:CODE E-LSP-PARAMS
-9401 s" a request or notification names a document that is not open: send didOpen for it first"
   ERROR:CODE E-LSP-NOT-OPEN

-32002 constant NOT-INITIALIZED          \ LSP's ServerNotInitialized
-32800 constant REQUEST-CANCELLED        \ LSP's RequestCancelled
-32801 constant CONTENT-MODIFIED         \ LSP's ContentModified
-32803 constant REQUEST-FAILED           \ LSP's RequestFailed
\ The longest body taken, room for a document's whole text escaped. A header
\ that announces more is rejected before any of the body is read.
64 1024 * 1024 * constant MAX-BODY

private

1 constant FULL-SYNC                     \ TextDocumentSyncKind.Full

ENUM state starting running shut-down ;ENUM
1 LAYOUT-BUFFER STATE-BUF state

LINE-CAP 2 + constant HEAD-BYTES          \ a header line and its CR LF
create HEAD-BLOCK HEAD-BYTES SCRATCH-ALLOT
\ The reader's buffer.
: HEAD-BUF ( -- SPAN:span<u8> ) HEAD-BLOCK HEAD-BYTES SPAN:MAKE ;
TYPED-VARIABLE REPLY-OUT ^VEC:vector<u8>  \ a reply's bytes, grown as it is written
TYPED-VARIABLE INPUT CONTENT-LENGTH:reader
TYPED-VARIABLE BODY-SPAN SPAN:span<u8>
TYPED-VARIABLE URI-B ^VEC:vector<u8> SCRATCH-ONLY \ a URI the params name, decoded
TYPED-VARIABLE PATH-SPAN SPAN:span<u8>
TYPED-VARIABLE TEXT-B ^VEC:vector<u8> SCRATCH-ONLY \ a document's text, decoded
TYPED-VARIABLE QUERY-B ^VEC:vector<u8> SCRATCH-ONLY \ workspace/symbol's query, decoded
TYPED-VARIABLE NAME-B ^VEC:vector<u8> SCRATCH-ONLY \ a rename's newName, decoded
variable AT-SLOT                         \ a request's document,
variable AT-LINE                          \ its line
variable AT-CHAR                          \ and character,
variable AT-BYTE                          \ and the byte they name in its text
TYPED-VARIABLE HOVER-MD bool              \ whether the client takes hovers as Markdown
TYPED-VARIABLE WITH-DECL bool             \ whether a references request includes the declaration
TYPED-VARIABLE W JSON:writer
variable TEXT-LEN                         \ the last change's text length, -1 before one is read
variable LAST-CHECKED                     \ the slot checked last, -1 before any
TYPED-VARIABLE HELD-B ^VEC:vector<u8> SCRATCH-ONLY \ the bodies of the messages held, back to back,
DYNAMIC-BUFFER HELD-ENDS n                \ where each one ends there,
variable HELD-COUNT                       \ how many are held,
variable HELD-NEXT                        \ and the first of them not yet served
TYPED-VARIABLE ID-B ^VEC:vector<u8> SCRATCH-ONLY \ a request's string id, decoded
TYPED-VARIABLE KEPT-ID SPAN:span<u8>      \ a request's id, copied out of the held bodies
TYPED-VARIABLE AT-END bool                \ whether the input has ended,
variable FAULT                            \ and the throw a read of it took, 0 while none has,
TYPED-VARIABLE FAULT-B nullable<VEC:vector<u8>> SCRATCH-ONLY \ with the text that throw stated

: STATE! ( state -- )  0 STATE-BUF ! ;
: STATE@ ( -- state )  0 STATE-BUF @ ;

: RUNNING? ( -- bool )
   STATE@ MATCH state
      starting OF false ENDOF
      running OF true ENDOF
      shut-down OF false ENDOF
   ;MATCH ;

\ The exit code, for exit and the end of input alike: 0 once the client has
\ asked for shutdown, else 1; the end of input before shutdown also says so on
\ stderr. Any other throw, a framing fault or a closed stdout among them, stops
\ the server with one stderr line naming it and EXIT-STATUS:UNCAUGHT.
: EXIT-CODE ( -- n )
   STATE@ MATCH state
      starting OF 1 ENDOF
      running OF 1 ENDOF
      shut-down OF 0 ENDOF
   ;MATCH ;

: ROOM ( ^SPAN:span<u8> n -- )
   {: v n:n :}
   v @ LEN n >= if exit then
   v @ FREE-SPAN
   n BYTES-ALLOC-LEN ALLOC-SPAN v ! ;

\ ---- replies -----------------------------------------------------------------

: WRITER ( -- ^JSON:writer )
   W REPLY-OUT @ JSON:OPEN ;

: SENT ( ^JSON:writer -- )
   {: w :}
   w WRITTEN$ {: s:str :}
   w JSON:CLOSE
   FD:STDOUT s SEND ;

: REPLY-NULL ( JSON:value -- )
   {: i :}
   WRITER i RESULT WRITE-NULL END SENT ;

: REPLY-ERROR ( JSON:value n str -- )
   {: i code:n m :}
   WRITER i code m ERROR SENT ;

: REPLY-CAPABILITIES ( JSON:value -- )
   {: i :}
   WRITER i RESULT
   WRITE-OBJECT-START
      s" capabilities" WRITE-KEY WRITE-OBJECT-START
         s" positionEncoding" s" utf-16" WRITE-FIELD-S WRITE-COMMA
         s" textDocumentSync" WRITE-KEY WRITE-OBJECT-START
            s" openClose" true WRITE-FIELD-BOOL WRITE-COMMA
            s" change" FULL-SYNC WRITE-FIELD-U WRITE-COMMA
            s" save" WRITE-KEY WRITE-OBJECT-START
               s" includeText" false WRITE-FIELD-BOOL
            WRITE-OBJECT-END
         WRITE-OBJECT-END WRITE-COMMA
         s" completionProvider" WRITE-KEY WRITE-OBJECT-START WRITE-OBJECT-END WRITE-COMMA
         s" definitionProvider" true WRITE-FIELD-BOOL WRITE-COMMA
         s" declarationProvider" true WRITE-FIELD-BOOL WRITE-COMMA
         s" referencesProvider" true WRITE-FIELD-BOOL WRITE-COMMA
         s" renameProvider" WRITE-KEY WRITE-OBJECT-START
            s" prepareProvider" true WRITE-FIELD-BOOL
         WRITE-OBJECT-END WRITE-COMMA
         s" hoverProvider" true WRITE-FIELD-BOOL WRITE-COMMA
         s" documentHighlightProvider" true WRITE-FIELD-BOOL WRITE-COMMA
         s" documentSymbolProvider" true WRITE-FIELD-BOOL WRITE-COMMA
         s" documentLinkProvider" WRITE-KEY WRITE-OBJECT-START WRITE-OBJECT-END WRITE-COMMA
         LSP-TOKENS:LEGEND WRITE-COMMA
         s" workspaceSymbolProvider" true WRITE-FIELD-BOOL
      WRITE-OBJECT-END WRITE-COMMA
      s" serverInfo" WRITE-KEY WRITE-OBJECT-START
         s" name" s" habu" WRITE-FIELD-S
      WRITE-OBJECT-END
   WRITE-OBJECT-END
   END SENT ;

\ ---- params ------------------------------------------------------------------

\ Absent params throw E-LSP-PARAMS.
: PARAMS ( option<JSON:value> -- JSON:value )
   MATCH option
      none OF E-LSP-PARAMS throw ENDOF
      some OF ENDOF
   ;MATCH ;

\ A value other than an object, null included, throws E-LSP-PARAMS.
: OBJECT ( JSON:value -- JSON:value )
   {: v :}
   v JSON:OBJECT? 0= if E-LSP-PARAMS throw then
   v ;

: MEMBER-OF ( JSON:value str -- JSON:value )
   JSON:FIND MATCH option
      none OF E-LSP-PARAMS throw ENDOF
      some OF ENDOF
   ;MATCH ;

\ The value of the params' member KEY.
: PARAM ( option<JSON:value> str -- JSON:value )
   {: p k:str :}
   p PARAMS OBJECT k MEMBER-OF ;

\ The value of params.textDocument's member KEY.
: DOC-PARAM ( option<JSON:value> str -- JSON:value )
   {: p k:str :}
   p s" textDocument" PARAM OBJECT k MEMBER-OF ;

\ A string's text, decoded into the vector.
: STRING-OF ( JSON:value ^VEC:vector<u8> -- str )
   {: v out:^ :}
   v JSON:STRING? 0= if E-LSP-PARAMS throw then
   out 0 VEC:RESIZE
   v out JSON:APPEND-STRING
   out VEC:BYTES ;

\ A whole number; one no cell holds throws E-MEMBER with its rejection.
: INT-OF ( JSON:value -- n )
   {: v :}
   v JSON:INTEGRAL? 0= if E-LSP-PARAMS throw then
   v JSON:>N ;

: DOC-STRING ( option<JSON:value> str ^VEC:vector<u8> -- str )
   {: p k v :}
   p k DOC-PARAM v STRING-OF ;

: DOC-URI ( option<JSON:value> -- str )  s" uri" URI-B @ DOC-STRING ;

: DOC-VERSION ( option<JSON:value> -- n )  s" version" DOC-PARAM INT-OF ;

\ The file path a URI names, which is never longer than the URI.
: PATH ( str -- str )
   {: u :}
   PATH-SPAN u str> nip ROOM
   u PATH-SPAN @ URI:FILE>PATH {: n:n :}
   PATH-SPAN @ SPAN:$ str> drop n >str ;

\ A range is incremental sync, not offered.
: CHANGE ( JSON:value -- )
   OBJECT {: c :}
   c s" range" JSON:MEMBER? if E-LSP-PARAMS throw then
   c s" text" MEMBER-OF TEXT-B @ STRING-OF STR:LEN TEXT-LEN ! ;

: CHANGES ( option<JSON:value> -- )
   s" contentChanges" PARAM {: a :}
   a JSON:ARRAY? 0= if E-LSP-PARAMS throw then
   -1 TEXT-LEN !
   a [: CHANGE ;] JSON:EACH
   TEXT-LEN @ 0 < if E-LSP-PARAMS throw then ;

: OPEN-SLOT ( str -- n )
   DOC-FIND MATCH option
      none OF E-LSP-NOT-OPEN throw ENDOF
      some OF ENDOF
   ;MATCH ;

\ ---- notifications -----------------------------------------------------------

\ An editor event changes checks that consumed this path. A watched disk
\ event also changes checks stopped at this path before they could read it.
\ A document holding the path itself still supplies its editor text.
: DIRTY-DEPENDENTS ( str bool -- )
   {: path include-unread:bool :}
   DOC-SLOTS 0 ?do
      i DOC-LIVE? if
         i DOC-CANON$ path STR:= 0= if
            include-unread if
               i path LSP-DEFS:DEFS-DEPENDS?
            else
               i path LSP-DEFS:DEFS-READ?
            then if i DOC-DIRTY then
         then
      then
   loop ;

: READERS-DIRTY-PATH ( str -- )  false DIRTY-DEPENDENTS ;

: READERS-DIRTY ( n -- )  DOC-CANON$ READERS-DIRTY-PATH ;

\ Each handler reads all of its params before it changes a document, so one
\ that throws has changed nothing.
: DID-OPEN ( option<JSON:value> -- option<JSON:value> )
   {: p :}
   p DOC-URI {: u :}
   u PATH {: a :}
   p DOC-VERSION {: v:n :}
   p s" text" TEXT-B @ DOC-STRING {: t :}
   u v a t DOC-OPEN
   u OPEN-SLOT READERS-DIRTY
   p ;

: DID-CHANGE ( option<JSON:value> -- option<JSON:value> )
   {: p :}
   p DOC-URI OPEN-SLOT {: slot:n :}
   p DOC-VERSION {: v:n :}
   p CHANGES
   slot v TEXT-B @ VEC:BYTES DOC-CHANGE
   slot READERS-DIRTY
   p ;

: DID-CLOSE ( option<JSON:value> -- option<JSON:value> )
   {: p :}
   p DOC-URI OPEN-SLOT {: slot:n :}
   slot LSP-DIAG:RETRACT
   slot READERS-DIRTY
   slot LSP-DEFS:DEFS-DROP
   slot DOC-CLOSE
   p ;

: WATCHED-URI ( JSON:value -- )
   URI-B @ STRING-OF PATH
   SOURCE-ROOT:CANONICAL drop
   true DIRTY-DEPENDENTS ;

: WATCH-CHANGE ( JSON:value -- )
   OBJECT s" uri" JSON:FIND MATCH option
      none OF ENDOF
      some OF WATCHED-URI ENDOF
   ;MATCH ;

: DID-WATCH ( option<JSON:value> -- option<JSON:value> )
   {: p :}
   p s" changes" PARAM {: a :}
   a JSON:ARRAY? 0= if E-LSP-PARAMS throw then
   a [: WATCH-CHANGE ;] JSON:EACH
   p ;

\ The throws that come of params the server cannot apply: a notification is
\ left unapplied, the server's stderr line naming the method, the code and the
\ rejection's text when it has one, and a request is answered -32602. Any other
\ stops the server.
: IGNORABLE? ( n -- bool )
   {: code:n :}
   code E-LSP-PARAMS =  code E-LSP-NOT-OPEN = or  code E-MEMBER = or
   code E-PATH-RANGE = or  code E-PATH-NUL = or
   code E-URI-LAST >= code E-URI-FIRST <= and or ;

: GUARDED ( str option<JSON:value> [ option<JSON:value> -- option<JSON:value> ] -- )
   {: m p q :}
   p q catch {: code:n :} drop
   code REASON:TEXT$ {: why :}
   code 0= if exit then
   code IGNORABLE? 0= if code throw then
   SB-RESET s" lsp: ignored " SB-APPEND m SB-APPEND
   s" : throw " SB-APPEND code FMT:SB-INT
   why str> nip 0<> if s" : " SB-APPEND why SB-APPEND then
   10 SB-APPEND-C
   FD:STDERR SB$ FD:WRITE-FULL ;

\ Only a running server takes a notification other than exit; the rest are
\ dropped, as unknown ones always are. One the server cannot apply (params it
\ cannot read, a URI that names no file here, a document not open) changes
\ nothing, and one stderr line says why, since a notification has no reply. A
\ response from the client is dropped: the server asks nothing.
: NOTIFIED ( JSON:value option<JSON:value> -- )
   {: ms p :}
   ms s" exit" JSON:STRING= if s" " EXIT-CODE die then
   RUNNING? 0= if exit then
   ms s" textDocument/didOpen" JSON:STRING= if
      ms JSON:TEXT$ p [: DID-OPEN ;] GUARDED exit
   then
   ms s" textDocument/didChange" JSON:STRING= if
      ms JSON:TEXT$ p [: DID-CHANGE ;] GUARDED exit
   then
   ms s" textDocument/didClose" JSON:STRING= if
      ms JSON:TEXT$ p [: DID-CLOSE ;] GUARDED exit
   then
   ms s" textDocument/didSave" JSON:STRING= if DOC-DIRTY-ALL exit then
   ms s" workspace/didChangeWatchedFiles" JSON:STRING= if
      ms JSON:TEXT$ p [: DID-WATCH ;] GUARDED
   then ;

\ ---- held messages -----------------------------------------------------------

: HELD? ( -- bool )  HELD-NEXT @ HELD-COUNT @ < ;

: HELD$ ( n -- str )
   {: k:n :}
   k 0= if 0 else k 1- HELD-ENDS @ then {: at:n :}
   HELD-B @ VEC:BYTES str> drop at +
   k HELD-ENDS @ at - >str ;

: HOLD ( str -- )
   HELD-B @ VEC:APPEND
   HELD-COUNT @ 1+ HELD-ENDS-RESERVE
   HELD-B @ VEC:COUNT HELD-COUNT @ HELD-ENDS !
   1 HELD-COUNT +! ;

\ The params of the held notification k when its method is NAME.
: NOTICE? ( n str -- option<JSON:value> bool )
   {: k:n name :}
   k HELD$ >MESSAGE MATCH JSON-RPC:message
      request OF drop drop drop OPTION:NONE false ENDOF
      notification OF
         {: m p :} p m name JSON:STRING=
      ENDOF
      success OF drop drop OPTION:NONE false ENDOF
      failure OF drop drop OPTION:NONE false ENDOF
      invalid OF drop 2drop drop OPTION:NONE false ENDOF
   ;MATCH ;

\ What a cancel's id is matched against for the request with this id: a
\ string's decoded text, in ID-B, and true; else its JSON text and false.
: ID-KEY ( JSON:value -- str bool )
   {: id :}
   id JSON:STRING? 0= if id JSON:TEXT$ false exit then
   id ID-B @ STRING-OF true ;

: ID-IS? ( JSON:value str bool -- bool )
   {: id k:str str:bool :}
   id JSON:STRING? if str if id k JSON:STRING= exit then false exit then
   str if false exit then
   id JSON:TEXT$ k STR:= ;

: ID-SAME? ( JSON:value str bool -- bool )
   {: p k:str str:bool :}
   p JSON:OBJECT? 0= if false exit then
   p s" id" JSON:FIND MATCH option
      none OF false ENDOF
      some OF k str ID-IS? ENDOF
   ;MATCH ;

\ Whether params.id is the id this key gives: a string with this decoded text
\ when STR is true, else a value with this JSON text.
: ID-PARAM? ( option<JSON:value> str bool -- bool )
   {: p k:str str:bool :}
   p MATCH option
      none OF false ENDOF
      some OF k str ID-SAME? ENDOF
   ;MATCH ;

: CANCELLED? ( JSON:value -- bool )
   ID-KEY {: k str:bool :}
   HELD-COUNT @ HELD-NEXT @ ?do
      i s" $/cancelRequest" NOTICE? if
         k str ID-PARAM? if true unloop exit then
      else drop then
   loop
   false ;

\ Whether the URI is a string, then decoded into URI-B.
: URI-NAMED? ( JSON:value -- bool )
   {: u :}
   u JSON:STRING? 0= if false exit then
   u URI-B @ STRING-OF str> 2drop
   true ;

\ Whether the params' textDocument.uri is a string, then decoded into URI-B.
: NAMED? ( JSON:value -- bool )
   s" /textDocument/uri" JSON:AT MATCH option
      none OF false ENDOF
      some OF URI-NAMED? ENDOF
   ;MATCH ;

: URI-SLOT ( option<JSON:value> -- n )
   MATCH option
      none OF false ENDOF
      some OF NAMED? ENDOF
   ;MATCH
   0= if -1 exit then
   URI-B @ VEC:BYTES DOC-FIND MATCH option
      none OF -1 ENDOF
      some OF ENDOF
   ;MATCH ;

: CHANGED? ( n -- bool )
   {: slot:n :}
   HELD-COUNT @ HELD-NEXT @ ?do
      i s" textDocument/didChange" NOTICE? if
         URI-SLOT slot = if true unloop exit then
      else drop then
   loop
   false ;

\ The canonical path of the document the params name, in the slot under
\ them, so the quotation under catch leaves the types it was given.
: EDIT-PATH ( str option<JSON:value> -- str option<JSON:value> )
   {: path p :}
   p DOC-URI PATH SOURCE-ROOT:CANONICAL drop  p ;

: EDIT-NOTICE? ( n str [ str -- bool ] -- bool )
   {: k:n name affected :}
   k name NOTICE? 0= if drop false exit then
   {: p :}
   s" " p [: EDIT-PATH ;] catch {: code:n :}
   code 0<> if
      drop drop
      code IGNORABLE? if false exit then
      code throw
   then
   drop affected execute ;

\ A queued editor notification whose path the request actually uses.
: HELD-EDITED? ( [ str -- bool ] -- bool )
   {: affected :}
   HELD-COUNT @ HELD-NEXT @ ?do
      i s" textDocument/didOpen" affected EDIT-NOTICE?
      if true unloop exit then
      i s" textDocument/didChange" affected EDIT-NOTICE?
      if true unloop exit then
      i s" textDocument/didClose" affected EDIT-NOTICE?
      if true unloop exit then
      i s" textDocument/didSave" affected EDIT-NOTICE?
      if true unloop exit then
   loop
   false ;

: REQUEST-DEPENDS? ( str -- bool )
   {: path :}
   AT-SLOT @ DOC-CANON$ path STR:= if true exit then
   AT-SLOT @ path LSP-DEFS:DEFS-DEPENDS? ;

\ ---- input -------------------------------------------------------------------

: SETTLED? ( -- bool )  FAULT @ 0<> AT-END @ or ;

: RECEIVE ( n -- )
   {: len:n :}
   BODY-SPAN len ROOM
   INPUT BODY-SPAN @ BODY
   BODY-SPAN @ len TAKE SPAN:$ HOLD ;

\ Whether stdin holds input, or its end, a poll that a signal cut short asked
\ again.
: POLLED? ( -- bool )
   begin FD:STDIN 0 >MS PROCESS:POLL-IN COUNT>N dup FD:EINTR# negate = while drop repeat
   0<> ;

\ Whether a message waits: begun in the reader's buffer, or on stdin; or
\ reading is over, which the loop then acts on.
: INPUT? ( -- bool )
   SETTLED? if true exit then
   INPUT PENDING? if true exit then
   POLLED? ;

: READ-MESSAGE ( -- )
   INPUT NEXT-LENGTH MATCH option
      none OF true AT-END ! ENDOF
      some OF RECEIVE ENDOF
   ;MATCH ;

\ SETTLE's throw of FAULT is a new throw, so a record the caught one carried is
\ sent here.
: READ-ON ( -- )
   SETTLED? if exit then
   [: READ-MESSAGE ;] catch {: code:n :}
   code REASON:KEEP {: why :}
   code 0<> REJECTION:CARRIED? and if REJECTION:SEND-SAVED then
   code FAULT !
   code 0= if exit then
   FAULT-B @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   why FAULT-B ! ;

\ A message begun is read whole, which waits for the rest of it.
: READ-WAITING ( -- )
   begin INPUT? SETTLED? 0= and while READ-ON repeat ;

\ ---- requests ----------------------------------------------------------------

: READ? ( JSON:value option<JSON:value> [ option<JSON:value> -- option<JSON:value> ] -- bool )
   {: i p q :}
   p q catch {: code:n :} drop
   code REASON:TEXT$ {: why :}
   code 0= if true exit then
   code IGNORABLE? 0= if code throw then
   why str> nip 0= if s" invalid params" else why then {: msg :}
   i INVALID-PARAMS msg REPLY-ERROR
   false ;

: QUERY! ( option<JSON:value> -- option<JSON:value> )
   {: p :}
   p s" query" PARAM QUERY-B @ STRING-OF str> 2drop
   p ;

: QUERY$ ( -- str )  QUERY-B @ VEC:BYTES ;

: SYMBOLS ( JSON:value option<JSON:value> -- )
   {: i p :}
   i p [: QUERY! ;] READ? 0= if exit then
   WRITER i RESULT QUERY$ LSP-SYMBOLS:ANSWER END SENT ;

: POSITION-INT ( option<JSON:value> str -- n )
   {: p k:str :}
   p s" position" PARAM OBJECT k MEMBER-OF INT-OF {: v:n :}
   v 0 < if E-LSP-PARAMS throw then
   v ;

: SLOT! ( option<JSON:value> -- option<JSON:value> )
   {: p :}
   p DOC-URI OPEN-SLOT AT-SLOT !
   p ;

: POSITION! ( option<JSON:value> -- option<JSON:value> )
   {: p :}
   p SLOT! s" line" POSITION-INT AT-LINE !
   p s" character" POSITION-INT AT-CHAR !
   p ;

\ Checks the document in this slot now, as its turn: the next check due is of
\ a waiting document after it.
: CHECK-NOW ( n -- )  dup LAST-CHECKED ! -1 LSP-CHECK:RUN-AT ;

\ Checks the document in this slot first if it waits for a check, so a request
\ about it is answered from the text the client asked about: LSP orders a
\ request after the changes sent before it.
: CHECK-WAITING ( n -- )
   dup DOC-DIRTY? if CHECK-NOW exit then
   dup LSP-DEFS:DEFS-INPUTS-FRESH? 0= if CHECK-NOW exit then
   dup LSP-DEFS:DEFS-UNREAD-RETRY? if CHECK-NOW else drop then ;

: AT-BYTE! ( -- )
   AT-SLOT @ DOC-TEXT$ LSP-TEXT:TEXT!
   AT-LINE @ AT-CHAR @ LSP-TEXT:OFFSET-AT AT-BYTE ! ;

\ Whether no change to the document in AT-SLOT was read behind the request;
\ else it is answered -32801, since it asked about the text the change
\ replaces, and false.
: UNCHANGED? ( JSON:value -- bool )
   {: i :}
   AT-SLOT @ CHANGED? 0= [: REQUEST-DEPENDS? ;] HELD-EDITED? 0= and if true exit then
   i CONTENT-MODIFIED s" content modified" REPLY-ERROR
   false ;

\ Only a check that still owns positions can have stale inputs for a request.
: CURRENT-INPUTS-FRESH? ( n -- bool )
   dup LSP-DEFS:DEFS-CURRENT? 0= if drop true exit then
   LSP-DEFS:DEFS-INPUTS-FRESH? ;

\ A request rechecks a stale root once. A completed check's positions require
\ fresh inputs.
: CHECK-CURRENT? ( JSON:value -- bool )
   {: i :}
   AT-SLOT @ CHECK-WAITING
   READ-WAITING
   i UNCHANGED? 0= if false exit then
   AT-SLOT @ CURRENT-INPUTS-FRESH? if true exit then
   i CONTENT-MODIFIED s" content modified" REPLY-ERROR
   false ;

: DOCUMENT? ( JSON:value option<JSON:value> -- bool )
   {: i p :}
   i p [: SLOT! ;] READ? 0= if false exit then
   i UNCHANGED? ;

: POSITION? ( JSON:value option<JSON:value> -- bool )
   {: i p :}
   i p [: POSITION! ;] READ? 0= if false exit then
   i UNCHANGED? ;

: AT-READ? ( JSON:value option<JSON:value> -- bool )
   {: i p :}
   i p POSITION? 0= if false exit then
   i CHECK-CURRENT? 0= if false exit then
   AT-BYTE!
   true ;

: DEFINITION ( JSON:value option<JSON:value> -- )
   {: i p :}
   i p AT-READ? 0= if exit then
   WRITER i RESULT AT-SLOT @ AT-BYTE @ LSP-DEFINITION:ANSWER END SENT ;

: DOCUMENT-SYMBOLS ( JSON:value option<JSON:value> -- )
   {: i p :}
   i p DOCUMENT? 0= if exit then
   i CHECK-CURRENT? 0= if exit then
   WRITER i RESULT AT-SLOT @ LSP-OUTLINE:ANSWER END SENT ;

: HOVER ( JSON:value option<JSON:value> -- )
   {: i p :}
   i p AT-READ? 0= if exit then
   WRITER i RESULT AT-SLOT @ AT-BYTE @ HOVER-MD @ LSP-HOVER:ANSWER END SENT ;

: HIGHLIGHT ( JSON:value option<JSON:value> -- )
   {: i p :}
   i p AT-READ? 0= if exit then
   WRITER i RESULT AT-SLOT @ AT-BYTE @ LSP-HIGHLIGHT:ANSWER END SENT ;

: SEMANTIC-TOKENS ( JSON:value option<JSON:value> -- )
   {: i p :}
   i p DOCUMENT? 0= if exit then
   i CHECK-CURRENT? 0= if exit then
   WRITER i RESULT AT-SLOT @ LSP-TOKENS:ANSWER END SENT ;

: WITH-DECL! ( option<JSON:value> -- option<JSON:value> )
   {: p :}
   p s" context" PARAM OBJECT s" includeDeclaration" MEMBER-OF {: d :}
   d JSON:BOOL? 0= if E-LSP-PARAMS throw then
   d JSON:>BOOL WITH-DECL !
   p ;

: REFS! ( option<JSON:value> -- option<JSON:value> )  POSITION! WITH-DECL! ;

: NEW-NAME! ( option<JSON:value> -- option<JSON:value> )
   {: p :}
   p s" newName" PARAM NAME-B @ STRING-OF str> 2drop
   p ;

: NEW-NAME$ ( -- str )  NAME-B @ VEC:BYTES ;

: RENAME! ( option<JSON:value> -- option<JSON:value> )  POSITION! NEW-NAME! ;

\ The request's id copied out of the held bodies, which reading input during
\ a check can grow and move.
: KEEP-ID ( JSON:value -- JSON:value )
   JSON:TEXT$ str> {: a:^ u:n :}
   KEPT-ID u ROOM
   a u >str KEPT-ID @ SPAN:COPY
   KEPT-ID @ SPAN:$ str> drop u >str JSON:PARSE ;

: GATHER-CHANGED? ( -- bool )
   [: LSP-REFERENCES:TOUCHES? ;] HELD-EDITED? ;

: HALTED? ( JSON:value -- bool )
   {: id :}
   READ-WAITING
   id CANCELLED? if
      id REQUEST-CANCELLED s" request cancelled" REPLY-ERROR
      true exit
   then
   GATHER-CHANGED? AT-SLOT @ CURRENT-INPUTS-FRESH? 0= or if
      id CONTENT-MODIFIED s" content modified" REPLY-ERROR
      true exit
   then
   false ;

: GATHERED-FROM? ( n JSON:value -- bool )
   {: k:n id :}
   LSP-REFERENCES:PRIMITIVE? if
      id HALTED? if false exit then
      k LSP-REFERENCES:PREPARE-WAVE
      LSP-REFERENCES:RUN-WAVE
      id HALTED? if drop false exit then
      LSP-REFERENCES:APPLY-WAVE
      true exit
   then
   LSP-REFERENCES:SUBJECT-N k ?do
      id HALTED? if false unloop exit then
      i LSP-REFERENCES:GATHER
   loop
   true ;

: GATHERED? ( JSON:value -- bool )
   {: id :}
   0 begin
      dup id GATHERED-FROM? 0= if drop false exit then
      drop LSP-REFERENCES:SUBJECT-N
   LSP-REFERENCES:MORE? 0= until
   drop
   id HALTED? if false exit then
   LSP-REFERENCES:SETTLE
   true ;

: REFERENCES ( JSON:value option<JSON:value> -- )
   {: i p :}
   i p [: REFS! ;] READ? 0= if exit then
   i UNCHANGED? 0= if exit then
   i CHECK-CURRENT? 0= if exit then
   AT-BYTE!
   AT-SLOT @ AT-BYTE @ WITH-DECL @ LSP-REFERENCES:SELECT
   LSP-REFERENCES:REJECTED? if
      i REQUEST-FAILED LSP-REFERENCES:BLOCKED$ REPLY-ERROR
      exit
   then
   i GATHERED? 0= if exit then
   LSP-REFERENCES:UNCOVERED? if WRITER LSP-REFERENCES:WARNING END SENT then
   WRITER i RESULT LSP-REFERENCES:ANSWER END SENT ;

: RENAMEABLE? ( JSON:value -- bool )
   {: i :}
   AT-SLOT @ LSP-REFERENCES:RENAME-VERIFIED? 0= if
      i REQUEST-FAILED LSP-REFERENCES:BLOCKED$ REPLY-ERROR
      false exit
   then
   LSP-REFERENCES:REJECTED? if
      i REQUEST-FAILED LSP-REFERENCES:BLOCKED$ REPLY-ERROR
      false exit
   then
   LSP-REFERENCES:FOUND? 0= if i REPLY-NULL false exit then
   LSP-REFERENCES:PRIMITIVE? if
      i REQUEST-FAILED LSP-REFERENCES:PRIMITIVE-RENAME$ REPLY-ERROR
      false exit
   then
   LSP-REFERENCES:CONSTRUCTOR? if
      i REQUEST-FAILED LSP-REFERENCES:CONSTRUCTOR-RENAME$ REPLY-ERROR
      false exit
   then
   LSP-REFERENCES:SPELT? 0= if
      i REQUEST-FAILED LSP-REFERENCES:UNSPELT$ REPLY-ERROR
      false exit
   then
   LSP-REFERENCES:EXPORT? if
      i REQUEST-FAILED LSP-REFERENCES:EXPORT$ REPLY-ERROR
      false exit
   then
   true ;

\ Whether every location gathered may be edited; else the request is answered
\ -32803, and false, since a rename applies every edit or none.
: APPLIES? ( JSON:value -- bool )
   {: i :}
   LSP-REFERENCES:SPELT? 0= if
      i REQUEST-FAILED LSP-REFERENCES:UNSPELT$ REPLY-ERROR
      false exit
   then
   LSP-REFERENCES:RE-EXPORTED? if
      i REQUEST-FAILED LSP-REFERENCES:RE-EXPORT$ REPLY-ERROR
      false exit
   then
   LSP-REFERENCES:UNCOVERED? if
      i REQUEST-FAILED
      s" Rename not applied" LSP-REFERENCES:UNCOVERED$
      REPLY-ERROR
      false exit
   then
   NEW-NAME$ LSP-RENAME:QUALIFIED-WHY$ {: w :}
   w str> nip 0<> if i REQUEST-FAILED w REPLY-ERROR false exit then
   true ;

: PREPARE-RENAME ( JSON:value option<JSON:value> -- )
   {: i p :}
   i p AT-READ? 0= if exit then
   AT-SLOT @ AT-BYTE @ LSP-REFERENCES:PLACE
   i RENAMEABLE? 0= if exit then
   WRITER i RESULT AT-SLOT @ AT-BYTE @ LSP-RENAME:PREPARED END SENT ;

: RENAME ( JSON:value option<JSON:value> -- )
   {: i p :}
   i p [: RENAME! ;] READ? 0= if exit then
   i UNCHANGED? 0= if exit then
   NEW-NAME$ LSP-RENAME:WHY$ {: w :}
   w str> nip 0<> if i REQUEST-FAILED w REPLY-ERROR exit then
   i CHECK-CURRENT? 0= if exit then
   AT-BYTE!
   AT-SLOT @ AT-BYTE @ true LSP-REFERENCES:SELECT
   i RENAMEABLE? 0= if exit then
   i GATHERED? 0= if exit then
   i APPLIES? 0= if exit then
   WRITER i RESULT NEW-NAME$ LSP-RENAME:ANSWER END SENT ;

: COMPLETION ( JSON:value option<JSON:value> -- )
   {: i p :}
   i p POSITION? 0= if exit then
   AT-BYTE!
   AT-SLOT @ LAST-CHECKED !
   AT-SLOT @ AT-BYTE @ LSP-CHECK:RUN-AT
   READ-WAITING
   i UNCHANGED? 0= if exit then
   AT-SLOT @ CURRENT-INPUTS-FRESH? 0= if
      i CONTENT-MODIFIED s" content modified" REPLY-ERROR exit
   then
   WRITER i RESULT AT-SLOT @ LSP-COMPLETION:ANSWER END SENT ;

: DOCUMENT-LINKS ( JSON:value option<JSON:value> -- )
   {: i p :}
   i p DOCUMENT? 0= if exit then
   i CHECK-CURRENT? 0= if exit then
   WRITER i RESULT AT-SLOT @ LSP-LINKS:ANSWER END SENT ;

\ Whether the format is markdown; the walk goes on until one is.
: MARKDOWN-STEP ( bool JSON:value -- bool bool )
   {: v :} drop
   v s" markdown" JSON:STRING= dup 0= ;

: LISTS-MARKDOWN? ( JSON:value -- bool )
   {: formats :}
   formats JSON:ARRAY? 0= if false exit then
   false formats [: MARKDOWN-STEP ;] JSON:EACH-WHILE ;

: FORMATS-MARKDOWN? ( JSON:value -- bool )
   s" /capabilities/textDocument/hover/contentFormat" JSON:AT
   MATCH option
      none OF false ENDOF
      some OF LISTS-MARKDOWN? ENDOF
   ;MATCH ;

: MARKDOWN? ( option<JSON:value> -- bool )
   MATCH option
      none OF false ENDOF
      some OF FORMATS-MARKDOWN? ENDOF
   ;MATCH ;

\ A workspace root by its URI string; one that names no file here is passed
\ over.
: ROOT-AT ( JSON:value -- )
   URI-B @ STRING-OF {: u :}
   [: u PATH LSP-WORKSPACE:ROOT+ ;] catch {: code:n :}
   code 0= if exit then
   code E-PATH-RANGE =  code E-PATH-NUL = or
   code E-URI-LAST >= code E-URI-FIRST <= and  or 0= if code throw then ;

\ A string URI as a workspace root; any other value is passed over.
: URI-ROOT ( JSON:value -- )
   {: u :}
   u JSON:STRING? if u ROOT-AT then ;

: FOLDER ( JSON:value -- )
   {: f :}
   f JSON:OBJECT? 0= if exit then
   f s" uri" JSON:FIND MATCH option
      none OF ENDOF
      some OF URI-ROOT ENDOF
   ;MATCH ;

: FOLDER-LIST ( JSON:value -- bool )
   {: a :}
   a JSON:ARRAY? 0= if false exit then
   a [: FOLDER ;] JSON:EACH
   true ;

\ Whether the params list workspace folders, each taken as a root.
: FOLDERS? ( JSON:value -- bool )
   s" /workspaceFolders" JSON:AT MATCH option
      none OF false ENDOF
      some OF FOLDER-LIST ENDOF
   ;MATCH ;

\ The workspace folders when the params list them, else the root URI.
: ROOTS! ( JSON:value -- )
   {: p :}
   p FOLDERS? if exit then
   p s" /rootUri" JSON:AT MATCH option
      none OF ENDOF
      some OF URI-ROOT ENDOF
   ;MATCH ;

: WORKSPACE! ( option<JSON:value> -- )
   MATCH option
      none OF ENDOF
      some OF ROOTS! ENDOF
   ;MATCH ;

: INITIALIZE! ( option<JSON:value> -- option<JSON:value> )
   {: p :}
   p MARKDOWN? HOVER-MD !
   p WORKSPACE!
   p ;

: STARTING-REQUEST ( JSON:value JSON:value option<JSON:value> -- )
   {: i m p :}
   m s" initialize" JSON:STRING= if
      i p [: INITIALIZE! ;] READ? 0= if exit then
      i REPLY-CAPABILITIES
      construct state running STATE!
   else
      i NOT-INITIALIZED s" server not initialized" REPLY-ERROR
   then ;

: RUNNING-REQUEST ( JSON:value JSON:value option<JSON:value> -- )
   {: i m p :}
   i CANCELLED? if
      i REQUEST-CANCELLED s" request cancelled" REPLY-ERROR
      exit
   then
   m s" shutdown" JSON:STRING= if
      i REPLY-NULL
      construct state shut-down STATE!
      exit
   then
   m s" initialize" JSON:STRING= if
      i INVALID-REQUEST s" server already initialized" REPLY-ERROR
      exit
   then
   m s" workspace/symbol" JSON:STRING= if i p SYMBOLS exit then
   m s" textDocument/documentSymbol" JSON:STRING= if i p DOCUMENT-SYMBOLS exit then
   m s" textDocument/definition" JSON:STRING= if i p DEFINITION exit then
   m s" textDocument/declaration" JSON:STRING= if i p DEFINITION exit then
   m s" textDocument/references" JSON:STRING= if i p REFERENCES exit then
   m s" textDocument/prepareRename" JSON:STRING= if i p PREPARE-RENAME exit then
   m s" textDocument/rename" JSON:STRING= if i p RENAME exit then
   m s" textDocument/hover" JSON:STRING= if i p HOVER exit then
   m s" textDocument/documentHighlight" JSON:STRING= if i p HIGHLIGHT exit then
   m s" textDocument/semanticTokens/full" JSON:STRING= if i p SEMANTIC-TOKENS exit then
   m s" textDocument/completion" JSON:STRING= if i p COMPLETION exit then
   m s" textDocument/documentLink" JSON:STRING= if i p DOCUMENT-LINKS exit then
   i METHOD-NOT-FOUND s" method not found" REPLY-ERROR ;

: REQUESTED ( JSON:value JSON:value option<JSON:value> -- )
   {: held m p :}
   held KEEP-ID {: i :}
   STATE@ MATCH state
      starting OF i m p STARTING-REQUEST ENDOF
      running OF i m p RUNNING-REQUEST ENDOF
      shut-down OF i INVALID-REQUEST s" server shut down" REPLY-ERROR ENDOF
   ;MATCH ;

\ ---- the loop ----------------------------------------------------------------

: DISPATCH ( JSON-RPC:message -- )
   MATCH JSON-RPC:message
      request OF REQUESTED ENDOF
      notification OF NOTIFIED ENDOF
      success OF drop drop ENDOF
      failure OF drop drop ENDOF
      invalid OF {: c:n w:^ wu:n i :} i c w wu >str REPLY-ERROR ENDOF
   ;MATCH ;

\ The first held message served. It is passed before it is dispatched, so the
\ messages held behind it are the ones from HELD-NEXT on; once none is left,
\ their room is reused.
: TURN ( -- )
   HELD-NEXT @ {: k:n :}
   1 HELD-NEXT +!
   k HELD$ >MESSAGE DISPATCH
   HELD? if exit then
   0 HELD-NEXT !
   0 HELD-COUNT !
   HELD-B @ 0 VEC:RESIZE ;

: TURNS ( -- )  begin HELD? while TURN repeat ;

: ENDED ( -- )
   TURNS
   EXIT-CODE {: rc:n :}
   rc 0= if s" " EXIT-STATUS:SUCCESS die then
   s" lsp: input ended before exit" rc die ;

: DUE ( -- option<n> )
   RUNNING? 0= if OPTION:NONE exit then
   LAST-CHECKED @ DOC-NEXT-DIRTY MATCH option
      none OF OPTION:NONE ENDOF
      some OF INPUT? if drop OPTION:NONE else OPTION:SOME then ENDOF
   ;MATCH ;

: SETTLE ( -- )
   FAULT @ {: code:n :}
   code 0<> if TURNS FAULT-B @ NULLABLE:NONE FAULT-B ! code REASON:THROW-KEPT then
   AT-END @ if ENDED then ;

\ A fault in the framing stops the server, but only once the messages held
\ before it are served, as they are before the end. Either, read by a request
\ between its checks, is acted on here, once that request is answered.
: TAKE-INPUT ( -- )  READ-ON SETTLE ;

: SERVE ( -- )
   FD:STDOUT FD:FD-NOSIGPIPE!
   FD:STDERR FD:FD-NOSIGPIPE!
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW REPLY-OUT !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW HELD-B !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW URI-B !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW TEXT-B !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW QUERY-B !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW NAME-B !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ID-B !
   NULLABLE:NONE FAULT-B !
   0 HELD-COUNT !
   0 HELD-NEXT !
   false AT-END !
   0 FAULT !
   LSP-DIAG:PREPARE
   LSP-DEFS:DEFS-PREPARE
   LSP-HOVER:PREPARE
   LSP-COMPLETION:PREPARE
   LSP-LINKS:PREPARE
   false HOVER-MD !
   -1 LAST-CHECKED !
   construct state starting STATE!
   INPUT FD:STDIN HEAD-BUF MAX-BODY BIND
   begin
      HELD? if
         INPUT? if TAKE-INPUT else TURN then
      else
         DUE MATCH option
            some OF CHECK-NOW ENDOF
            none OF TAKE-INPUT ENDOF
         ;MATCH
      then
   again ;

public

: MAIN ( -- )
   [: SERVE ;] catch {: code:n :}
   REJECTION:CARRIED? if REJECTION:SEND-SAVED then
   SB-RESET s" lsp: stopped by throw " SB-APPEND code FMT:SB-INT
   SB$ code ERROR:STATUS die ;

;using
;using
;using
;using
;using
;using
;package
