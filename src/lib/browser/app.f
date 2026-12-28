\ app.f - MCP-APP: an MCP App's view (ext-apps "2026-01-26") of a Habu Wasm
\ module, in two parts. The kept page, PAGE+, is app.html and app.js, all a
\ host keeps between its reads of the ui:// resource: app.html with the title
\ HTML-escaped at its <!--title--> marker, the page id at <!--page-id--> and
\ app.js as base64 at <!--app.js-->. Everything that changes with a release
\ comes from the server each time the page starts: after
\ ui/notifications/initialized the page calls the app-only tool CODE-TOOL$
\ with arguments {}, and CODE+ is that result's _meta, the page id, the code
\ id and view.html, view.js, turn.js, viewport.js, page.js, socket.js and the
\ module as base64. A page whose id is not the _meta's is older than its
\ server and does not start. The page id is the SHA-256, in lowercase hex, of
\ app.html's and app.js's bytes, so it changes exactly when app.html or
\ app.js does. The page fetches nothing and runs under ChatGPT's view CSP:
\ script-src 'self' 'wasm-unsafe-eval' 'unsafe-inline' 'unsafe-eval' blob:;
\ worker-src blob:; connect-src 'self'; img-src 'self' data:, so page.js
\ shows an SVG from a data: URL. A page's descriptor may list
\ connectDomains, which the host adds to connect-src. A server whose view is
\ its own view.js, not this one, answers CODE-TOOL$ with a _meta of its own
\ making, {"page":PAGE-ID$,"files":{FILE+ ...}}, whose view.js app.js starts.
\ TAB-PAGE+ is a host page for a browser tab, for a client that renders no
\ MCP App: tab.js, inline, hosts the app page in a sandboxed iframe and
\ carries its requests to a relay URL, as tab.js's header states.
\ STORAGE CLASS. PROCESS-WIDE: files and the page id laid down at load and only
\ read after; PAGE+, FILE+, CODE-ID+, CODE+ and TAB-PAGE+ write only the
\ caller's vector.

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/embed.f
require src/lib/memory.f
require src/lib/span.f
require src/lib/vector.f
require src/lib/arena.f
require src/lib/base64.f
require src/lib/xml.f
require src/lib/xml/write.f

package MCP-APP
private

s" app.html" EMBED:FILE HTML
s" app.js" EMBED:FILE APP
s" view.html" EMBED:FILE VIEW-HTML
s" view.js" EMBED:FILE VIEW-JS
s" viewport.js" EMBED:FILE VIEWPORT
s" turn.js" EMBED:FILE TURN
s" page.js" EMBED:FILE PAGE
s" socket.js" EMBED:FILE SOCKET
s" tab.js" EMBED:FILE TAB

\ The page id: the lowercase hex SHA-256 of app.html's bytes, then app.js's.
$40 constant ID-U
ID-U BUFFER: ID
SHA256-CTX-BYTES SCRATCH-BUFFER: SHA
$20 SCRATCH-BUFFER: DIGEST
SHA SHA256-BEGIN
SHA HTML SHA256-FEED
SHA APP SHA256-FEED
SHA DIGEST SHA256-END
DIGEST ID SHA256>HEX

\ The offset of the marker in app.html at or after the offset; each marker
\ follows the one before it.
: MARK ( str n -- n )
   {: m:str from:n :}
   HTML m from STR:FIND-SUB-FROM MATCH option
      none OF
         s" hb: src/lib/browser/app.html lacks a marker in order" EXIT-STATUS:INTERNAL die
      ENDOF
      some OF IDX>N ENDOF
   ;MATCH ;


: TITLE-MARK ( -- str )  s" <!--title-->" ;
: ID-MARK ( -- str )  s" <!--page-id-->" ;
: APP-MARK ( -- str )  s" <!--app.js-->" ;

TITLE-MARK 0 MARK constant TITLE-AT
TITLE-AT TITLE-MARK STR:LEN + constant TITLE-END
ID-MARK TITLE-END MARK constant ID-AT
ID-AT ID-MARK STR:LEN + constant ID-END
APP-MARK ID-END MARK constant APP-AT
APP-AT APP-MARK STR:LEN + constant APP-END

: GAP+ ( n n ^VEC:vector<u8> -- )
   {: from:n to:n v:^ :}
   HTML STR:DATA from + to from - >str v VEC:APPEND ;


\ The escaped title and the vector.
: COMPOSE ( str ^VEC:vector<u8> -- )
   {: t:str v:^ :}
   0 TITLE-AT v GAP+  t v VEC:APPEND
   TITLE-END ID-AT v GAP+  ID ID-U >str v VEC:APPEND
   ID-END APP-AT v GAP+  APP v BASE64:ENCODE+
   APP-END HTML STR:LEN v GAP+ ;


\ Escapes the title into a scratch vector before the page vector is touched,
\ so a title ESCAPE-TEXT rejects leaves the page vector as it was.
: ESCAPED ( str ^VEC:vector<u8> ^ARENA:arena -- )
   ARENA:ALLOCATOR {: t:str v:^ al:^ :}
   al 0 [type] u8 VEC:NEW {: s:^ :}
   t s XML:ESCAPE-TEXT
   s VEC:BYTES v COMPOSE ;


\ CODE-ID+'s files, in its order, fed to the SHA-256 context.
: FILES-FED ( ^u8 -- )
   {: sha:^ :}
   sha VIEW-HTML SHA256-FEED
   sha VIEW-JS SHA256-FEED
   sha TURN SHA256-FEED
   sha VIEWPORT SHA256-FEED
   sha PAGE SHA256-FEED
   sha SOCKET SHA256-FEED ;


\ The scratch bytes hold the SHA-256 context, then the digest; the vector
\ grows only once the digest is done.
: HASHED ( str ^VEC:vector<u8> ^u8 NUMBER:alloc-byte-len -- )
   drop {: m:str v:^ sha:^ :}
   sha SHA256-BEGIN  sha m SHA256-FEED  sha FILES-FED
   sha SHA256-CTX-BYTES + {: dg:^ :}
   sha dg SHA256-END
   v ID-U VEC:EXTEND SPAN:$ STR:DATA {: hex:^ :}
   dg hex SHA256>HEX ;

\ tab.js is inline in TAB-PAGE+'s page, where a "</" could end its script
\ element and a "<!" change how the element is read.
: INLINE ( str -- )
   {: s:str :}
   s s" </" STR:CONTAINS?  s s" <!" STR:CONTAINS?  or if
      s" hb: src/lib/browser/tab.js holds </ or <!" EXIT-STATUS:INTERNAL die
   then ;

TAB INLINE

\ The vector a host page's text before its body's attributes is appended to.
: TAB-HEAD+ ( ^VEC:vector<u8> -- )
   {: v:^ :}
   s\" <!doctype html>\n<html lang=\"en\">\n<head>\n" v VEC:APPEND
   s\" <meta charset=\"utf-8\">\n" v VEC:APPEND
   s\" <meta name=\"viewport\" content=\"width=device-width," v VEC:APPEND
   s\"  initial-scale=1\">\n<title></title>\n</head>\n<body" v VEC:APPEND ;


\ An attribute's name, its escaped value and the vector ` data-<name>="<value>"`
\ is appended to.
: DATA+ ( str str ^VEC:vector<u8> -- )
   {: name:str val:str v:^ :}
   s"  data-" v VEC:APPEND  name v VEC:APPEND  s\" =\"" v VEC:APPEND
   val v VEC:APPEND  s\" \"" v VEC:APPEND ;


\ The vector the host page's text after its body's attributes is appended to.
: TAB-TAIL+ ( ^VEC:vector<u8> -- )
   {: v:^ :}
   s\" >\n<div id=\"text\">loading</div>\n" v VEC:APPEND
   s\" <script type=\"module\">\n" v VEC:APPEND  TAB v VEC:APPEND
   s\" </script>\n</body>\n</html>\n" v VEC:APPEND ;


\ The text escaped for an attribute's value into a new vector of the
\ allocator's; the escaped bytes.
: ATTR ( str ^ALLOC:allocator -- str )
   {: t:str al:^ :}
   al 0 [type] u8 VEC:NEW {: s:^ :}
   t s XML:ESCAPE-ATTR  s VEC:BYTES ;


\ Escapes TAB-PAGE+'s values in the arena before the page vector is touched,
\ so a value ESCAPE-ATTR rejects leaves the page vector as it was.
: TAB-ESCAPED ( str str str str ^VEC:vector<u8> ^ARENA:arena -- )
   ARENA:ALLOCATOR {: uri:str url:str tool:str args:str v:^ al:^ :}
   uri al ATTR  url al ATTR  tool al ATTR  args al ATTR
   {: u:str r:str t:str a:str :}
   v TAB-HEAD+
   s" uri" u v DATA+  s" relay" r v DATA+
   s" tool" t v DATA+  s" arguments" a v DATA+
   v TAB-TAIL+ ;

public

\ The page id, PAGE+'s page's: the SHA-256 of app.html's bytes, then app.js's,
\ as 64 lowercase hex digits.
: PAGE-ID$ ( -- str )  ID ID-U >str ;

\ A file's name, its bytes and the vector a member of a CODE-TOOL$ result's
\ files is appended to: "<name>":"<the bytes as base64>". The name is
\ written as it is, so it must be printable ASCII with no " or \. The vector
\ must hold neither the name nor the bytes.
: FILE+ ( str str ^VEC:vector<u8> -- )
   {: name:str s:str v:^ :}
   s\" \"" v VEC:APPEND  name v VEC:APPEND
   s\" \":\"" v VEC:APPEND  s v BASE64:ENCODE+  s\" \"" v VEC:APPEND ;


\ The title and the vector the page is appended to; a title that is not XML
\ text is rejected and appends nothing.
: PAGE+ ( str ^VEC:vector<u8> -- )
   [: ESCAPED ;] ARENA:WITH ;


\ The app-only tool the page calls, with arguments {}, for its code.
: CODE-TOOL$ ( -- str )  s" view_code" ;

\ The app-only tool the view calls, with arguments {}, for its socket; its
\ result's _meta is {"url":"<the socket's ws: or wss: URL>","seconds":<n>},
\ the seconds after which the view asks for the URL again.
: SOCKET-TOOL$ ( -- str )  s" view_socket" ;

\ The module's bytes and the vector their code id is appended to: the SHA-256,
\ as 64 lowercase hex digits, of the module's bytes, then view.html's,
\ view.js's, turn.js's, viewport.js's, page.js's and socket.js's.
: CODE-ID+ ( str ^VEC:vector<u8> -- )
   SHA256-CTX-BYTES $20 + MEM:BYTES-ALLOC-LEN
   [: HASHED ;] MEM:WITH-BYTES ;

\ The module's bytes and the vector CODE-TOOL$'s result's _meta is appended
\ to: {"page":"<page id>","code":"<CODE-ID+>","files":{"view.html":"<base64>",
\ "view.js":…,"turn.js":…,"viewport.js":…,"page.js":…,"socket.js":…,
\ "module":…}}. The vector must not hold the module.
: CODE+ ( str ^VEC:vector<u8> -- )
   {: m:str v:^ :}
   s\" {\"page\":\"" v VEC:APPEND  ID ID-U >str v VEC:APPEND
   s\" \",\"code\":\"" v VEC:APPEND  m v CODE-ID+
   s\" \",\"files\":{" v VEC:APPEND
   s" view.html" VIEW-HTML v FILE+  s" ," v VEC:APPEND
   s" view.js" VIEW-JS v FILE+  s" ," v VEC:APPEND
   s" turn.js" TURN v FILE+  s" ," v VEC:APPEND
   s" viewport.js" VIEWPORT v FILE+  s" ," v VEC:APPEND
   s" page.js" PAGE v FILE+  s" ," v VEC:APPEND
   s" socket.js" SOCKET v FILE+  s" ," v VEC:APPEND
   s" module" m v FILE+  s" }}" v VEC:APPEND ;

\ The app page's ui:// URI, the relay URL, a tool's name, its arguments as
\ a JSON object's text and the vector a host page for a browser tab is
\ appended to. The page states the four as its body's data-uri, data-relay,
\ data-tool and data-arguments, each escaped as an attribute's value, and
\ runs tab.js as an inline module script: it reads the app page over the
\ relay, mounts it in a sandboxed iframe, answers its host requests or
\ relays them, and calls the tool once the app page is initialized,
\ posting its result to it. Each load of the page calls the tool, and again
\ when the call failed, so it must be one that may be called again. When the
\ relay answers 401, the page GETs its own address and goes on with the relay
\ URL of the page that answers. A relative relay URL is resolved against the
\ page's. The app page, an iframe's srcdoc, inherits the page's
\ Content-Security-Policy, so a policy sent with the page allows inline
\ scripts and all the app page needs, and its connect-src the page's origin.
\ A value that is not XML text is rejected and appends nothing.
: TAB-PAGE+ ( str str str str ^VEC:vector<u8> -- )
   [: TAB-ESCAPED ;] ARENA:WITH ;

;package
