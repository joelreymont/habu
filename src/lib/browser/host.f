\ host.f - BROWSER-HOST: the browser host's page served by Habu's HTTP server; the
\ page-module turn protocol is the header of turn.js. ROUTES registers the GET
\ routes of the page's six files; the caller registers /module.wasm, every path
\ its module fetches, and starts the server.
\ STORAGE CLASS. PROCESS-WIDE: files laid down at load and only read after.

require src/lib/error.f
require src/lib/string.f
require src/lib/embed.f
require src/lib/net/http.f
require src/lib/net/http-response.f
require src/lib/net/http-router.f
require src/lib/net/http-arena.f

package BROWSER-HOST
private

s" index.html" EMBED:FILE INDEX
s" host.js" EMBED:FILE HOST-JS
s" viewport.js" EMBED:FILE VIEWPORT
s" turn.js" EMBED:FILE TURN
s" page.js" EMBED:FILE PAGE
s" mcp.js" EMBED:FILE MCP

: SEND ( HTTP:response str str -- )
   {: r:HTTP:response s:str type:str :}
   r s" Content-Type" type HTTP:HEADER!
   r s HTTP:BODY! ;

: INDEX-PAGE ( HTTP:request HTTP:response -- )
   nip INDEX s" text/html; charset=utf-8" SEND ;

: HOST-SCRIPT ( HTTP:request HTTP:response -- )
   nip HOST-JS s" text/javascript; charset=utf-8" SEND ;

: VIEWPORT-SCRIPT ( HTTP:request HTTP:response -- )
   nip VIEWPORT s" text/javascript; charset=utf-8" SEND ;

: TURN-SCRIPT ( HTTP:request HTTP:response -- )
   nip TURN s" text/javascript; charset=utf-8" SEND ;

: PAGE-SCRIPT ( HTTP:request HTTP:response -- )
   nip PAGE s" text/javascript; charset=utf-8" SEND ;

: MCP-SCRIPT ( HTTP:request HTTP:response -- )
   nip MCP s" text/javascript; charset=utf-8" SEND ;

public

: ROUTES ( -- )
   s" GET" s" /" [: INDEX-PAGE ;] HTTP:ROUTE
   s" GET" s" /host.js" [: HOST-SCRIPT ;] HTTP:ROUTE
   s" GET" s" /viewport.js" [: VIEWPORT-SCRIPT ;] HTTP:ROUTE
   s" GET" s" /turn.js" [: TURN-SCRIPT ;] HTTP:ROUTE
   s" GET" s" /page.js" [: PAGE-SCRIPT ;] HTTP:ROUTE
   s" GET" s" /mcp.js" [: MCP-SCRIPT ;] HTTP:ROUTE ;

;package
