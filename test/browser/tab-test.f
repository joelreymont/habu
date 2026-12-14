\ tab-test.f - MCP-APP:TAB-PAGE+, a host page for a browser tab. After a
\ prefix it appends the page, each value escaped as its data attribute's
\ value; a value that is not XML text is rejected and the vector kept.
\ test/wasm/device.f runs it, as does `bin/hb --load test/browser/tab-test.f`
\ from the tree's root. bun runs test/browser/chrome-exit-test.mjs, which needs
\ no Chrome. Chrome runs only when the test is loaded with
\ `-- --chrome`: then the --chrome check writes TAB-PAGE+'s page as tab.html
\ and MCP-APP:PAGE+ as app.html beside it, and runs tab.html in Chrome (the
\ one test/browser/find-chrome.f finds) under test/browser/tab-peer.mjs,
\ which plays the server and its relay; its line that a key pressed with no
\ click reached the app page shows the tab focused the app page's frame.

require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/test/assert.f
require test/browser/find-chrome.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/xml/scalar.f
require src/lib/browser/app.f
require src/lib/time.f

package BROWSER-TAB-TEST
private

4096 constant CAP
CAP BUFFER: OUT
CAP BUFFER: ERR
variable OUT-U
variable ERR-U
PATH-CAP BUFFER: EXE
PATH-CAP BUFFER: DIR
variable DIR-U
PATH-CAP BUFFER: FILE
PATH-CAP BUFFER: CHROME
variable CHROME-U
TYPED-VARIABLE PAGE ^VEC:vector<u8>

: PREFIX$ ( -- str )  s" HTTP/1.1 200 OK prefix|" ;
\ Each value holds what its attribute must escape; the relay URL is
\ relative, as a server states its own.
: URI$ ( -- str )  s\" ui://tab-test/app.html?view=<&>\"'" ;
: RELAY$ ( -- str )  s\" /relay?session=s'1&mark=<\">" ;
: TOOL$ ( -- str )  s" show_part" ;
: ARGS$ ( -- str )
   s\" {\"part\":\"Zürich <b>&amp;</b> 'co' \\\"x\\\"\",\n \"count\":2}" ;
: URI-ATTR$ ( -- str )
   s\" data-uri=\"ui://tab-test/app.html?view=&lt;&amp;&gt;&quot;&apos;\"" ;
: RELAY-ATTR$ ( -- str )
   s\" data-relay=\"/relay?session=s&apos;1&amp;mark=&lt;&quot;&gt;\"" ;
: TOOL-ATTR$ ( -- str )  s\" data-tool=\"show_part\"" ;
: ARGS-ATTR$ ( -- str )
   s\" data-arguments=\"{&quot;part&quot;:&quot;Zürich &lt;b&gt;&amp;amp;" ;
: ARGS-TAIL$ ( -- str )
   s\" &lt;/b&gt; &apos;co&apos; \\&quot;x\\&quot;&quot;,&#10; &quot;count&quot;:2}\"" ;
\ The app page's title, which tab.js gives the tab's page.
: TITLE$ ( -- str )  s\" Tab <part> & \"co\"" ;

: OUT$ ( -- str )  OUT OUT-U @ >str ;
: ERR$ ( -- str )  ERR ERR-U @ >str ;
: BYTES ( -- ^VEC:vector<u8> )  HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;
: PAGE$ ( -- str )  PAGE @ VEC:BYTES ;

: TAB+ ( -- )  URI$ RELAY$ TOOL$ ARGS$ PAGE @ MCP-APP:TAB-PAGE+ ;

: HOLDS ( str str -- )
   {: want:str label:str :}
   label T-LABEL  PAGE$ want STR:CONTAINS? TTRUE ;


: PAGE-CASES ( -- )
   BYTES PAGE !  PREFIX$ PAGE @ VEC:APPEND  TAB+
   s" the prefix is kept" T-LABEL
   PAGE$ PREFIX$ STR:STARTS-WITH? TTRUE
   URI-ATTR$ s" the URI is escaped into data-uri" HOLDS
   RELAY-ATTR$ s" the relay URL is escaped into data-relay" HOLDS
   TOOL-ATTR$ s" the tool's name is data-tool" HOLDS
   ARGS-ATTR$ s" the arguments are escaped into data-arguments" HOLDS
   ARGS-TAIL$ s" the arguments' LF is a character reference" HOLDS
   PAGE$ STR:LEN {: u:n :}
   s" a value that is not XML text is rejected" T-LABEL
   [: URI$ RELAY$ s\" bad\z" ARGS$ PAGE @ MCP-APP:TAB-PAGE+ ;]
   XML:E-SCALAR TTHROWSQ
   s" a rejected value leaves the vector as it was" T-LABEL
   PAGE$ STR:LEN u T=
   PAGE @ VEC:DELETE ;


: FILE! ( str str -- )
   {: s:str name:str :}
   DIR DIR-U @ >str name FILE FS:JOIN-PATH {: fu:n :}
   FILE fu >str s FS:WRITE-ALL ;


\ tab.html and app.html, written in a new directory.
: PAGES! ( -- )
   s" browser-tab" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA DIR d STR:LEN BYTE-COPY  d STR:LEN DIR-U !
   s" browser tab: pages and chrome.log in " type  d type cr
   BYTES PAGE !  TAB+  PAGE$ s" tab.html" FILE!  PAGE @ VEC:DELETE
   BYTES PAGE !  TITLE$ PAGE @ MCP-APP:PAGE+
   PAGE$ s" app.html" FILE!  PAGE @ VEC:DELETE ;


: ARG+ ( str -- )  PROC-ARGV+ ;

: SPAWN ( str -- n )
   OUT CAP >LEN  ERR CAP >LEN  TIME:FOREVER
   RUN-ARGV-CAPTURE-OUTCOME PROCESS:ENDING>RC RC>N {: outu:len erru:len rc:n :}
   outu LEN>N OUT-U !  erru LEN>N ERR-U !
   rc ;


: PEER ( -- n )
   PROC-ARGV-RESET
   s" test/browser/tab-peer.mjs" ARG+  DIR DIR-U @ >str ARG+
   MCP-APP:PAGE-ID$ ARG+  TITLE$ ARG+
   URI$ ARG+  RELAY$ ARG+  TOOL$ ARG+  ARGS$ ARG+
   s" --chrome" ARG+  CHROME CHROME-U @ >str ARG+
   s" bun" EXE RESOLVE-EXECUTABLE {: u:n :}
   EXE u >str SPAWN ;


\ chrome-exit-test.mjs prints its line only once every assertion held.
: EXIT-CASE ( -- )
   PROC-ARGV-RESET  s" test/browser/chrome-exit-test.mjs" ARG+
   s" bun" EXE RESOLVE-EXECUTABLE {: u:n :}
   EXE u >str SPAWN {: rc:n :}
   s" devtoolsPort reports Chrome's exit before its port" T-LABEL
   OUT$ s" chrome exit: rejected in " STR:STARTS-WITH? TTRUE
   s" chrome-exit-test.mjs exits 0" T-LABEL
   rc 0<> if  ERR$ type cr  then
   rc 0 T= ;


: CHROME-ASKED? ( -- bool )
   SCRIPT-ARGC 0 ?do
      i SCRIPT-ARGV$ s" --chrome" STR:= if unloop true exit then
   loop false ;

: CHROME-CASE ( -- )
   CHROME-ASKED? 0= if
      s" browser tab: Chrome cases run only with -- --chrome" type cr exit
   then
   CHROME TEST-CHROME:FIND CHROME-U !
   CHROME-U @ 0= if
      s" --chrome: Chrome is installed" T-LABEL CHROME-U @ 0<> TTRUE exit
   then
   s" browser tab: Chrome " type CHROME CHROME-U @ >str type cr
   PAGES!
   s" --chrome: the tab's page hosts the app page over the relay" T-LABEL
   PEER {: rc:n :}
   OUT$ type  ERR$ type
   rc 0 T=
   s" --chrome: a key pressed with no click after the mount reaches the app page"
   T-LABEL
   OUT$ s" Headless Chrome: tab: a key pressed with no click reached the view"
   STR:CONTAINS? TTRUE ;

public

: RUN ( -- )
   T-RESET
   PAGE-CASES
   EXIT-CASE
   CHROME-CASE
   T-REPORT ;

;package

BROWSER-TAB-TEST:RUN
