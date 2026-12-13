\ form-test.f - HTML:FORM-REQUEST on form-test-prado.html, the quick search and
\ the result list's form of the French state's procurement portal, cut down and
\ with a made-up page state, on form-test-aspx.html, an ASP.NET search with
\ made-up values, and on a page of rarer cases. Each request expected is the one
\ Chromium made of the same page with the same values set and button pressed.
\ Run: bin/hb --load src/lib/html/form-test.f </dev/null

require src/lib/test/assert.f
require src/lib/adt/option.f
require src/lib/embed.f
require src/lib/heap.f
require src/lib/reason.f
require src/lib/html.f
require src/lib/html/form.f
require src/lib/string-option.f
require src/lib/vector.f

package HTML-FORM-TEST
private

s" form-test-prado.html" EMBED:FILE PRADO
s" form-test-prado.txt" EMBED:FILE PRADO-BODY
s" form-test-aspx.html" EMBED:FILE ASPX
s" form-test-aspx.txt" EMBED:FILE ASPX-BODY

: FOUND ( option<HTML:node> -- HTML:node )
   MATCH option
      none OF s" a form is found" T-FAIL-AS 1 throw ENDOF
      some OF ENDOF
   ;MATCH ;

: SET ( str str ^VEC:vector<HTML:entry> -- )
   {: name:str value:str v:^ :}
   name value OPTION:SOME HTML-ENTRY:MAKE v VEC:PUSH ! ;

: CLEAR ( str ^VEC:vector<HTML:entry> -- )
   {: name:str v:^ :}
   name OPTION:NONE HTML-ENTRY:MAKE v VEC:PUSH ! ;

: POST= ( HTML:request str str -- )
   {: url:str body:str :}
   MATCH HTML:request
      get OF drop s" the form is posted" T-FAIL-AS ENDOF
      post OF body T$= url T$= ENDOF
   ;MATCH ;

\ A POST whose body holds the text.
: POST-WITH ( HTML:request str str -- )
   {: url:str part:str :}
   MATCH HTML:request
      get OF drop s" the form is posted" T-FAIL-AS ENDOF
      post OF part STR:CONTAINS? TTRUE url T$= ENDOF
   ;MATCH ;

: GET= ( HTML:request str -- )
   {: url:str :}
   MATCH HTML:request
      get OF url T$= ENDOF
      post OF 2drop s" the form is a GET" T-FAIL-AS ENDOF
   ;MATCH ;

\ Submits the form, or presses the button, at the path in a page read from the
\ address, with the entries the first quotation sets, and hands the request to
\ the second.
: SUBMITTED
   ( str str str [ ^VEC:vector<HTML:entry> -- ] [ HTML:request -- ] -- )
   {: page:str from:str path:str fill check :}
   page s" " HTML:OPEN {: d:HTML:document :}
   HEAP:ALLOCATOR 0 [type] HTML:entry VEC:NEW {: given:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   given fill execute
   [: d HTML:ROOT path HTML:FIND FOUND from given out HTML:FORM-REQUEST
      check execute ;]
   [: out VEC:DELETE given VEC:DELETE d HTML:DELETE ;] finally ;

\ ---- PRADO ---------------------------------------------------------------

: PORTAL$ ( -- str )
   s" https://www.marches-publics.gouv.fr/?page=Entreprise.EntrepriseAdvancedSearch&AllCons" ;

: PAGE-SIZE$ ( -- str ) s" ctl0$CONTENU_PAGE$resultSearch$listePageSizeTop" ;

: POSTBACK ( ^VEC:vector<HTML:entry> -- )
   {: v:^ :}
   s" PRADO_POSTBACK_TARGET" PAGE-SIZE$ v SET
   s" PRADO_POSTBACK_PARAMETER" s" " v SET
   PAGE-SIZE$ s" 20" v SET ;

: KEYWORD ( ^VEC:vector<HTML:entry> -- )
   {: v:^ :} s" keyWord" s\" fibre optique & \xC3\xA9nergie" v SET ;

: PRADO-CASES ( -- )
   s" a postback sends the page's state, its own fields last" T-LABEL
   PRADO PORTAL$ s" //form[@name='main_form']"
   [: POSTBACK ;] [: PORTAL$ PRADO-BODY POST= ;] SUBMITTED
   s" a GET form's entries are its address's query" T-LABEL
   PRADO PORTAL$ s" //form[@method='get']"
   [: KEYWORD ;]
   [: s" https://www.marches-publics.gouv.fr/espace-entreprise/search?keyWord=fibre+optique+%26+%C3%A9nergie" GET= ;]
   SUBMITTED ;

\ ---- ASP.NET -------------------------------------------------------------

: SEARCH$ ( -- str ) s" https://buyer.example/dir/Search.aspx?lang=en" ;

: PRESSING ( str [ ^VEC:vector<HTML:entry> -- ] [ HTML:request -- ] -- )
   {: path:str fill check :}
   ASPX s" https://buyer.example/dir/start?x=1#main" path fill check SUBMITTED ;

: CRITERIA ( ^VEC:vector<HTML:entry> -- )
   {: v:^ :}
   s" ctl00$Main$chkMine" s" on" v SET
   s" ctl00$Main$txtTitle" s" a+b" v SET
   s" ctl00$Main$lstCategory" s" 71" v SET
   s" ctl00$Main$lstCategory" s" 90" v SET ;

: NOTHING-CHOSEN ( ^VEC:vector<HTML:entry> -- )
   {: v:^ :}
   s" ctl00$Main$lstCategory" v CLEAR
   s" ctl00$Main$chkOpen" v CLEAR ;

: REJECTED ( str n -- )
   {: path:str code:n :}
   [: path [: drop ;] [: drop ;] PRESSING ;] code TTHROWSQ ;

: ASPX-CASES ( -- )
   s" each control sends what a browser sends, only one button" T-LABEL
   s" //*[@name='ctl00$Main$btnSearch']" [: CRITERIA ;] [: SEARCH$ ASPX-BODY POST= ;] PRESSING
   s" an image button sends where it was pressed" T-LABEL
   s" //*[@name='ctl00$Main$btnGo']" [: drop ;]
   [: SEARCH$ s" &ctl00%24Main%24fileList=&ctl00%24Main%24btnGo.x=0&ctl00%24Main%24btnGo.y=0&__VIEWSTATEGENERATOR=" POST-WITH ;]
   PRESSING
   s" a button's own action is the request's" T-LABEL
   s" //*[@name='ctl00$Main$btnList']" [: drop ;]
   [: s" https://buyer.example/dir/List.aspx" s" &ctl00%24Main%24btnList=list&__VIEWSTATEGENERATOR=" POST-WITH ;]
   PRESSING
   s" a box is unticked and a list left with nothing chosen" T-LABEL
   s" //form" [: NOTHING-CHOSEN ;]
   [: SEARCH$ s" &ctl00%24Main%24ddlRegion=All+regions&ctl00%24Main%24ddlStatus=1&ctl00%24Main%24rblKind=goods&ctl00%24Main%24chkDates=on&" POST-WITH ;]
   PRESSING
   s" a multipart form, a disabled button and a node that is no form" T-LABEL
   s" //*[@name='ctl00$Main$btnUpload']" HTML:E-ENCTYPE REJECTED
   s" //*[@name='ctl00$Main$btnSave']" HTML:E-FORM REJECTED
   s" //select" HTML:E-FORM REJECTED ;

\ ---- rarer cases ---------------------------------------------------------

: RARE$ ( -- str )
   s\" <base href=\"/app/\"><form id=f action=\" find?old=1#x \" method=GET><input name=u type=url value=\" http://a/ \"><input name=t value=\"a\nb\"><input type=hidden name=h value=\"c\nd\"><INPUT TYPE=RADIO NAME=r VALUE=1 CHECKED><input type=radio name=r value=2 checked><select name=s><option selected>1<option selected>2</select><select name=d><option selected disabled>1<option>2</select><select name=o><optgroup disabled><option>1</optgroup><option>2</select><input value=n><noscript><input name=n value=1></noscript><template><input name=p value=1></template><input type=hidden name=_charset_><input name=x form=g value=1><button name=b value=1>1</button><button name=b value=2 formaction=\\two>2</button><input type=image alt=go></form><i id=g></i>" ;

\ What the node at the path sends to the address: the form's entries, then more.
: RARE= ( str str str -- )
   {: path:str url:str more:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: want:^ :}
   url want VEC:APPEND
   s" ?u=http%3A%2F%2Fa%2F&t=ab&h=c%0D%0Ad&r=2&s=2&o=2&_charset_=UTF-8" want VEC:APPEND
   more want VEC:APPEND
   RARE$ s" https://buyer.example/dir/start" path [: drop ;]
   [: want VEC:BYTES GET= ;] SUBMITTED
   want VEC:DELETE ;

: RARE-CASES ( -- )
   s" a base, line ends, two checked radios, a disabled choice" T-LABEL
   s" //form" s" https://buyer.example/app/find" s" " RARE=
   s" the second button of a name" T-LABEL
   s" //button[2]" s" https://buyer.example/two" s" &b=2" RARE=
   s" an image button without a name" T-LABEL
   s" //input[@alt]" s" https://buyer.example/app/find" s" &x=0&y=0" RARE= ;

: REFUSED ( str n -- )
   {: page:str code:n :}
   [: page s" https://buyer.example/" s" //form" [: drop ;] [: drop ;]
      SUBMITTED ;] code TTHROWSQ ;

\ Appends n copies of `é`, two bytes each.
: ACUTES ( n ^VEC:vector<u8> -- )
   {: k:n v:^ :}
   k 0 ?do s\" \xC3\xA9" v VEC:APPEND loop ;

\ A form sent in Latin-1 whose one control holds the value is refused with the
\ value quoted as said.
: QUOTES ( str str -- )
   {: value:str said:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: page:^ :}
   s\" <form accept-charset=iso-8859-1><input name=a value=\"" page VEC:APPEND
   value page VEC:APPEND  s\" \">" page VEC:APPEND
   [: page VEC:BYTES s" https://buyer.example/" s" //form" [: drop ;] [: drop ;]
      SUBMITTED ;] catch {: code:n :}
   HTML:E-ENCTYPE REASON:TEXT$ {: got:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: want:^ :}
   s" the form is not sent in UTF-8, and holds " want VEC:APPEND
   said want VEC:APPEND
   code HTML:E-ENCTYPE T=  got want VEC:BYTES T$=
   want VEC:DELETE page VEC:DELETE ;

\ A long value is quoted to REASON:QUOTE-MOST bytes, a short one whole.
: QUOTE-CASES ( -- )
   HEAP:ALLOCATOR VEC:NEW-BYTES {: long:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: said:^ :}
   500 long ACUTES
   s" `" said VEC:APPEND  REASON:QUOTE-MOST 2 / said ACUTES  s" ...`" said VEC:APPEND
   s" a refusal quotes a bounded part of a long value" T-LABEL
   long VEC:BYTES said VEC:BYTES QUOTES
   s" a refusal quotes a short value whole" T-LABEL
   s\" caf\xC3\xA9" s\" `caf\xC3\xA9`" QUOTES
   said VEC:DELETE long VEC:DELETE ;

\ In a browser the first form of each of the first three pages has both inputs.
: UNSURE-CASES ( -- )
   s" a form in a form, with and without an element between" T-LABEL
   s" <form action=/a><form><input name=a><input name=b></form></form>" HTML:E-FORM REFUSED
   s" <form action=/a><input name=a><p><b><form><input name=b></form></b></form>" HTML:E-FORM REFUSED
   s" a form that outlasts its table" T-LABEL
   s" <table><form><tr><td><input name=a></table><input name=b></form>" HTML:E-FORM REFUSED
   s" text a form sends in another encoding than UTF-8" T-LABEL
   s\" <meta charset=windows-1251><form><input name=a value=\xC7>" HTML:E-ENCTYPE REFUSED
   s" <form accept-charset=iso-8859-1><input name=a value=&eacute;>" HTML:E-ENCTYPE REFUSED ;

\ The code submitting the page's first form throws, 0 for none.
: THROWN ( str -- n )
   {: page:str :}
   [: page s" https://buyer.example/" s" //form" [: drop ;] [: drop ;]
      SUBMITTED ;] catch ;

: REFUSAL-CASES ( -- )
   s" the codes a page is refused with" T-LABEL
   HTML:E-FORM HTML:FORM-REFUSED? TTRUE
   HTML:E-ENCTYPE HTML:FORM-REFUSED? TTRUE
   E-URI-FIRST HTML:FORM-REFUSED? TTRUE
   E-URI-LAST HTML:FORM-REFUSED? TTRUE
   s" <form action=mailto:a@buyer.example><input name=a>" THROWN
   HTML:FORM-REFUSED? TTRUE
   s" no throw, codes beside the URI's and an allocation's" T-LABEL
   0 HTML:FORM-REFUSED? TFALSE
   E-URI-FIRST 1+ HTML:FORM-REFUSED? TFALSE
   E-URI-LAST 1- HTML:FORM-REFUSED? TFALSE
   E-MEM-MAP HTML:FORM-REFUSED? TFALSE
   HTML:E-MEMORY HTML:FORM-REFUSED? TFALSE ;

public
: RUN ( -- )
   T-RESET PRADO-CASES ASPX-CASES RARE-CASES UNSURE-CASES QUOTE-CASES REFUSAL-CASES
   T-REPORT ;
;package

HTML-FORM-TEST:RUN
