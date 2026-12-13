\ form.f - the request a browser makes when a form of a page is submitted, a
\ part of package HTML (src/lib/html.f), by the HTML standard's "form
\ submission algorithm" and "constructing the entry list".
\
\ ENTRIES. Every control of the form in document order that is enabled and has
\ a name: an input's value, a checked box's or the group's last checked radio's
\ (`on` without one), a select's chosen options, a textarea's text, an empty one
\ for a file input. A button sends nothing but the one pressed, an image button
\ `x` and `y` at 0, after its name and a `.` when it has one. What a noscript or
\ template element in the form holds is no control, as where scripts run. A
\ control is the form's when its form attribute names the form, or when it has
\ none and the form is its nearest one in libxml2's tree. A browser goes by the
\ tags instead: a form lasts to its end tag, past the end of the element it is
\ in, and one that starts before that is none. So every form of a page with a
\ form end tag out of order is E-FORM, and so is a form in a form. A form the
\ page never ends goes unnoticed, and lacks here what follows the element it is
\ in or the next form's start.
\
\ GIVEN. The caller's entries of a name stand where the form's first control of
\ that name is, disabled or not, in place of all the form would send under it;
\ those of a name no control has follow the form's, as a page's script adds them.
\ One without a value keeps its name out of the request, as unticking does.
\
\ ENCODING. The request is in UTF-8. An entry outside ASCII in a form a browser
\ sends in another encoding, the page's or its accept-charset's, is E-ENCTYPE.
\
\ NOT AS A BROWSER. No script runs. An address's query and a `_charset_` field
\ are in UTF-8 whatever the form's encoding. A value is the one the page writes,
\ less the line ends a one-line input cannot hold and the white space around an
\ email's or a url's: one its type does not allow (a number input's `1,5`, a
\ date input's `01/12/2026`) is sent, where a browser sends an empty one, and a
\ range, color or submit input without one sends an empty one. A dirname
\ attribute and a textarea's hard wrap are ignored.
\
\ STORAGE CLASS. CALLER-OWNED: a request's texts lie in the caller's vector; the
\ rest is in an arena released when FORM-REQUEST returns or throws.

require src/lib/adt/option.f
require src/lib/arena.f
require src/lib/error.f
require src/lib/html.f
require src/lib/encoding.f
require src/lib/encoding/data.f
require src/lib/html/encoding.f
require src/lib/reason.f
require src/lib/span.f
require src/lib/string.f
require src/lib/uri.f
require src/lib/vector.f

package HTML

public
-10245 s" a node that is no form and no enabled submit button of one, or a form whose request a browser would not make or this page leaves unsure"
   ERROR:CODE E-FORM
-10246 s" a form sent in an encoding other than application/x-www-form-urlencoded in UTF-8"
   ERROR:CODE E-ENCTYPE

\ A name and the value sent under it, as text, not encoded; none sends nothing
\ under the name, as an unticked box does.
STRUCTURE entry DERIVE addr
   FIELD name str
   FIELD value option<str>
;STRUCTURE

\ A GET's address, its query the form's, or a POST's address and its body in
\ application/x-www-form-urlencoded.
SUMTYPE request
   VARIANT get str ;VARIANT
   VARIANT post str str ;VARIANT
;SUMTYPE

private

\ The submitter is the button pressed, or the form itself for none.
STRUCTURE submission DERIVE addr
   FIELD form node
   FIELD submitter node
   FIELD page str
   FIELD given ^VEC:vector<entry>
   FIELD entries ^VEC:vector<entry>
   FIELD arena ^ARENA:arena
;STRUCTURE
ARENA SUBMISSIONS submission

: VALUE-OF ( node str -- str ) ATTR$ drop ;

: IS? ( node str -- bool ) swap NAME$ STR:= ;

: TYPE? ( node str -- bool ) swap s" type" VALUE-OF STR:=CI ;

\ Whether the path selects any node.
: ANY? ( node str -- bool )
   FIND MATCH option
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;

\ ---- the form's controls -------------------------------------------------

: CONTROLS$ ( -- str )
   s" //*[self::input or self::button or self::select or self::textarea]" ;

\ An id names the first element that has it.
: ID? ( node str -- bool )
   {: x:node id:str :}
   id STR:LEN 0= if false exit then
   x s" id" VALUE-OF id STR:= 0= if false exit then
   x s" self::*[not(@id = preceding::*/@id or @id = ancestor::*/@id)]" ANY? ;

: OWNS? ( node node -- bool )
   {: form:node x:node :}
   x s" form" ATTR$ {: id:str tied:bool :}
   tied if form id ID? exit then
   x s" ancestor::form[1]" FIND MATCH option
      none OF false ENDOF
      some OF form = ENDOF
   ;MATCH ;

\ A disabled fieldset disables the controls in it but those in its first legend.
\ A datalist's controls send nothing, and where scripts run a noscript or
\ template element in a form holds none.
: ENABLED? ( node -- bool )
   s" self::*[not(@disabled or ancestor::datalist or ancestor::*[self::noscript or self::template][ancestor::form])][count(ancestor::fieldset[@disabled]) = count(ancestor::legend[parent::fieldset[@disabled]][not(preceding-sibling::legend)])]"
   ANY? ;

: IDLE? ( node -- bool )
   {: x:node :} x s" reset" TYPE? x s" button" TYPE? or ;

: IMAGE? ( node -- bool )
   {: x:node :} x s" input" IS? x s" image" TYPE? and ;

\ A button element whose type is missing or unknown submits.
: SUBMITS? ( node -- bool )
   {: x:node :}
   x s" button" IS? if x IDLE? 0= exit then
   x s" input" IS? x s" submit" TYPE? and  x IMAGE? or ;

: OWNER ( option<node> node node -- option<node> )
   {: found:option<node> form:node x:node :}
   form x OWNS? if form OPTION:SOME else found then ;

\ Throws where a browser's tree may give the form other controls.
: OWN-CONTROLS ( node -- )
   {: form:node :}
   form FORMS-ASTRAY NOTED?  form s" ancestor::form | .//form" ANY? or 0= if
      exit
   then
   s" the page ends a form out of order or starts one in another, so which controls are the form's is unsure; read them with HTML:EACH"
   E-FORM REASON:THROW ;

\ The form itself, or the form the button submits.
: SUBMITTED ( node -- node )
   {: x:node :}
   x s" form" IS? if x exit then
   x SUBMITS? x ENABLED? and 0= if
      s" the node is neither a form nor an enabled submit button" E-FORM
      REASON:THROW
   then
   OPTION:NONE x s" //form" [: x OWNER ;] EACH
   MATCH option
      none OF s" the button is in no form" E-FORM REASON:THROW ENDOF
      some OF ENDOF
   ;MATCH ;

\ ---- entries -------------------------------------------------------------

: NAMED? ( ^VEC:vector<entry> str -- bool )
   {: v:^ name:str :}
   v VEC:COUNT 0 ?do
      v i VEC:AT HTML-ENTRY:NAME @ name STR:= if true unloop exit then
   loop false ;

\ Enters the caller's entries of the name, unless they are there.
: PLACE ( str ^submission -- )
   {: name:str s:^ :}
   s SUBMISSION-ENTRIES @ {: to:^ :}
   s SUBMISSION-GIVEN @ {: from:^ :}
   to name NAMED? if exit then
   from VEC:COUNT 0 ?do
      from i VEC:AT {: f:^ :}
      f HTML-ENTRY:NAME @ name STR:= if f @ to VEC:PUSH ! then
   loop ;

: SET? ( str ^submission -- bool ) SUBMISSION-GIVEN @ swap NAMED? ;

: ENTER ( str str ^submission -- )
   {: name:str value:str s:^ :}
   name s SET? if name s PLACE exit then
   name value OPTION:SOME HTML-ENTRY:MAKE s SUBMISSION-ENTRIES @ VEC:PUSH ! ;

\ ---- a control's value ---------------------------------------------------

\ A text in the submission's arena, which stays where it is once written.
: WRITTEN ( ^submission -- ^VEC:vector<u8> )
   SUBMISSION-ARENA @ ARENA:ALLOCATOR VEC:NEW-BYTES ;

: LINE-END? ( n -- bool ) {: b:n :} b 10 = b 13 = or ;

\ The text without the bytes the quotation takes.
: WITHOUT ( str [ n -- bool ] ^submission -- str )
   {: t:str taken s:^ :}
   s WRITTEN {: v:^ :}
   0 begin dup t STR:LEN < while
      {: i:n :}
      t i taken TO {: e:n :}
      t i e BETWEEN v VEC:APPEND
      e 1+
   repeat drop
   v VEC:BYTES ;

: CONTENT ( node ^submission -- str )
   WRITTEN {: v:^ :} v TEXT v VEC:BYTES ;

\ The index past a line end at i, CR LF being one, or i when none is there.
: PAST-LINE-END ( str n -- n )
   {: t:str i:n :}
   t i BYTE-AT {: b:n :}
   b 13 = if t i 1+ BYTE-AT 10 = if i 2 + exit then then
   b LINE-END? if i 1+ else i then ;

\ HTML drops a line end right after the tag, and libxml2 keeps it.
: AREA-VALUE ( node ^submission -- str )
   CONTENT {: t:str :}
   t  t 0 PAST-LINE-END  t STR:LEN BETWEEN ;

\ The text's words, a space between each two.
: COLLAPSED ( str ^submission -- str )
   WRITTEN {: t:str v:^ :}
   t 0 PAST-WHITE begin dup t STR:LEN < while
      {: i:n :}
      t i [: WHITE? ;] TO {: e:n :}
      v VEC:COUNT 0 > if STR:SPACE v VEC:PUSH c! then
      t i e BETWEEN v VEC:APPEND
      t e PAST-WHITE
   repeat drop
   v VEC:BYTES ;

: OPTION-VALUE ( node ^submission -- str )
   {: x:node s:^ :}
   x s" value" ATTR$ if exit then drop
   x s CONTENT s COLLAPSED ;

\ A url's and an email's lose the white space around them too.
: LINE-VALUE ( node ^submission -- str )
   {: x:node s:^ :}
   x s" value" VALUE-OF [: LINE-END? ;] s WITHOUT {: t:str :}
   x s" url" TYPE? x s" email" TYPE? or if t STR:TRIM else t then ;

: HIDDEN-VALUE ( node -- str )
   {: x:node :}
   x s" name" VALUE-OF s" _charset_" STR:=CI if s" UTF-8" exit then
   x s" value" VALUE-OF ;

: CHECKED? ( node -- bool ) s" checked" ATTR$ nip ;

: BOX-VALUE ( node -- str )
   s" value" ATTR$ 0= if drop s" on" then ;

: SAME-GROUP? ( node node ^submission -- bool )
   {: y:node x:node s:^ :}
   y s" radio" TYPE? 0= if false exit then
   y s" name" VALUE-OF x s" name" VALUE-OF STR:= 0= if false exit then
   s SUBMISSION-FORM @ y OWNS? ;

\ Checking a radio button unchecks the others of its group.
: CHOSEN-RADIO? ( node ^submission -- bool )
   {: x:node s:^ :}
   x CHECKED? 0= if false exit then
   true x s" following::input[@checked]"
   [: x s SAME-GROUP? 0= and ;] EACH ;

\ An input's value and whether it is sent.
: INPUT-VALUE ( node ^submission -- str bool )
   {: x:node s:^ :}
   x s" hidden" TYPE? if x HIDDEN-VALUE true exit then
   x s" checkbox" TYPE? if x BOX-VALUE x CHECKED? exit then
   x s" radio" TYPE? if x BOX-VALUE x s CHOSEN-RADIO? exit then
   x s" file" TYPE? if s" " true exit then
   x IDLE? if s" " false exit then
   x s LINE-VALUE true ;

\ A select that takes one option has the last one marked selected, or, when it
\ shows as one line and none is marked, the first enabled. One chosen and
\ disabled is not sent.
: CHOSEN$ ( node -- str )
   s" multiple" ATTR$ nip if
      s" .//option[@selected][not(@disabled or parent::optgroup[@disabled])]"
   else
      s" (.//option[@selected])[last()][not(@disabled or parent::optgroup[@disabled])] | (self::*[not(@size > 1 or .//option[@selected])]//option[not(@disabled or parent::optgroup[@disabled])])[1]"
   then ;

: SELECT-ENTRIES ( str node ^submission -- )
   {: name:str x:node s:^ :}
   x x CHOSEN$ [: s OPTION-VALUE name swap s ENTER ;] EACH ;

: SUFFIXED ( str str ^submission -- str )
   WRITTEN {: a:str b:str v:^ :}
   a v VEC:APPEND b v VEC:APPEND v VEC:BYTES ;

: BUTTON-ENTRIES ( str node ^submission -- )
   {: name:str x:node s:^ :}
   x s SUBMISSION-SUBMITTER @ = 0= if exit then
   x IMAGE? if
      name STR:LEN 0= if name else name s" ." s SUFFIXED then {: to:str :}
      to s" x" s SUFFIXED s" 0" s ENTER
      to s" y" s SUFFIXED s" 0" s ENTER exit
   then
   name x s" value" VALUE-OF s ENTER ;

: CONTROL-ENTRIES ( str node ^submission -- )
   {: name:str x:node s:^ :}
   x s" select" IS? if name x s SELECT-ENTRIES exit then
   x s" textarea" IS? if name x s AREA-VALUE s ENTER exit then
   x SUBMITS? if name x s BUTTON-ENTRIES exit then
   x s" input" IS? 0= if exit then
   x s INPUT-VALUE {: value:str sent:bool :}
   sent if name value s ENTER then ;

: CONTROL ( node ^submission -- )
   {: x:node s:^ :}
   x s" name" VALUE-OF {: name:str :}
   name STR:LEN 0= x IMAGE? 0= and if exit then
   s SUBMISSION-FORM @ x OWNS? 0= if exit then
   name s SET? if name s PLACE exit then
   x ENABLED? if name x s CONTROL-ENTRIES then ;

: ENTRIES ( ^submission -- )
   {: s:^ :}
   s SUBMISSION-FORM @ CONTROLS$ [: s CONTROL ;] EACH
   s SUBMISSION-GIVEN @ {: v:^ :}
   v VEC:COUNT 0 ?do v i VEC:AT HTML-ENTRY:NAME @ s PLACE loop ;

\ ---- method and address --------------------------------------------------

\ The submitter's attribute of the first name, else the form's of the second.
: SETTING ( ^submission str str -- str )
   {: s:^ over-name:str name:str :}
   s SUBMISSION-SUBMITTER @ over-name ATTR$ if exit then drop
   s SUBMISSION-FORM @ name VALUE-OF ;

: URLENCODED ( ^submission -- )
   s" formenctype" s" enctype" SETTING {: t:str :}
   t s" multipart/form-data" STR:=CI t s" text/plain" STR:=CI or 0= if exit then
   REASON:OPEN s" the form is posted as " REASON:APPEND
   t REASON:APPEND  E-ENCTYPE REASON:STOP ;

\ Whether the form is posted, in the encoding this file writes.
: POSTED? ( ^submission -- bool )
   {: s:^ :}
   s s" formmethod" s" method" SETTING {: m:str :}
   m s" dialog" STR:=CI if
      s" the form closes a dialog and makes no request" E-FORM REASON:THROW
   then
   m s" post" STR:=CI 0= if false exit then
   s URLENCODED true ;

: ADDRESS-BREAK? ( n -- bool ) {: b:n :} b 9 = b LINE-END? or ;

: PATH-END? ( n -- bool ) {: b:n :} b [char] ? = b [char] # = or ;

\ Writes `/` for each `\` before the query, as a browser reads it.
: SLASHED ( str -- )
   {: t:str :}
   t 0 [: PATH-END? ;] TO 0 ?do
      t i BYTE-AT [char] \ = if [char] / t STR:DATA i + c! then
   loop ;

\ The address an attribute's reference names against a base.
: RESOLVED ( str str ^submission -- str )
   {: base:str raw:str s:^ :}
   raw STR:TRIM [: ADDRESS-BREAK? ;] s WITHOUT {: r:str :}
   r SLASHED
   s WRITTEN {: v:^ :}
   v base STR:LEN r STR:LEN + 1+ VEC:EXTEND-N {: room :}
   base r room URI:RESOLVE {: k:n :}
   v VEC:BYTES 0 k STR:SLICE ;

: BASE ( ^submission -- str )
   {: s:^ :}
   s SUBMISSION-PAGE @ {: page:str :}
   s SUBMISSION-FORM @ s" //base[@href]" FIND MATCH option
      none OF page ENDOF
      some OF page swap s" href" VALUE-OF s RESOLVED ENDOF
   ;MATCH ;

\ An empty action is the page's own address, whatever its base.
: ACTION ( ^submission -- str )
   {: s:^ :}
   s s" formaction" s" action" SETTING {: a:str :}
   a STR:LEN 0= if s SUBMISSION-PAGE @ exit then
   s BASE a s RESOLVED ;

: BEFORE ( str n -- str ) STR:CUT drop drop ;

\ ---- encoding ------------------------------------------------------------

\ The text with every line end as CR LF.
: CRLF ( str ^submission -- str )
   WRITTEN {: t:str v:^ :}
   0 begin dup t STR:LEN < while
      {: i:n :}
      t i [: LINE-END? ;] TO {: e:n :}
      t i e BETWEEN v VEC:APPEND
      e t STR:LEN < if s\" \r\n" v VEC:APPEND then
      t e PAST-LINE-END
   repeat drop
   v VEC:BYTES ;

: ENCODED ( str ^submission ^VEC:vector<u8> -- )
   {: raw:str s:^ out:^ :}
   raw s CRLF {: t:str :}
   t  out t URI:FORM-LEN VEC:EXTEND-N  URI:FORM-ENCODE drop ;

: BODY ( ^submission ^VEC:vector<u8> -- )
   {: s:^ out:^ :}
   out VEC:COUNT {: from:n :}
   s SUBMISSION-ENTRIES @ {: v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT {: e:^ :}
      e HTML-ENTRY:VALUE @ MATCH option
         none OF ENDOF
         some OF {: value:str :}
            out VEC:COUNT from > if [char] & out VEC:PUSH c! then
            e HTML-ENTRY:NAME @ s out ENCODED
            [char] = out VEC:PUSH c!
            value s out ENCODED
         ENDOF
      ;MATCH
   loop ;

\ ---- the encoding it is sent in ------------------------------------------

\ Whether the form's text is sent in UTF-8: its accept-charset attribute's one
\ label says so, or it has none and the page's encoding does.
: UTF-8-FORM? ( node -- bool )
   {: form:node :}
   form s" accept-charset" ATTR$ 0= if
      drop form LEGACY-PAGE NOTED? 0= exit
   then
   ENCODING:LABEL MATCH option
      none OF false ENDOF
      some OF NO-UTF-16 ENCODING-ENCODING:UTF-8 ENCODING-ENCODING:EQ ENDOF
   ;MATCH ;

\ Throws E-ENCTYPE when the text holds a byte above $7F, quoting it as far as
\ REASON:SHOWN does: a page's control may hold any length.
: ASCII-ONLY ( str -- )
   {: t:str :}
   t 0 [: $7F > ;] TO t STR:LEN = if exit then
   REASON:OPEN s" the form is not sent in UTF-8, and holds " REASON:APPEND
   t REASON:SHOWN REASON:QUOTE  E-ENCTYPE REASON:STOP ;

\ Throws unless the entries' bytes in UTF-8 are those the form is sent in.
: SENDABLE ( ^submission -- )
   {: s:^ :}
   s SUBMISSION-FORM @ UTF-8-FORM? if exit then
   s SUBMISSION-ENTRIES @ {: v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT {: e:^ :}
      e HTML-ENTRY:NAME @ ASCII-ONLY
      e HTML-ENTRY:VALUE @ MATCH option
         none OF ENDOF
         some OF ASCII-ONLY ENDOF
      ;MATCH
   loop ;

\ The query replaces the action's own.
: GET ( ^submission str ^VEC:vector<u8> -- request )
   {: s:^ url:str out:^ :}
   out VEC:COUNT {: at:n :}
   url [char] ? BEFORE out URI:URL-ESCAPE+
   [char] ? out VEC:PUSH c!
   s out BODY
   out VEC:BYTES at out VEC:COUNT BETWEEN HTML-REQUEST:GET ;

: POST ( ^submission str ^VEC:vector<u8> -- request )
   {: s:^ url:str out:^ :}
   out VEC:COUNT {: at:n :}
   url out URI:URL-ESCAPE+
   out VEC:COUNT {: from:n :}
   s out BODY
   out VEC:BYTES at from BETWEEN
   out VEC:BYTES from out VEC:COUNT BETWEEN HTML-REQUEST:POST ;

: SUBMISSION ( node str ^VEC:vector<entry> ^ARENA:arena -- ^submission )
   {: x:node page:str given:^ a:^ :}
   x SUBMITTED {: form:node :}
   form OWN-CONTROLS
   a SUBMISSIONS-NEW {: s:^ :}
   form s SUBMISSION-FORM !
   x s SUBMISSION-SUBMITTER !
   page s SUBMISSION-PAGE !
   given s SUBMISSION-GIVEN !
   a ARENA:ALLOCATOR 0 [type] entry VEC:NEW s SUBMISSION-ENTRIES !
   a s SUBMISSION-ARENA !
   s ;

: REQUESTED ( ^submission ^VEC:vector<u8> -- request )
   {: s:^ out:^ :}
   s POSTED? {: posted:bool :}
   s ACTION [char] # BEFORE {: url:str :}
   s ENTRIES
   s SENDABLE
   s url out posted if POST else GET then ;

public

\ The request a form makes: the form element, submitted as a script does, or its
\ submit button, pressed; the http(s) address its page was read from; the
\ caller's entries; and the vector the request's texts are appended to, in which
\ they last until it moves or is deleted, and in which no entry's text may lie.
\ An action that is no http(s) address throws as URI:RESOLVE does.
: FORM-REQUEST
   ( node str ^VEC:vector<entry> ^VEC:vector<u8> -- request )
   {: out:^ :}
   [: SUBMISSION out REQUESTED ;] ARENA:WITH ;

\ Whether FORM-REQUEST threw the code for what the page holds: the form
\ (E-FORM), its encoding (E-ENCTYPE) or its action's address (E-URI-FIRST to
\ E-URI-LAST); any other code is no fault of the page.
: FORM-REFUSED? ( n -- bool )
   {: code:n :}
   code E-FORM =  code E-ENCTYPE = or
   code E-URI-LAST >= code E-URI-FIRST <= and or ;

;package
