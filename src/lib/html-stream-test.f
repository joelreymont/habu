require src/lib/html-stream.f
require src/lib/test/assert.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/property.f

package HTML-STREAM-TEST
private
: ADD ( str ^VEC:vector<u8> -- ) VEC:APPEND ;
: SHOW ( HTML-STREAM:stream-event ^VEC:vector<u8> -- ) {: event:HTML-STREAM:stream-event v:^ :}
   event MATCH HTML-STREAM:stream-event
      start OF {: name:str attrs:str empty:bool :}
         s" +" v ADD name v ADD s" |" v ADD attrs v ADD
         empty if s" !" v ADD then s" ;" v ADD ENDOF
      end OF {: name:str :} s" -" v ADD name v ADD s" ;" v ADD ENDOF
      text OF {: value:str raw:bool :} raw if s" R:" else s" T:" then v ADD value v ADD s" ;" v ADD ENDOF
   ;MATCH ;
: CHECK ( str str -- ) {: page:str expected:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   [: page [: v SHOW ;] HTML-STREAM:SCAN v VEC:BYTES expected T$= ;]
   [: v VEC:DELETE ;] finally ;
: CASES ( -- )
   s" tags, quoted > and / in unquoted values" T-LABEL
   s\" <P a=\"x>y\" b=/u/>z</P>" s\" +P| a=\"x>y\" b=/u/>;T:z;-P;" CHECK
   s" empty element, literal <, comments, declarations" T-LABEL
   s" <!doctype html><!--abc--><br/>x<1" s" +br|/>!;T:x;T:<;T:1;" CHECK
   s" raw tags ignore almost-matching ends; RCDATA stays identifiable" T-LABEL
   s" <script>a</scriptx><p></SCRIPT><textarea><b></textarea>" s" +script|>;R:a</scriptx><p>;-SCRIPT;+textarea|>;T:<b>;-textarea;" CHECK
   s" unterminated quoted tag is not published" T-LABEL
   s\" a<p a=\"x>" s" T:a;" CHECK
   s" unterminated comment is ignored" T-LABEL
   s" a<!--unfinished" s" T:a;" CHECK ;
TYPED-VARIABLE CONFIG PROP:config
: PROPERTY ( -- bool )
   HEAP:ALLOCATOR VEC:NEW-BYTES {: page:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: expected:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: actual:^ :}
   [: 0 64 PROP:BETWEEN 0 ?do
         5 PROP:RND% case
            0 of s" <p/>" page ADD s" +p|/>!;" expected ADD endof
            1 of s\" <a x='<>/' >" page ADD s\" +a| x='<>/' >;" expected ADD endof
            2 of s" <script>1</scriptx>2</SCRIPT>" page ADD s" +script|>;R:1</scriptx>2;-SCRIPT;" expected ADD endof
            3 of s" <!-- <p> -->" page ADD endof
            4 of s" <textarea>&x;<p></textarea>" page ADD s" +textarea|>;T:&x;<p>;-textarea;" expected ADD endof
         endcase
      loop
      page VEC:BYTES [: actual SHOW ;] HTML-STREAM:SCAN
      actual VEC:BYTES expected VEC:BYTES STR:= ;]
   [: page VEC:DELETE expected VEC:DELETE actual VEC:DELETE ;] finally ;
public
: RUN ( -- )
   T-RESET CASES
   2000 CONFIG PROP-CONFIG:COUNT ! PROP:DEFAULT-SEED CONFIG PROP-CONFIG:SEED !
   s" lexical events of generated concatenated independent tokens" T-LABEL
   CONFIG [: PROPERTY ;] PROP:CHECK TTRUE T-REPORT ;
;package
HTML-STREAM-TEST:RUN
