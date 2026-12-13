\ http-param.f - the parameters of an HTTP field value (RFC 9110 5.6.6), as
\ Content-Type and Content-Disposition carry them after their type or token,
\ read as a recipient reads servers in the wild, more leniently than 5.6.6's
\ grammar for senders:
\   parameters      = *( OWS ";" OWS [ parameter ] )
\   parameter       = parameter-name OWS "=" OWS parameter-value
\   parameter-name  = token
\   parameter-value = quoted-string / *( any byte but ";" )
\ An unquoted value runs to the next ";" or the end, its trailing OWS cut. A
\ quoted-string (5.6.4) ends at its first DQUOTE not paired and holds any other
\ byte, a CTL too, which 5.5 lets a recipient keep inside quotes; it is
\ answered without its quotes, with `\"` read as `"` and `\\` as `\` but a `\`
\ before any other byte kept, since servers send Windows paths unescaped, and
\ what follows it up to the next ";" is skipped. A parameter with no "=" or an
\ empty name is skipped to the next ";"; only a quoted-string that never
\ closes ends the scan. Everything before the first ";" is the type or token,
\ which is skipped.
\ STORAGE CLASS. CALLER-OWNED: a value is a slice of the caller's field value,
\ or, where it holds a quoted-pair, unescaped into the caller's vector.

require src/lib/string.f
require src/lib/vector.f

package HTTP-PARAM
private

$22 constant DQUOTE
$3B constant SEMI
$3D constant EQUALS
$5C constant BACKSLASH

\ The byte at i, or 0 past the end.
: AT ( str n -- n ) {: s:str i:n :}
   i s STR:LEN < if s STR:DATA i + c@ else 0 then ;

: OWS? ( n -- bool ) dup $20 = swap 9 = or ;

: TCHAR? ( n -- bool ) {: c:n :}
   c STR:ALNUM? if true exit then
   s" !#$%&'*+-.^_`|~" c STR:COUNT-CHAR 0<> ;

: SKIP-OWS ( str n -- n ) {: s:str i:n :}
   i begin s over AT OWS? while 1+ repeat ;

: TOKEN-END ( str n -- n ) {: s:str i:n :}
   i begin s over AT TCHAR? while 1+ repeat ;

\ The first ";" at or after i, else the end.
: SEMI-FROM ( str n -- n ) {: s:str i:n :}
   i begin s over AT SEMI <>  over s STR:LEN <  and while 1+ repeat ;

\ The position after the quoted-string whose DQUOTE is at i, -1 when it never
\ closes.
: QUOTED-END ( str n -- n ) {: s:str i:n :}
   i 1+ begin
      dup s STR:LEN >= if drop -1 exit then
      s over AT DQUOTE <>
   while
      s over AT BACKSLASH = if 1+ then
      1+
   repeat 1+ ;

\ The position after the value at i: after its quoted-string, -1 when that
\ never closes, else the next ";" or the end.
: VALUE-END ( str n -- n ) {: s:str i:n :}
   s i AT DQUOTE = if s i QUOTED-END exit then
   s i SEMI-FROM ;

\ The "=" after the name at a and OWS, -1 when the name is empty or no "="
\ follows.
: EQUALS-AT ( str n -- n ) {: s:str a:n :}
   s a TOKEN-END {: e:n :}
   e a = if -1 exit then
   s e SKIP-OWS {: q:n :}
   s q AT EQUALS = if q else -1 then ;

\ The quoted-string's content q, `\"` read as `"` and `\\` as `\`, a `\` before
\ any other byte kept with it: q itself without a `\`, else its bytes unescaped
\ into v.
: UNESCAPED ( str ^VEC:vector<u8> -- str ) {: q:str v:^ :}
   q BACKSLASH STR:COUNT-CHAR 0= if q exit then
   v 0 VEC:RESIZE
   0 begin dup q STR:LEN < while
      q over AT BACKSLASH = if
         q over 1+ AT {: c:n :}
         c DQUOTE =  c BACKSLASH =  or if 1+ then
      then
      q over AT v VEC:PUSH c!
      1+
   repeat drop
   v VEC:BYTES ;

\ The value starting at a, whose quoted-string closes; an unquoted one without
\ its trailing OWS.
: VALUE-AT ( str n ^VEC:vector<u8> -- str ) {: s:str a:n v:^ :}
   s a VALUE-END {: e:n :}
   s a AT DQUOTE = if s a 1+ e a - 2 - STR:SLICE v UNESCAPED exit then
   e begin dup a > if s over 1- AT OWS? else false then while 1- repeat
   {: f:n :}
   s a f a - STR:SLICE ;

\ The parameter after the ";" at i: its value and -1 when name names it, else
\ an empty str and the ";" or end after it, -1 when its quoted-string never
\ closes.
: TURN ( str str n ^VEC:vector<u8> -- str n ) {: h:str name:str i:n v:^ :}
   h i 1+ SKIP-OWS {: a:n :}
   h a EQUALS-AT {: q:n :}
   q 0 < if s" " h a SEMI-FROM exit then
   h q 1+ SKIP-OWS {: b:n :}
   h b VALUE-END {: e:n :}
   e 0 < if s" " -1 exit then
   h a  h a TOKEN-END a -  STR:SLICE {: key:str :}
   key name STR:=CI if h b v VALUE-AT -1 exit then
   s" " h e SEMI-FROM ;

public

\ The value of the parameter name names, matched without case, in the field
\ value h; the first such parameter answers. Empty when no parameter has the
\ name, or a quoted-string before or at it never closes. A quoted value reads
\ `\"` as `"` and `\\` as `\` but keeps a `\` before any other byte, since
\ servers send Windows paths unescaped. A value holding a `\` is unescaped
\ into v, emptied first, and viewed there until v changes, so h must not lie
\ in v; any other is a slice of h.
: VALUE$ ( str str ^VEC:vector<u8> -- str ) {: h:str name:str v:^ :}
   s" " h 0 SEMI-FROM
   begin dup 0 >=  over h STR:LEN <  and while
      nip h name rot v TURN
   repeat drop ;

;package
