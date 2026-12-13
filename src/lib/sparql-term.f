\ sparql-term.f - SPARQL 1.1 string literals and the IRIs a typed literal
\ names, written for query text; it loads no part of the SPARQL compiler.
\ APPEND-LITERAL appends UTF-8 text as a string literal that reads back as
\ exactly that text, and APPEND-TYPED as a literal of the datatype whose IRI
\ it is given. SPARQL decodes \u and \U escapes before it parses (SPARQL 1.1
\ section 19.2), so a u or U after a backslash is written as its \u escape.
\ Each throws E-LITERAL, appending nothing, for text that is not UTF-8 or
\ holds U+0000, which a SPARQL string cannot; APPEND-TYPED also for an IRI
\ that is empty, not UTF-8 or holds a byte an IRIREF cannot.
\ STORAGE CLASS. CALLER-OWNED: the module keeps no state.

require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/adt/option.f
require src/lib/span.f
require src/lib/vector.f
require src/lib/utf8-scalar.f

package SPARQL-TERM
public

-10280 constant E-FIRST
-10289 constant E-LAST
-10280 s" a SPARQL literal whose text is not UTF-8 or holds U+0000, or whose datatype IRI is empty, not UTF-8 or holds a byte an IRIREF cannot"
   ERROR:CODE E-LITERAL

\ Whether the byte may stand between an IRIREF's `<` and `>`.
: IRI-BYTE? ( n -- bool )
   {: value:n :}
   value 32 <= if false exit then
   value 34 = value 92 = or if false exit then
   value s" <>{}|^`" swap STR:INDEX-OF
   MATCH option
      none OF true ENDOF
      some OF drop false ENDOF
   ;MATCH ;

\ Whether the byte at offset n is a u or U after a \, which \u decoding
\ joins to it.
: JOINED-U? ( str n -- bool )
   {: text:str at:n :}
   at 0= if false exit then
   text STR:DATA at + 1- c@ 92 <> if false exit then
   text STR:DATA at + c@ {: byte:n :}
   byte 117 = byte 85 = or ;

private

\ The ECHAR escape of the byte, empty for one written as it is.
: ECHAR ( n -- str )
   {: byte:n :}
   byte 34 = if s\" \\\"" exit then
   byte 92 = if s\" \\\\" exit then
   byte 10 = if s\" \\n" exit then
   byte 13 = if s\" \\r" exit then
   byte 9 = if s\" \\t" exit then
   s" " ;

\ The escape of the byte at the offset.
: ESCAPE ( str n -- str )
   {: text:str at:n :}
   text STR:DATA at + c@ {: byte:n :}
   text at JOINED-U? 0= if byte ECHAR exit then
   byte 117 = if s\" \\u0075" exit then
   s\" \\u0055" ;

\ The bytes APPEND-LITERAL appends for the text, quotes included.
: LITERAL-LEN ( str -- n )
   {: text:str :}
   2 text STR:LEN 0 ?do text i ESCAPE STR:LEN 1 max + loop ;

\ Writes the byte at the offset at the position; answers the position
\ after it.
: PUT ( n str n SPAN:span<u8> -- n )
   {: pos:n text:str at:n out :}
   text at ESCAPE {: esc:str :}
   esc STR:LEN 0= if
      text STR:DATA at + c@ out pos SPAN:U8! pos 1+ exit
   then
   esc out pos SPAN:SKIP SPAN:COPY pos esc STR:LEN + ;

\ Whether the IRI is not empty, UTF-8, and holds only bytes an IRIREF can.
: IRIREF? ( str -- bool )
   {: iri:str :}
   iri STR:LEN 0= if false exit then
   iri UTF8:VALID? 0= if false exit then
   iri STR:LEN 0 ?do
      iri STR:DATA i + c@ IRI-BYTE? 0= if false unloop exit then
   loop true ;

public

\ Appends the text as a SPARQL string literal, `"…"`: `"`, `\`, LF, CR
\ and tab written as ECHAR escapes. Rejects text that is not UTF-8 or
\ holds U+0000.
: APPEND-LITERAL ( str ^VEC:vector<u8> -- )
   {: text:str out:^ :}
   text UTF8:VALID? 0= text s\" \x00" STR:CONTAINS? or if E-LITERAL throw then
   out text LITERAL-LEN VEC:EXTEND-N {: span :}
   34 span 0 SPAN:U8!
   1 text STR:LEN 0 ?do text i span PUT loop
   {: last:n :} 34 span last SPAN:U8! ;

\ Appends the text as a SPARQL literal of the datatype, `"…"^^<IRI>`, the
\ text as APPEND-LITERAL writes it. Rejects what APPEND-LITERAL rejects and
\ an IRI that is empty, not UTF-8 or holds a byte an IRIREF cannot.
: APPEND-TYPED ( str str ^VEC:vector<u8> -- )
   {: text:str iri:str out:^ :}
   iri IRIREF? 0= if E-LITERAL throw then
   text out APPEND-LITERAL
   s" ^^<" out VEC:APPEND  iri out VEC:APPEND  s" >" out VEC:APPEND ;

seal-package
;package
