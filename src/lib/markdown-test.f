\ markdown-test.f - MARKDOWN:>JSON on markdown-test.json: the CommonMark
\ and GitHub Flavored Markdown spec examples of the constructs it reads,
\ each against the tree the spec's HTML gives, and cases of its own:
\ constructs left literal, which scalars flanking a delimiter are
\ punctuation, text cut short, nesting past the cap and edges the
\ examples miss.
\ Run: bin/hb --load src/lib/markdown-test.f

require src/lib/markdown.f
require src/lib/embed.f
require src/lib/json/write.f
require src/lib/json/value.f
require src/lib/json/equal.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/fmt.f
require src/lib/string.f
require src/lib/test/assert.f

package MARKDOWN-TEST
private

s" markdown-test.json" EMBED:FILE FIXTURE

TYPED-VARIABLE OUT ^VEC:vector<u8>
TYPED-VARIABLE W JSON:writer
TYPED-VARIABLE LABEL ^VEC:vector<u8>

: LABEL+ ( str -- ) LABEL @ VEC:APPEND ;

\ The tree the text gives, nesting at most cap deep.
: TREE$ ( str n -- str )
   {: s:str cap:n :}
   W JSON:RESET drop
   s cap W MARKDOWN:>JSON drop
   W JSON:WRITTEN$ ;

\ One case: its markdown's tree is the one it names.
: CHECK ( str n str -- )
   {: s:str cap:n want:str :}
   s cap TREE$ {: got:str :}
   got want JSON:VALUE= if true TTRUE exit then
   got want T$= ;

: CAP ( JSON:value -- n )
   s" cap" JSON:FIND MATCH option
      none OF 100 ENDOF
      some OF JSON:>N ENDOF
   ;MATCH ;

: NAME ( JSON:value -- )
   {: v :}
   LABEL @ 0 VEC:RESIZE-N
   v s" name" JSON:FIND MATCH option
      none OF
         v s" source" JSON:GET [: LABEL+ ;] JSON:WITH-STRING
         s"  example " LABEL+  v s" example" JSON:GET JSON:>N FMT:INT$ LABEL+
      ENDOF
      some OF [: LABEL+ ;] JSON:WITH-STRING ENDOF
   ;MATCH
   LABEL @ VEC:BYTES T-LABEL ;

: RUN-CASE ( JSON:value -- )
   {: v :}
   v NAME
   v CAP {: cap:n :}
   v s" tree" JSON:GET JSON:TEXT$ {: want:str :}
   v s" markdown" JSON:GET [: cap want CHECK ;] JSON:WITH-STRING ;

: CASES ( str -- )
   FIXTURE JSON:PARSE swap JSON:GET [: RUN-CASE ;] JSON:EACH ;

public
: RUN ( -- )
   T-RESET
   HEAP:ALLOCATOR VEC:NEW-BYTES OUT !
   HEAP:ALLOCATOR VEC:NEW-BYTES LABEL !
   W OUT @ JSON:OPEN drop
   s" examples" CASES  s" cases" CASES
   W JSON:CLOSE  OUT @ VEC:DELETE  LABEL @ VEC:DELETE
   T-REPORT ;
;package

MARKDOWN-TEST:RUN
