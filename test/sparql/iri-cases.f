\ iri-cases.f - IRI references and what IRI() makes of each, for the
\ checks of RESOLVE-IRI, of runtime.sql's sparql.iri and of the parser.
\ BASED runs RFC 3986 section 5.4's normal and abnormal examples under
\ RFC-BASE, then references the rule takes or rejects there; UNBASED runs
\ references under no BASE. A case is its reference, its resolution and
\ true, or empty text and false when it is no IRI.

package IRI-CASES

: RFC ( str str [ str str bool -- ] -- )
   {: ref:str want:str run :} ref want true run execute ;

: NO-IRI ( str [ str str bool -- ] -- )
   {: ref:str run :} ref s" " false run execute ;

: NORMAL ( [ str str bool -- ] -- )
   {: run :}
   s" g:h" s" g:h" run RFC
   s" g" s" http://a/b/c/g" run RFC
   s" ./g" s" http://a/b/c/g" run RFC
   s" g/" s" http://a/b/c/g/" run RFC
   s" /g" s" http://a/g" run RFC
   s" //g" s" http://g" run RFC
   s" ?y" s" http://a/b/c/d;p?y" run RFC
   s" g?y" s" http://a/b/c/g?y" run RFC
   s" #s" s" http://a/b/c/d;p?q#s" run RFC
   s" g#s" s" http://a/b/c/g#s" run RFC
   s" g?y#s" s" http://a/b/c/g?y#s" run RFC
   s" ;x" s" http://a/b/c/;x" run RFC
   s" g;x" s" http://a/b/c/g;x" run RFC
   s" g;x?y#s" s" http://a/b/c/g;x?y#s" run RFC
   s" " s" http://a/b/c/d;p?q" run RFC
   s" ." s" http://a/b/c/" run RFC
   s" ./" s" http://a/b/c/" run RFC
   s" .." s" http://a/b/" run RFC
   s" ../" s" http://a/b/" run RFC
   s" ../g" s" http://a/b/g" run RFC
   s" ../.." s" http://a/" run RFC
   s" ../../" s" http://a/" run RFC
   s" ../../g" s" http://a/g" run RFC ;

: ABNORMAL ( [ str str bool -- ] -- )
   {: run :}
   s" ../../../g" s" http://a/g" run RFC
   s" ../../../../g" s" http://a/g" run RFC
   s" /./g" s" http://a/g" run RFC
   s" /../g" s" http://a/g" run RFC
   s" g." s" http://a/b/c/g." run RFC
   s" .g" s" http://a/b/c/.g" run RFC
   s" g.." s" http://a/b/c/g.." run RFC
   s" ..g" s" http://a/b/c/..g" run RFC
   s" ./../g" s" http://a/b/g" run RFC
   s" ./g/." s" http://a/b/c/g/" run RFC
   s" g/./h" s" http://a/b/c/g/h" run RFC
   s" g/../h" s" http://a/b/c/h" run RFC
   s" g;x=1/./y" s" http://a/b/c/g;x=1/y" run RFC
   s" g;x=1/../y" s" http://a/b/c/y" run RFC
   s" g?y/./x" s" http://a/b/c/g?y/./x" run RFC
   s" g?y/../x" s" http://a/b/c/g?y/../x" run RFC
   s" g#s/./x" s" http://a/b/c/g#s/./x" run RFC
   s" g#s/../x" s" http://a/b/c/g#s/../x" run RFC
   s" http:g" s" http:g" run RFC ;

\ Byte 127 and U+0085 are IRIREF bytes, whatever a locale calls them.
: RULED ( [ str str bool -- ] -- )
   {: run :}
   s" eXAMPLE://a/./b/../b/%63/%7bfoo%7d#xyz"
      s" eXAMPLE://a/./b/../b/%63/%7bfoo%7d#xyz" run RFC
   s\" a\x7f" s\" http://a/b/c/a\x7f" run RFC
   s\" a\xc2\x85" s\" http://a/b/c/a\xc2\x85" run RFC
   s" bad space" run NO-IRI  s" bad%GG" run NO-IRI
   s" bad%A" run NO-IRI  s" http://x/a%G1" run NO-IRI
   s" 1a:b" run NO-IRI  s" :b" run NO-IRI ;

public

: RFC-BASE ( -- str ) s" http://a/b/c/d;p?q" ;

: BASED ( [ str str bool -- ] -- )
   {: run :} run NORMAL  run ABNORMAL  run RULED ;

: UNBASED ( [ str str bool -- ] -- )
   {: run :} s" g:h" s" g:h" run RFC  s" relative" run NO-IRI ;

;package
