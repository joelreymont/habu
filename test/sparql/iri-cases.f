\ iri-cases.f - IRI references and what IRI() makes of each. BASED runs
\ RFC 3986 section 5.4's normal and abnormal examples under RFC-BASE, then
\ references taken or rejected for their bytes, % escapes or a colon
\ before the first /, ? or #; UNBASED runs references under no BASE. A
\ case is its reference, its resolution and true, or empty text and false.

package IRI-CASES

: RESOLVES ( str str [ str str bool -- ] -- )
   {: ref:str want:str run :} ref want true run execute ;

: NO-IRI ( str [ str str bool -- ] -- )
   {: ref:str run :} ref s" " false run execute ;

: NORMAL ( [ str str bool -- ] -- )
   {: run :}
   s" g:h" s" g:h" run RESOLVES
   s" g" s" http://a/b/c/g" run RESOLVES
   s" ./g" s" http://a/b/c/g" run RESOLVES
   s" g/" s" http://a/b/c/g/" run RESOLVES
   s" /g" s" http://a/g" run RESOLVES
   s" //g" s" http://g" run RESOLVES
   s" ?y" s" http://a/b/c/d;p?y" run RESOLVES
   s" g?y" s" http://a/b/c/g?y" run RESOLVES
   s" #s" s" http://a/b/c/d;p?q#s" run RESOLVES
   s" g#s" s" http://a/b/c/g#s" run RESOLVES
   s" g?y#s" s" http://a/b/c/g?y#s" run RESOLVES
   s" ;x" s" http://a/b/c/;x" run RESOLVES
   s" g;x" s" http://a/b/c/g;x" run RESOLVES
   s" g;x?y#s" s" http://a/b/c/g;x?y#s" run RESOLVES
   s" " s" http://a/b/c/d;p?q" run RESOLVES
   s" ." s" http://a/b/c/" run RESOLVES
   s" ./" s" http://a/b/c/" run RESOLVES
   s" .." s" http://a/b/" run RESOLVES
   s" ../" s" http://a/b/" run RESOLVES
   s" ../g" s" http://a/b/g" run RESOLVES
   s" ../.." s" http://a/" run RESOLVES
   s" ../../" s" http://a/" run RESOLVES
   s" ../../g" s" http://a/g" run RESOLVES ;

: ABNORMAL ( [ str str bool -- ] -- )
   {: run :}
   s" ../../../g" s" http://a/g" run RESOLVES
   s" ../../../../g" s" http://a/g" run RESOLVES
   s" /./g" s" http://a/g" run RESOLVES
   s" /../g" s" http://a/g" run RESOLVES
   s" g." s" http://a/b/c/g." run RESOLVES
   s" .g" s" http://a/b/c/.g" run RESOLVES
   s" g.." s" http://a/b/c/g.." run RESOLVES
   s" ..g" s" http://a/b/c/..g" run RESOLVES
   s" ./../g" s" http://a/b/g" run RESOLVES
   s" ./g/." s" http://a/b/c/g/" run RESOLVES
   s" g/./h" s" http://a/b/c/g/h" run RESOLVES
   s" g/../h" s" http://a/b/c/h" run RESOLVES
   s" g;x=1/./y" s" http://a/b/c/g;x=1/y" run RESOLVES
   s" g;x=1/../y" s" http://a/b/c/y" run RESOLVES
   s" g?y/./x" s" http://a/b/c/g?y/./x" run RESOLVES
   s" g?y/../x" s" http://a/b/c/g?y/../x" run RESOLVES
   s" g#s/./x" s" http://a/b/c/g#s/./x" run RESOLVES
   s" g#s/../x" s" http://a/b/c/g#s/../x" run RESOLVES
   s" http:g" s" http:g" run RESOLVES ;

\ Byte 127 and U+0085 are IRIREF bytes, whatever a locale calls them.
: RULED ( [ str str bool -- ] -- )
   {: run :}
   s" eXAMPLE://a/./b/../b/%63/%7bfoo%7d#xyz"
      s" eXAMPLE://a/./b/../b/%63/%7bfoo%7d#xyz" run RESOLVES
   s\" a\x7f" s\" http://a/b/c/a\x7f" run RESOLVES
   s\" a\xc2\x85" s\" http://a/b/c/a\xc2\x85" run RESOLVES
   s" bad space" run NO-IRI  s" bad%GG" run NO-IRI
   s" bad%A" run NO-IRI  s" http://x/a%G1" run NO-IRI
   s" 1a:b" run NO-IRI  s" :b" run NO-IRI
   s\" a\x01b" run NO-IRI  s" a|b" run NO-IRI
   s" a%" run NO-IRI  s" a%4G" run NO-IRI ;

public

: RFC-BASE ( -- str ) s" http://a/b/c/d;p?q" ;

: BASED ( [ str str bool -- ] -- )
   {: run :} run NORMAL  run ABNORMAL  run RULED ;

: UNBASED ( [ str str bool -- ] -- )
   {: run :} s" g:h" s" g:h" run RESOLVES  s" relative" run NO-IRI ;

;package
