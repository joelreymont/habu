\ allow-bound.f - packages made after 8192 other wordlists: PBIG is admitted,
\ PFAR is not.
require src/lib/vocabulary.f
require test/policy/dep.f
using VOCABULARY

: MANY ( -- ) 8192 0 do wordlist drop loop ;
MANY

package PBIG
public
: FAR ( -- n ) 5 ;
;package

package PFAR
public
: OUT ( -- n ) 6 ;
;package

: RUN ( -- )
   s" PDEP" ALLOW-PACKAGE  s" PBIG" ALLOW-PACKAGE
   RESTRICT 0 SCRIPT-ARGV$ included ;
RUN
;using
