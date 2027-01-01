\ rollback-none.f - catches a failing evaluate whose text leaves no words or data,
\ so the build links.
package FILE-OBJECTS-ROLLBACK-NONE
private
: PROBE ( -- n ) [: s" 12345 throw" evaluate-closed ;] catch ;
PROBE drop
public
: RUN ( -- ) 1 . cr ;
;package
