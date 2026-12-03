\ open-lib.f - a library whose last top-level call renders source.
package RQC-OPEN-LIB
public
: MAKE ( str -- ) evaluate-closed ;
;package
s" 1 drop" RQC-OPEN-LIB:MAKE
