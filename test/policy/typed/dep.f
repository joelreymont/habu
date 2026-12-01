\ dep.f - the package allow-root-type.f admits, which declares a type, and
\ last a linear type.

package PTYPE
public
ENUM kind plain fancy ;ENUM
: GET ( -- kind ) PTYPE-KIND:PLAIN ;
: USE ( kind -- ) drop ;
;package
DEFLINEAR PTYPE:handle
