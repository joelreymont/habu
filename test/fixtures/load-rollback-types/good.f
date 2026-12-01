\ Requires the types again and names each one.
require test/fixtures/load-rollback-types/types.f
package LOAD-ROLLBACK-TYPES-FIX
public
: KIND ( lrt-kind -- lrt-kind ) ;
: SHAPE ( lrt-shape -- lrt-shape ) ;
: POINT ( ^lrt-point -- ^lrt-point ) ;
: ID ( lrt-id -- lrt-id ) ;
: SERIAL ( lrt-serial -- lrt-serial ) ;
: PACKED ( lrt-packed -- lrt-packed ) ;
: TOKEN ( LOAD-ROLLBACK-TYPES-FIX:lrt-token -- LOAD-ROLLBACK-TYPES-FIX:lrt-token ) ;
: PAIR ( lrt-pair -- lrt-pair ) ;
;package
