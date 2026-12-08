\ Callees that throw before or after they consume an owner, view or callback.
require src/lib/c2-memory.f

package C2-OWNER-PRODUCER-REJECTIONS
private

: FAIL-APPEND ( C2-MEM:owner<p,i,a> -- C2-MEM:owner<p,i,a> )
   1 48 lshift MEM:BYTES-ALLOC-LEN C2-MEM:ALLOC
   C2-MEM:PUBLISH drop ;

: FAIL-WRAPPER ( C2-MEM:owner<p,i,a> -- C2-MEM:owner<p,i,a> )
   FAIL-APPEND ;

: EARLY-THROW ( C2-MEM:owner<p,i,a> -- C2-MEM:owner<p,i,a> )
   -9363 throw ;

TRUSTED: TRUSTED-THROW-OWNER ( C2-MEM:owner<p,i,a> -- C2-MEM:owner<p,i,a> )
   -9363 throw ;

TRUSTED: TRUSTED-THROW-VIEW ( read-view<p,q,u8> -- read-view<p,q,u8> )
   -9363 throw ;

: REPLACE-R-CALLBACK ( [ read-view<p,q,u8> -- read-view<p,q,u8> ] -- [ read-view<p,q,u8> -- read-view<p,q,u8> ] )
   >r r> drop 0 >r -9363 throw ;

public
EXPORT FAIL-APPEND
EXPORT FAIL-WRAPPER
EXPORT EARLY-THROW
EXPORT TRUSTED-THROW-OWNER
EXPORT TRUSTED-THROW-VIEW
EXPORT REPLACE-R-CALLBACK

;package
