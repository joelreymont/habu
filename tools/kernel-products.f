\ The installer invokes this in the final staged generation after freezing
\ its source files. The two native products go in bin/kernel-products/.
require tools/hb-build-core.f
package KERNEL-PRODUCTS
public
: RUN ( -- ) HB-BUILD-CORE:WRITE-KERNEL-PRODUCTS ;
;package
KERNEL-PRODUCTS:RUN
