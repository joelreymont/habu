\ fault-undefined.f - a name no source defines, in a package that declares an
\ error code.
require src/lib/error.f

package RQC-FAULT
-9990 s" a probe fault" ERROR:FAULT E-RQC-FAULT
: RQC-X ( -- ) RQC-NO-SUCH-WORD ;
;package
