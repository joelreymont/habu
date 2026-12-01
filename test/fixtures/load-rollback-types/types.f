\ One type of each kind a load declares by name.
package LOAD-ROLLBACK-TYPES-FIX
public
ENUM lrt-kind lrt-plain lrt-fancy ;ENUM
SUMTYPE lrt-shape
   VARIANT lrt-dot ;VARIANT
   VARIANT lrt-span n ;VARIANT
;SUMTYPE
STRUCTURE lrt-point FIELD x n FIELD y n ;STRUCTURE
NEWTYPE lrt-id
DEFTYPE LRT-SERIAL
\ A packed-tag family declares a layout.
ENUM lrt-packed POLICY packed-tag lrt-red lrt-green ;ENUM
DEFLINEAR LOAD-ROLLBACK-TYPES-FIX:lrt-token
VALUE-RECORD lrt-pair a n b n END-VALUE-RECORD
;package
