\ Records that hold mutable views, a linear field or a read view.
package MREC
public

DEFLINEAR MREC:tok

STRUCTURE one<a,b,c,d>
   FIELD view mut-view<a,b,c,d>
;STRUCTURE

STRUCTURE mixed<a,b,c,d,e>
   FIELD view mut-view<a,b,c,d>
   FIELD owned e
;STRUCTURE

STRUCTURE two<a,b,c,d,e,g>
   FIELD left mut-view<a,b,c,d>
   FIELD right mut-view<a,b,e,g>
;STRUCTURE

STRUCTURE borrowed<a,b,c,d>
   FIELD view read-view<a,b,d>
;STRUCTURE

;package
