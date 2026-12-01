\ type.f - the families, the linear type and the value record the
\ require-check type fixtures name.
package RQC-TYPE
public
ENUM kind plain fancy ;ENUM
STRUCTURE rec FIELD x n ;STRUCTURE
;package
ENUM rqc-type-gk aa bb ;ENUM
DEFLINEAR rqc-type-lin
VALUE-RECORD rqc-type-rec x n END-VALUE-RECORD
