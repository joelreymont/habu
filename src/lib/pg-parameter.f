\ pg-parameter.f - package PG's statement parameter, which a caller builds
\ without loading libpq.

package PG
public

\ A pipeline statement's parameter: its pg_type OID, 0 to have PostgreSQL
\ infer it, and its text, none for NULL.
STRUCTURE parameter FIELD oid u32 FIELD value option<str> ;STRUCTURE

;package
