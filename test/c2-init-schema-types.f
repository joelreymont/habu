\ A two-cell record and a word that keeps it in initialized storage.
package C2-INIT-SCHEMA
public
STRUCTURE pair FIELD left n FIELD right n ;STRUCTURE
private

: KEEP ( init<p,pair> -- init<p,pair> ) ;
public
: KEEP-WIDE ( init<p,pair> -- init<p,pair> ) KEEP ;
;package
