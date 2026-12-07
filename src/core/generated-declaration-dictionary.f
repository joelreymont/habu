\ generated-declaration-dictionary.f - a declaration's dictionary savepoint, the
\ record count at its start. Declarations never nest, so the savepoint is one
\ cell. A rejected declaration retires the records it made and keeps the record
\ count, code and data: no record index it took is made again, so nothing filed
\ under one, a native shadow record say, reaches a later word.

package GENERATED-DECL-DICTIONARY

variable NDICT-MARK

EXPORT XREF:RETIRE-ABOVE

public

: SNAPSHOT ( -- )
   ndict@ NDICT-MARK ! ;

: ROLLBACK ( -- )
   NDICT-MARK @ RETIRE-ABOVE ;

\ Rejects a declaration whose first word is s when its n records do not fit,
\ placed at the token read last, where the declaration ran out of room.
: PREFLIGHT ( str n -- ) {: s:str n:n :}
   n DICT-CAP ndict@ - > IF s SRCLOC:TOKEN$ >str REJECTION:DICTIONARY-FULL THEN ;

private

seal-package

;package
