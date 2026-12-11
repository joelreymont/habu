\ later.f - a required file whose text requires a file and throws, then
\ defines a word in the slots the failed text gave back before any word it
\ reads is checked.

: CTK-TRY ( -- ) [: s" require test/fixtures/caught-text-keeps/thrown.f 73 throw" evaluate-closed ;] catch drop ;
CTK-TRY
: CTK-LATER ( -- n ) 5 ;
