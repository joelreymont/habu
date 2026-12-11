\ thrown.f - later.f's failed text requires it: its words are stamped with
\ its file when it requires another, and the text then throws.

: CTK-GONE ( -- n ) 1 ;
: CTK-GONE2 ( -- n ) 2 ;
require test/fixtures/catch-frame-require.f
