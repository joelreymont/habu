\ zero-extent-main.f - a 1 MiB buffer whose middle byte the top level sets to 7, beside
\ zero-extent.f's untouched one, in file-objects.f's SEQ program.

require test/fixtures/file-objects/zero-extent.f

$100000 BUFFER: FO-SET-BUF
7 FO-SET-BUF $80000 + c!

: FO-EXTENT-MAIN ( -- ) FO-SET-BUF $80000 + c@ .  FO-ZERO-BUF $80000 + c@ . ;
