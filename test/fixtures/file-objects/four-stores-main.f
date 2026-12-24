\ four-stores-main.f - stores at top level into four-stores.f's data: a 0 into the
\ variable over four-stores-mid.f's 7, the kernel's read of this file into the page
\ buffer, a 9 past the zero buffer's first 512 KiB, and a byte 5 inside the cell;
\ in file-objects.f's SEQ program.

require src/lib/fs.f
require test/fixtures/file-objects/four-stores.f
require test/fixtures/file-objects/four-stores-mid.f

0 FO-VAR !
s" test/fixtures/file-objects/four-stores-main.f" FO-PAGE $1000 FS:READ-ALL drop
9 FO-ZEROS $80008 + c!
5 FO-CELL 3 + c!

: FO-FOUR-MAIN ( -- ) FO-VAR @ .  FO-PAGE c@ .  FO-ZEROS $80008 + c@ .  FO-CELL 3 + c@ . ;
