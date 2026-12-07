\ four-stores.f - the data four-stores-main.f's top level stores into: a variable, a
\ cell, a page buffer and a 1 MiB buffer nothing else writes.

variable FO-VAR
create FO-CELL 1 cells allot
$1000 BUFFER: FO-PAGE
$100000 BUFFER: FO-ZEROS
