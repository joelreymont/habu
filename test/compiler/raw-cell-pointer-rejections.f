\ raw-cell-pointer-rejections.f - rejected programs for "a raw storage cell never
\ holds an address". Every mention of a raw storage word (variable, create,
\ here) re-freshens its published `-- ^a`, so an `n` stored through one mention
\ would come back from the next as an address `@`, `c@`, `!` or `0 ptr-field`
\ accepts.
require src/lib/test/assert.f
require src/lib/string.f
require src/lib/task.f

\ File-global: the programs below compile at run time, in the scope a real
\ program writes them in.
variable RCP-V
variable RCP-VV
create RCP-C 8 allot
$1234 constant RCP-K
create RCP-BYTES 256 allot
TASK:+USER RCP-SLOT n
PTR-VARIABLE RCP-P
TYPED-VARIABLE RCP-T ^n

\ DECLARED code cells for the executable-value controls: TYPED-VARIABLE /
\ TYPED-BUFFER over `[ in -- out ]` mints the quotation type at the storage
\ word, so nothing may write the cell at another type.
TYPED-VARIABLE RCP-HK [ -- n ]
2 TYPED-BUFFER RCP-HKB [ -- n ]

\ The nominal identity CASE-FIELD-FORGE-NOMINAL tries to forge.
NEWTYPE rcpthing
\ The linear token CASE-DOES-CLAUSE tries to forge; only its package mints one.
DEFLINEAR rcplin

package RAW-CELL-PTR-TEST

private


: ARM ( -- )   \ capture the next diagnostic as JSON instead of printing it
   REJECTION:CAPTURE  true REJECTION:JSON! ;

: DISARM ( -- )
   false REJECTION:JSON!  REJECTION:BUFFER-OFF ;

: CODE$ ( -- str )
   S\" \"code\":\"E-RAW-CELL-PTR\"" ;

: VALUE-REASON$ ( -- str )
   S\" \"message\":\"raw storage cell: a pointer cannot be stored in or fetched from an undeclared cell\"" ;

: FIELD-REASON$ ( -- str )
   S\" \"message\":\"ptr-field: base is an undeclared raw storage cell, not a declared pointer cell\"" ;

\ An EXECUTABLE value through the same cell answers the same code with its own
\ reason: a declared CODE cell, not a declared pointer cell.
: EXEC-REASON$ ( -- str )
   S\" \"message\":\"raw storage cell: an undeclared cell cannot hold an execution token / a quotation\"" ;

: PTR-HELP$ ( -- str )
   S\" \"help\":\"declare the cell that holds the address with `PTR-VARIABLE`" ;

: EXEC-HELP$ ( -- str )
   S\" \"help\":\"declare the cell that holds the code as `TYPED-VARIABLE NAME [ in -- out ]`" ;

: RETURN-REASON$ ( -- str )
   S\" \"message\":\"return stack: the return row does not balance at exit\"" ;

: HAS? ( str -- )
   REJECTION:BUFFER$ swap STR:CONTAINS? TTRUE ;

: LACKS? ( str -- )
   REJECTION:BUFFER$ swap STR:CONTAINS? TFALSE ;

\ Each shape is rejected with its own named diagnostic (the code and the prose
\ naming what was laundered), not a bare mismatch.
\ Every value-position rejection answers one code and one reason. Asserting the
\ reason keeps the prose from silently becoming a different rule's prose.
: NAMED ( -- )
   CODE$ HAS?  VALUE-REASON$ HAS? ;

: NAMED-EXEC ( -- )
   CODE$ HAS?  EXEC-REASON$ HAS?  VALUE-REASON$ LACKS? ;

\ The cases run the live engine's checker through `evaluate-closed`; a rejection
\ is a throw out of the compile, not a value.
: CASE-VARIABLE ( -- )
   s" a plain variable cannot answer an address it was never given" T-LABEL
   ARM
   [: s" : RCP-PEEK ( n -- n ) RCP-V ! RCP-V @ @ ;" evaluate-closed ;] 70 TTHROWSQ
   NAMED
   DISARM ;

: CASE-VARIABLE-STORE ( -- )
   s" and the write half of the same pun is rejected at the store" T-LABEL
   ARM
   [: s" : RCP-POKE ( n n -- ) RCP-V ! RCP-V @ ! ;" evaluate-closed ;] 70 TTHROWSQ
   NAMED
   DISARM ;

: CASE-CREATE ( -- )
   s" a create'd cell is the same cell and gets the same answer" T-LABEL
   ARM
   [: s" : RCP-CPEEK ( n -- n ) RCP-C ! RCP-C @ @ ;" evaluate-closed ;] 70 TTHROWSQ
   NAMED
   DISARM ;

\ A number constant is typed `n`, so `@` rejects it as it does a literal.
: CASE-CONSTANT ( -- )
   s" a constant's value is not an address either, with no store in sight" T-LABEL
   ARM
   [: s" : RCP-KPEEK ( -- n ) RCP-K @ ;" evaluate-closed ;] 70 TTHROWSQ
   S\" \"code\":\"E-MISMATCH\"" HAS?
   DISARM ;

: CASE-HERE ( -- )
   s" here's cell is raw storage and answers the same rejection" T-LABEL
   ARM
   [: s" : RCP-HPEEK ( n -- n ) here ! here @ @ ;" evaluate-closed ;] 70 TTHROWSQ
   NAMED
   DISARM ;

\ The byte door is the same door: `c@` wants a `^u8`, and a value out of a
\ raw cell is no more a byte address than it is a cell address.
: CASE-BYTE-FETCH ( -- )
   s" the byte view of the pun is rejected where the cell view is" T-LABEL
   ARM
   [: s" : RCP-BPEEK ( n -- u8 ) RCP-V ! RCP-V @ c@ ;" evaluate-closed ;] 70 TTHROWSQ
   NAMED
   DISARM ;

\ The other direction. Rejecting the fetch alone would leave the cell holding an
\ address for some other mention to read back.
: CASE-POINTER-IN ( -- )
   s" and a real pointer cannot be put into a plain cell in the first place" T-LABEL
   ARM
   [: s" : RCP-PSTORE ( ^a -- ) RCP-V ! ;" evaluate-closed ;] 70 TTHROWSQ
   NAMED
   DISARM ;

\ The field door: `ptr-field`'s entry is `^a n -- ^^b` with `b` free, and
\ the value-position rule never sees that pointer, so the raw base is rejected at
\ the `ptr-field` token whatever the result is then used as.

: CASE-FIELD-FORGE ( -- )
   s" the field of a raw cell is rejected, so the seal cannot be walked around" T-LABEL
   ARM
   [: s" : RCP-FORGE ( n -- n ) RCP-V ! RCP-V 0 ptr-field @ @ ;" evaluate-closed ;]
      70 TTHROWSQ
   CODE$ HAS?  FIELD-REASON$ HAS?
   DISARM ;

\ The same program with a NOMINAL result, the forgery the seal in
\ test/raw-storage-load-seal-test.f stops, written through the field: rejected at
\ the same token by the same code, since the base is judged before the entry is
\ applied.
: CASE-FIELD-FORGE-NOMINAL ( -- )
   s" and the nominal forgery through that field is rejected at the same token" T-LABEL
   ARM
   [: s" : RCP-FORGE-N ( n -- rcpthing ) RCP-V ! RCP-V 0 ptr-field @ @ ;" evaluate-closed ;]
      70 TTHROWSQ
   CODE$ HAS?  FIELD-REASON$ HAS?
   DISARM ;

\ `RCP-V RCP-P !` is admitted, so a field of RCP-P read as the address of a
\ pointer or code cell would make RCP-V one, for a number stored there to forge.
: CASE-FIELD-POINTER-CELL ( -- )
   s" the field of a pointer cell is not the address of an address" T-LABEL
   ARM
   [: s" : RCP-FPEEK ( -- ^u8 ) RCP-P 0 ptr-field @ @ ;" evaluate-closed ;] 70 TTHROWSQ
   NAMED  PTR-HELP$ HAS?
   DISARM
   s" nor the address of code" T-LABEL
   ARM
   [: s" : RCP-FHOOK ( -- ^[ -- n ] ) RCP-P 0 ptr-field @ ;" evaluate-closed ;] 70 TTHROWSQ
   NAMED-EXEC  EXEC-HELP$ HAS?
   DISARM
   s" a typed pointer cell's field is the address of its type, not of code" T-LABEL
   ARM
   [: s" : RCP-FTYPED ( -- ^[ -- n ] ) RCP-T 0 ptr-field @ ;" evaluate-closed ;] 70 TTHROWSQ
   S\" \"code\":\"E-MISMATCH\"" HAS?
   DISARM ;

\ A `create … does>` clause's address is raw storage, after a step and a bind
\ to a local.
: CASE-DOES-CLAUSE ( -- )
   s" a does> clause cannot fetch a pointer from its raw storage" T-LABEL
   ARM
   [: s" : RCP-DPEEK ( -- ) create 1 cells allot does> ( -- ^u8 ) 0 cells + {: c:^ :} c @ ;" evaluate-closed ;]
      70 TTHROWSQ
   NAMED
   DISARM
   s" a does> clause may store a declared value in raw storage" T-LABEL
   [: s" : RCP-DSTORE ( -- ) create 1 cells allot does> ( b -- ^a ) swap RCP-VV ! ;" evaluate-closed ;]
      0 TTHROWSQ
   \ An empty clause's signature alone would make an integer an address or code.
   s" an empty does> clause cannot declare its raw storage a pointer cell" T-LABEL
   ARM
   [: s" : RCP-DFORGE ( n -- ) create , does> ( -- ^^u8 ) ;" evaluate-closed ;] 70 TTHROWSQ
   NAMED  PTR-HELP$ HAS?
   DISARM
   s" nor a code cell" T-LABEL
   ARM
   [: s" : RCP-DFORGE-X ( n -- ) create , does> ( -- ^[ -- ] ) ;" evaluate-closed ;] 70 TTHROWSQ
   NAMED-EXEC  EXEC-HELP$ HAS?
   DISARM
   s" nor a linear token's cell" T-LABEL
   ARM
   [: s" : RCP-DFORGE-L ( n -- ) create , does> ( -- ^rcplin ) ;" evaluate-closed ;] 70 TTHROWSQ
   S\" \"code\":\"E-MISMATCH\"" HAS?
   S\" \"message\":\"the `does>` clause of RCP-DFORGE-L ends with ^a on the stack; its signature promises ^rcplin\"" HAS?
   DISARM ;

\ A rejection with no token to sit on: every token accepts the value (`@` takes
\ `^a`, answers `a`) and only the DECLARED output row rejects it, after the
\ last token was checked. The reason is still the raw-cell one.
: CASE-SIGNATURE-BOUNDARY ( -- )
   s" the declared output row rejects it too, and names the same rule" T-LABEL
   ARM
   [: s" : RCP-VBASE ( -- ^u8 ) RCP-V @ ;" evaluate-closed ;] 70 TTHROWSQ
   NAMED
   DISARM ;

\ The RETURN row is judged by the same unifier and named the same way: `>r`
\ moves any one cell, and a branch join judges the arms' return rows against
\ each other, one carrying the raw cell's value, the other the TASK slot's real
\ address.
: CASE-RETURN-JOIN ( -- )
   s" a branch join on the return row names it as well" T-LABEL
   ARM
   [: s" : RCP-VJOIN ( n -- ) 0= IF RCP-V @ >r ELSE RCP-SLOT >r THEN r> drop ;" evaluate-closed ;]
      70 TTHROWSQ
   NAMED
   DISARM ;

\ The executable value: with `variable ZQW  : ZQWQ ( -- ^[ -- n ] ) ZQW ;  :
\ I1 ( -- n ) ZQWQ @ execute ;`, `1 ZQW !  I1` would branch to address 1. The
\ fetched value carries a declared quotation type, so the opaque-execute rule
\ (which judges opacity, not provenance) never fires; the rejection lands on the
\ accessor, so the cell never gets a code type.

: CASE-VARIABLE-AS-XT-CELL ( -- )
   s" a plain variable cannot be declared to hold an execution token" T-LABEL
   ARM
   [: s" : RCP-QCELL ( -- ^[ -- n ] ) RCP-V ;" evaluate-closed ;] 70 TTHROWSQ
   NAMED-EXEC
   DISARM ;

: CASE-CREATE-AS-XT-CELL ( -- )
   s" a create'd cell gets the same answer" T-LABEL
   ARM
   [: s" : RCP-QCELLC ( -- ^[ -- n ] ) RCP-C ;" evaluate-closed ;] 70 TTHROWSQ
   NAMED-EXEC
   DISARM ;

\ The write half. Rejecting the accessor alone would leave `!` free to put a
\ quotation into the cell for a later mention to read back.
: CASE-QUOTATION-STORE ( -- )
   s" a quotation cannot be stored into an undeclared cell either" T-LABEL
   ARM
   [: s" : RCP-QPUT ( -- ) [: 1 ;] RCP-V ! ;" evaluate-closed ;] 70 TTHROWSQ
   NAMED-EXEC
   DISARM ;

\ The engine's own `xt!` declares a code cell; a program's word of that name is
\ an ordinary store.
: CASE-XT-STORE-NAME ( -- )
   s" a program's word named xt! stores no quotation into a raw cell" T-LABEL
   ARM
   [: s" : xt! ( a ^a -- ) ! ;  : RCP-XTPUT ( -- ) [: 1 ;] RCP-V xt! ;" evaluate-closed ;]
      70 TTHROWSQ
   NAMED-EXEC
   DISARM
   s" nor does a package's" T-LABEL
   ARM
   [: s" package RCP-XTPKG : xt! ( a ^a -- ) ! ; : PUT ( -- ) [: 1 ;] RCP-V xt! ; ;package"
      evaluate-closed ;] 70 TTHROWSQ
   NAMED-EXEC
   DISARM
   s" two used packages' xt! leave a local of that name unambiguous" T-LABEL
   [: s" package RCP-XTP public : xt! ( n -- ) drop ; ;package" evaluate-closed ;] 0 TTHROWSQ
   [: s" package RCP-XTR public : xt! ( n -- ) drop ; ;package" evaluate-closed ;] 0 TTHROWSQ
   [: s" using RCP-XTP using RCP-XTR : RCP-XTLOC ( n -- n ) {: xt!:n :} xt! 1 + ; ;using ;using"
      evaluate-closed ;] 0 TTHROWSQ
   s" and a package's own definition of it" T-LABEL
   [: s" using RCP-XTP using RCP-XTR package RCP-XTOWN : xt! ( n -- n ) 1 + ; ;package ;using ;using"
      evaluate-closed ;] 0 TTHROWSQ ;

: CASE-OPAQUE-XT-STORE ( -- )
   s" a compiled opaque tick cannot enter raw storage" T-LABEL
   ARM
   [: s" : RCP-OPAQUEPUT ( -- ) ['] execute RCP-V ! ;" evaluate-closed ;]
      70 TTHROWSQ
   NAMED-EXEC
   DISARM ;

\ Control for the return-row case: a return row that does not balance keeps the
\ return-stack reason and stays unnamed.
: CASE-RETURN-BALANCE ( -- )
   s" an ordinary return-stack mismatch is still not named by this rule" T-LABEL
   ARM
   [: s" : RCP-RBAL ( -- ) 1 >r ;" evaluate-closed ;] 70 TTHROWSQ
   CODE$ LACKS?  VALUE-REASON$ LACKS?  RETURN-REASON$ HAS?
   DISARM ;

\ A `create`d byte buffer is the honest use of raw storage: the pointee binds to
\ the scalar `u8` con.
\ Control: a `create`d byte buffer made a str by `>str` certifies.
: CASE-BYTE-BUFFER ( -- )
   s" a create'd byte buffer still certifies through type" T-LABEL
   [: s" : RCP-SHOW ( -- ) RCP-BYTES 4 >str type ;" evaluate-closed ;] 0 TTHROWSQ ;

\ The latch is raised inside the unifier, so an entry that is then thrown away
\ can raise it: TRY-PRIMS tries each candidate, and `V @ cell+` rejects the `^a
\ -- ^a` entry then succeeds on `n -- n`. A later rejection keeps its own
\ reason.
: CASE-ABANDONED-CANDIDATE ( -- )
   s" a candidate entry that was abandoned does not name the real rejection" T-LABEL
   ARM
   [: s" : RCP-SPEC ( -- n ) RCP-V @ cell+ 0= ;" evaluate-closed ;] 70 TTHROWSQ
   CODE$ LACKS?  VALUE-REASON$ LACKS?
   DISARM ;

\ The DECLARED code cells. A rule that also rejected these would reject every
\ hook the engine ships: the storage word mints the quotation type, so the cell
\ is a code cell by declaration and its fetched value is executed with a known
\ row.
: CASE-TYPED-VARIABLE-XT ( -- )
   s" a TYPED-VARIABLE code cell still certifies, and is still executed" T-LABEL
   [: s" : RCP-HKACC ( -- ^[ -- n ] ) RCP-HK ;" evaluate-closed ;] 0 TTHROWSQ
   [: s" : RCP-HKRUN ( -- n ) RCP-HK @ execute ;" evaluate-closed ;] 0 TTHROWSQ
   [: s" : RCP-HKPUT ( -- ) [: 1 ;] RCP-HK ! ;" evaluate-closed ;] 0 TTHROWSQ ;

: CASE-TYPED-BUFFER-XT ( -- )
   s" and a TYPED-BUFFER of hooks certifies the same way" T-LABEL
   [: s" : RCP-HKBRUN ( -- n ) 0 RCP-HKB @ execute ;" evaluate-closed ;] 0 TTHROWSQ ;

: CASE-DEFER-IS ( -- )
   s" defer/is is the other declared code cell and is untouched" T-LABEL
   [: s" defer RCP-DF ( -- n )" evaluate-closed ;] 0 TTHROWSQ
   [: s" : RCP-DFB ( -- ) [: 7 ;] is RCP-DF ;" evaluate-closed ;] 0 TTHROWSQ
   [: s" : RCP-DFC ( -- n ) RCP-DF ;" evaluate-closed ;] 0 TTHROWSQ ;

\ A TASK:+USER slot of n publishes `-- ^n`: a fetch through the value it
\ holds is rejected, without the raw-cell code.
: CASE-TASK-SLOT ( -- )
   s" a TASK:+USER slot's rejection is not the raw-cell one" T-LABEL
   ARM
   [: s" : RCP-SPEEK ( -- n ) RCP-SLOT @ @ ;" evaluate-closed ;] 70 TTHROWSQ
   CODE$ LACKS?  VALUE-REASON$ LACKS?
   DISARM ;

\ The definer of a reserved DATA cell and the DATA-CELL it reads through are
\ private to POINTER-STORAGE, so no program mints a `^^u8` at a DATA offset.
: UNDEFINED$ ( -- str )
   S\" \"code\":\"E-UNDEFINED\"" ;

: CASE-RESERVED-CELL ( -- )
   s" a program cannot declare a reserved DATA cell" T-LABEL
   ARM
   [: S\" $3800 RESERVED-PTR-U8-CELL RCP-RN  : RCP-RFORGE ( -- ) s\" x\" drop RCP-RN ! ;"
      evaluate-closed ;] 70 TTHROWSQ
   UNDEFINED$ HAS?  S\" \"message\":\"cannot find word `RESERVED-PTR-U8-CELL`\"" HAS?
   DISARM ;

: CASE-DATA-CELL ( -- )
   s" nor take a DATA cell at an offset" T-LABEL
   ARM
   [: s" : RCP-P16 ( ^u8 -- ) $360 POINTER-STORAGE:DATA-CELL ! ;" evaluate-closed ;]
      70 TTHROWSQ
   UNDEFINED$ HAS?  S\" \"message\":\"cannot find word `POINTER-STORAGE:DATA-CELL`\"" HAS?
   DISARM ;

public

: RUN ( -- )
   T-RESET
   CASE-VARIABLE
   CASE-VARIABLE-STORE
   CASE-CREATE
   CASE-CONSTANT
   CASE-HERE
   CASE-BYTE-FETCH
   CASE-POINTER-IN
   CASE-FIELD-FORGE
   CASE-FIELD-FORGE-NOMINAL
   CASE-FIELD-POINTER-CELL
   CASE-DOES-CLAUSE
   CASE-SIGNATURE-BOUNDARY
   CASE-RETURN-JOIN
   CASE-RETURN-BALANCE
   CASE-ABANDONED-CANDIDATE
   CASE-VARIABLE-AS-XT-CELL
   CASE-CREATE-AS-XT-CELL
   CASE-QUOTATION-STORE
   CASE-XT-STORE-NAME
   CASE-OPAQUE-XT-STORE
   CASE-BYTE-BUFFER
   CASE-TYPED-VARIABLE-XT
   CASE-TYPED-BUFFER-XT
   CASE-DEFER-IS
   CASE-TASK-SLOT
   CASE-RESERVED-CELL
   CASE-DATA-CELL
   T-REPORT ;

;package

RAW-CELL-PTR-TEST:RUN
