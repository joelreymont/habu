\ prims.f - the engine primitive specification, one machine-independent table.
\ Each entry names one primitive and states its checker effect once: a build
\ states the table, as the build before it wrote it, onto checker.f's `PE-*`
\ constructors (src/habu/link-kernel.f STATE-PRIMS), each backend
\ registers a body under the entry's name (src/habu/primitive-registry.f
\ SPEC-CHECK rejects a body with no entry, COMPLETE an entry with no body), and a
\ REF names its checked reference. Loads ahead of src/core/checker.f, over
\ engine primitives only.

package PRIM-SPEC

public

\ K-ELAB carries no effect: a primitive whose checker elaborates its effect has a
\ body and an explicit entry, so the completeness gate passes by an entry, not silence.
0 constant K-PRIM            \ a global entry
1 constant K-PKG-PRIVATE     \ a package entry closed by ECLOSE-PRIVATE: only the
                             \ owning package's checked bodies resolve it
2 constant K-ELAB            \ the checker elaborates this primitive's effect

\ One code per checker row constructor.
 1 constant A-IN
 2 constant A-OUT
 3 constant A-VAR-A
 4 constant A-VAR-B
 5 constant A-VAR-C
 6 constant A-VAR-D
 7 constant A-VAR-E
 8 constant A-NUM
 9 constant A-BOOL
10 constant A-REAL
11 constant A-U8
12 constant A-PTR
13 constant A-RAW
14 constant A-QUOT
15 constant A-QUOT-END
16 constant A-FINALLY
17 constant A-DBASE          \ DBASE-kind the pending pointee: the DATA region's base, the address OF nothing
18 constant A-OFF            \ mark the pending pointee as an INTEGER-offset step: a null riding it becomes a DATA-base pointer
19 constant A-QUOT-IN
20 constant A-QUOT-OUT
21 constant A-C2-INVOKE
22 constant A-BASE           \ the pending pointee binds only a base address's own pointee: a distance entry's base operand
23 constant A-NULL           \ NULL-kind the pending pointee: the null, a pointer to no element, permissive inside a pointee
\ ADDR-kind the pending pointee: any type, any family, for an entry that reads,
\ writes and sizes nothing through it.
24 constant A-ADDR
\ A quotation input whose input and output rows are independent: [ R -- S ].
25 constant A-QUOT-ANY
\ Package C2-MEM's stow-layout, taken whole.
26 constant A-STOW-LAYOUT
\ `str`: a string as one value, its base address and byte length.
27 constant A-STR
\ STORED-kind the pending pointee: any stored type, a closed record or family
\ included, as a declared `^a` takes it.
28 constant A-STORED
\ CELL-kind the pending var: a one-cell value the primitive reads.
29 constant A-CELL
\ `SPAN:span<t>`, t the operand: a base address below a reach in bytes.
30 constant A-SPAN
\ NOMINAL-kind the pending var: a one-cell family value the primitive compares.
31 constant A-NOMINAL
\ `nullable<t>`, t the operand: an address of a t, or zero.
32 constant A-NULLABLE
\ `u32`: a four-byte unsigned integer, as a pointee whose `@` and `!` move four bytes.
33 constant A-U32

private
EXPORT BOOT:ptr-cell-mark
EXPORT POINTER-STORAGE:PERSISTED-TABLE-BASE
EXPORT POINTER-STORAGE:PERSISTED-OPTION-CELL

\ Each entry is a datum laid where it is declared: an aligned header of ENTRY-CELLS
\ cells, its first an address cell holding the entry declared before it, none
\ for the first, then its package and name bytes, its atoms and its REF's
\ bytes, each offset taken from the entry's own start. LAST-ENTRY holds the newest
\ entry; ENTRIES-INDEX lays the index, a datum whose address cell i holds entry i, so
\ any consumer walks the table by index through INDEX.
11 constant ENTRY-CELLS

0 constant F-PREV
1 constant F-KIND
2 constant F-NAME-OFF
3 constant F-NAME-LEN
4 constant F-PKG-OFF
5 constant F-PKG-LEN
6 constant F-CODE-OFF
7 constant F-CODE-LEN
8 constant F-FLAGS
9 constant F-REF-OFF
10 constant F-REF-LEN

1 constant FL-TRUSTED-ONLY
2 constant FL-FIXED-ABI
4 constant FL-IMMEDIATE

variable ENTRY-N
PERSISTED-OPTION-CELL LAST-ENTRY
PERSISTED-TABLE-BASE INDEX

CAST: >LINK ( ^n -- ^nullable<n> )

: HEADER-FIELD ( ^n n -- ^n )
   cells + ;

\ The entry ENTRY-OPEN opened last, which every field write follows.
: NEWEST-ENTRY ( -- ^n )
   LAST-ENTRY @ MATCH nullable
      none OF s" prims: an entry field is written before any entry opens"
         EXIT-STATUS:INTERNAL die ENDOF
      some OF ENDOF
   ;MATCH ;

: OPEN-FIELD ( n -- ^n )
   NEWEST-ENTRY swap HEADER-FIELD ;

\ The offset of `here` from the open entry's start.
: ENTRY-HERE ( -- n )
   here NEWEST-ENTRY BYTE-VIEW - ;

: ENTRY-PREV ( ^n -- nullable<n> )
   F-PREV HEADER-FIELD >LINK @ ;

: INDEX-BASE ( -- ^n )
   INDEX @ ;

: ENTRY-AT ( n -- ^n )
   INDEX-BASE swap ptr-field @ ;

\ SLOT addresses an entry the caller has already bounded.
: SLOT ( n n -- ^n ) {: entry:n field:n :}
   entry ENTRY-AT field HEADER-FIELD ;

: ENTRY-FIELD ( n n -- ^n ) SLOT ;

: NAME-SPAN, ( str -- ) {: s:str :}
   s STR:LEN 0 ?do s STR:DATA i + c@ c, loop ;

: CODE, ( n -- ) {: code:n :}
   F-REF-LEN OPEN-FIELD @ 0 <> IF
      s" prims: an atom follows REF in entry " ERROR-TEXT:TYPE
      NEWEST-ENTRY BYTE-VIEW F-NAME-OFF OPEN-FIELD @ + F-NAME-LEN OPEN-FIELD @ >str
      EXIT-STATUS:INTERNAL die
   THEN
   code c,
   1 F-CODE-LEN OPEN-FIELD +! ;

\ Spelled like the checker's row constructors, and private to this package so
\ both spellings can exist: the checker's build terms, these append the code
\ that names one.
: PE-IN          A-IN CODE, ;
: PE-OUT         A-OUT CODE, ;
: PE-A           A-VAR-A CODE, ;
: PE-B           A-VAR-B CODE, ;
: PE-C           A-VAR-C CODE, ;
: PE-D           A-VAR-D CODE, ;
: PE-N           A-NUM CODE, ;
: PE-F           A-BOOL CODE, ;
: PE-R           A-REAL CODE, ;
: PE-U8          A-U8 CODE, ;
: PE-STR         A-STR CODE, ;
: PE-PTR-A       A-VAR-A CODE, A-PTR CODE, ;
: PE-PTR-B       A-VAR-B CODE, A-PTR CODE, ;
: PE-PTR-C       A-VAR-C CODE, A-PTR CODE, ;
: PE-PTR-D       A-VAR-D CODE, A-PTR CODE, ;
: PE-PTR-E       A-VAR-E CODE, A-PTR CODE, ;
: PE-PTR-N       A-NUM CODE, A-PTR CODE, ;
: PE-PTR-U8      A-U8 CODE, A-PTR CODE, ;
: PE-PTR-U32     A-U32 CODE, A-PTR CODE, ;
: PE-PTR-PTR-B   A-VAR-B CODE, A-PTR CODE, A-PTR CODE, ;
: PE-PTR-A-RAW   A-VAR-A CODE, A-RAW CODE, A-PTR CODE, ;
: PE-PTR-A-DBASE A-VAR-A CODE, A-DBASE CODE, A-PTR CODE, ;
: PE-PTR-A-NULL  A-VAR-A CODE, A-NULL CODE, A-PTR CODE, ;
: PE-PTR-A-ADDR  A-VAR-A CODE, A-ADDR CODE, A-PTR CODE, ;
: PE-PTR-A-OFF   A-VAR-A CODE, A-OFF CODE, A-PTR CODE, ;
: PE-PTR-B-BASE  A-VAR-B CODE, A-BASE CODE, A-PTR CODE, ;
: PE-PTR-A-STORED A-VAR-A CODE, A-STORED CODE, A-PTR CODE, ;
: PE-A-CELL      A-VAR-A CODE, A-CELL CODE, ;
: PE-A-NOMINAL   A-VAR-A CODE, A-NOMINAL CODE, ;
: PE-SPAN-U8     A-U8 CODE, A-SPAN CODE, ;
: PE-SPAN-A      A-VAR-A CODE, A-SPAN CODE, ;
: PE-NULLABLE-U8 A-U8 CODE, A-NULLABLE CODE, ;
: PE-NULLABLE-N  A-NUM CODE, A-NULLABLE CODE, ;
\ PE-Q opens a quotation the primitive runs before it returns; PE-QANY is an xt it keeps.
: PE-Q           A-QUOT CODE, ;
: PE-QIN         A-QUOT-IN CODE, ;
: PE-QOUT        A-QUOT-OUT CODE, ;
: ;PE-Q          A-QUOT-END CODE, ;
: PE-FINALLY     A-FINALLY CODE, ;
: PE-C2-INVOKE   A-C2-INVOKE CODE, ;
: PE-STOW-LAYOUT A-STOW-LAYOUT CODE, ;
: PE-QANY        A-QUOT-ANY CODE, ;

: ENTRY-OPEN ( n -- ) {: kind:n :}
   datum
   here CELL-VIEW {: at:^ :}
   here 0 , ptr-cell-mark
   LAST-ENTRY @ at F-PREV HEADER-FIELD >LINK !
   kind ,
   ENTRY-CELLS 2 - 0 ?do 0 , loop
   at NULLABLE:SOME LAST-ENTRY ! ;

\ The name is the last token an opener parses; the entry's atoms follow it.
: ENTRY-NAME ( -- )
   ENTRY-HERE F-NAME-OFF OPEN-FIELD !
   parse-name dup STR:LEN F-NAME-LEN OPEN-FIELD ! NAME-SPAN,
   ENTRY-HERE F-CODE-OFF OPEN-FIELD !
   0 F-CODE-LEN OPEN-FIELD ! ;

: ENTRY-CLOSE ( -- )
   ENTRY-N @ 1 + ENTRY-N ! ;

\ An entry body holds only atoms, `PE-...` or `;PE-...`, and flag words, which
\ parse nothing, and `REF name` clauses, so the first closer outside a REF
\ clause ends the entry. An atom after REF would put the REF's bytes inside the
\ entry's atoms, so CODE, rejects it.
: EPRIM: ( -- )
   K-PRIM ENTRY-OPEN ENTRY-NAME ;

: EPRIM; ( -- )
   ENTRY-CLOSE ;

: EPPRIM: ( -- )
   K-PKG-PRIVATE ENTRY-OPEN
   ENTRY-HERE F-PKG-OFF OPEN-FIELD !
   parse-name dup STR:LEN F-PKG-LEN OPEN-FIELD ! NAME-SPAN,
   ENTRY-NAME ;

: ECLOSE-PRIVATE ( -- )
   ENTRY-CLOSE ;

\ REF names the reference implementation in checked Habu that runs beside each
\ backend's body over the same cases. A reference never shadows a
\ primitive spelling, so the clause spells `PRIM-REF:ADD`, not `PRIM-REF:+`. An
\ entry carries one only where the semantics can be written WITHOUT the primitive
\ it answers for and where the gate exercises it; the overloads of a name state
\ it on the entry whose instantiation the gate runs.
: REF ( -- )
   ENTRY-HERE F-REF-OFF OPEN-FIELD !
   parse-name dup STR:LEN F-REF-LEN OPEN-FIELD ! NAME-SPAN, ;

\ Marks the open entry a trust boundary: a CHECKED caller is
\ rejected, while a TRUSTED: body may use it.
: ETRUSTED-ONLY ( -- )
   F-FLAGS OPEN-FIELD dup @ FL-TRUSTED-ONLY or swap ! ;

\ Marks the open entry's primitive immediate.
: EIMMEDIATE ( -- )
   F-FLAGS OPEN-FIELD dup @ FL-IMMEDIATE or swap ! ;

\ Marks the open entry's machine body as using the entry's widths and glue
\ without instantiating them.
: EFIXED-ABI ( -- )
   F-FLAGS OPEN-FIELD dup @ FL-FIXED-ABI or swap ! ;

: ELAB: ( -- )
   K-ELAB ENTRY-OPEN ENTRY-NAME ENTRY-CLOSE ;

\ Run once after the last entry: index cell i holds entry i, filled from the last
\ entry back through F-PREV.
: ENTRIES-INDEX ( -- )
   datum
   here CELL-VIEW {: at:^ :}
   ENTRY-N @ 0 ?do here 0 , ptr-cell-mark loop
   LAST-ENTRY @
   ENTRY-N @ 0 ?do
      MATCH nullable
         none OF s" prims: fewer entries are linked than ENTRY-N counts"
            EXIT-STATUS:INTERNAL die ENDOF
         some OF ENDOF
      ;MATCH
      dup at ENTRY-N @ 1 - i - ptr-field !
      ENTRY-PREV
   loop drop
   at INDEX ! ;

public

: COUNT ( -- n )
   ENTRY-N @ ;

: KIND@ ( n -- n )
   F-KIND ENTRY-FIELD @ ;

: NAME$ ( n -- str ) {: entry:n :}
   entry ENTRY-AT BYTE-VIEW entry F-NAME-OFF ENTRY-FIELD @ +  entry F-NAME-LEN ENTRY-FIELD @ >str ;

: PKG$ ( n -- str ) {: entry:n :}
   entry ENTRY-AT BYTE-VIEW entry F-PKG-OFF ENTRY-FIELD @ +  entry F-PKG-LEN ENTRY-FIELD @ >str ;

: REF$ ( n -- str ) {: entry:n :}
   entry ENTRY-AT BYTE-VIEW entry F-REF-OFF ENTRY-FIELD @ +  entry F-REF-LEN ENTRY-FIELD @ >str ;

: TRUSTED-ONLY? ( n -- bool )
   F-FLAGS ENTRY-FIELD @ FL-TRUSTED-ONLY and 0 <> ;

: FIXED-ABI? ( n -- bool )
   F-FLAGS ENTRY-FIELD @ FL-FIXED-ABI and 0 <> ;

: IMMEDIATE? ( n -- bool )
   F-FLAGS ENTRY-FIELD @ FL-IMMEDIATE and 0 <> ;

: CODE-LEN@ ( n -- n )
   F-CODE-LEN ENTRY-FIELD @ ;

: CODE@ ( n n -- n ) {: entry:n idx:n :}
   entry ENTRY-AT BYTE-VIEW entry F-CODE-OFF ENTRY-FIELD @ + idx + c@ ;

\ Exact spelling: a body registered under a different case is a different entry
\ and must say so. The index lives on the stack: a lookup leaves no state in
\ the image.
: FIND ( str -- n ) {: s:str :}
   0
   BEGIN dup ENTRY-N @ < WHILE
      dup NAME$ s STR:= IF EXIT THEN
      1 +
   REPEAT
   drop -1 ;

private

8 SCRATCH-BUFFER: OUT-CELL

\ Hands n to the sink as eight bytes, low byte first.
: N-OUT ( n [ str -- ] -- )
   {: n:n sink :}
   8 0 ?do  n i 8 * rshift >U8  OUT-CELL i + c!  loop
   OUT-CELL 8 >str sink execute ;

: FLAG-OUT ( bool [ str -- ] -- )
   {: f:bool sink :}
   f if 1 else 0 then sink N-OUT ;

\ Its length, then its bytes padded with zeros to 8.
: NAME-OUT ( str [ str -- ] -- )
   {: s:str sink :}
   s STR:LEN sink N-OUT  s sink execute
   0 s STR:LEN - 7 and {: pad:n :}
   8 0 ?do  0 OUT-CELL i + c!  loop
   OUT-CELL pad >str sink execute ;

: ENTRY-OUT ( n [ str -- ] -- )
   {: entry:n sink :}
   entry KIND@ sink N-OUT
   entry TRUSTED-ONLY? sink FLAG-OUT
   entry FIXED-ABI? sink FLAG-OUT
   entry NAME$ sink NAME-OUT
   entry PKG$ sink NAME-OUT
   entry CODE-LEN@ dup sink N-OUT
   0 ?do  entry i CODE@ sink N-OUT  loop ;

public

\ The entry count, then each entry in table order, which overloads keep: kind, trusted-only, fixed-ABI, name, package, atom
\ count and atoms, each number eight bytes low byte first. The sink takes them in pieces.
: ENTRIES-WRITE ( [ str -- ] -- )
   {: sink :}
   ENTRY-N @ sink N-OUT
   ENTRY-N @ 0 ?do  i sink ENTRY-OUT  loop ;

private

\ THE ENTRIES ARE THE CHECKER'S AXIOMS: a primitive has no Habu body to infer an
\ effect from. An entry with a REF is held to its reference; an entry with none
\ (every syscall, control, defining-word, image, FFI and atomic entry) is held
\ only by the engine rebuilding itself through these entries and by the programs
\ the gate runs on it.
EPRIM: finally PE-FINALLY EPRIM;
\ The C2 runtime's scoped invocation is package C2-MEM's.
EPPRIM: C2-MEM c2-invoke PE-C2-INVOKE ECLOSE-PRIVATE
\ The C2 runtime passes the stow-layout, then the frame's bytes; this narrow
\ machine transfer takes the layout whole.
EPPRIM: C2-MEM c2-init-stow
   PE-PTR-U8 PE-IN PE-N PE-IN PE-A PE-IN PE-B PE-IN
   PE-STOW-LAYOUT PE-IN PE-PTR-U8 PE-IN
   PE-PTR-U8 PE-OUT PE-N PE-OUT PE-B PE-OUT ECLOSE-PRIVATE
EPPRIM: C2-MEM c2-records-stow
   PE-PTR-U8 PE-IN PE-N PE-IN PE-N PE-IN PE-A PE-IN PE-B PE-IN
   PE-STOW-LAYOUT PE-IN PE-PTR-U8 PE-IN
   PE-PTR-U8 PE-OUT PE-N PE-OUT PE-B PE-OUT ECLOSE-PRIVATE

EPPRIM: SOURCE-ROOT source-file-run PE-Q ;PE-Q PE-IN ECLOSE-PRIVATE

EPRIM: dup   PE-A PE-IN  PE-A PE-OUT PE-A PE-OUT REF PRIM-REF:S-DUP EPRIM;
EPRIM: drop  PE-A PE-IN REF PRIM-REF:S-DROP EPRIM;
EPRIM: swap  PE-A PE-IN PE-B PE-IN  PE-B PE-OUT PE-A PE-OUT REF PRIM-REF:S-SWAP EPRIM;
EPRIM: over  PE-A PE-IN PE-B PE-IN  PE-A PE-OUT PE-B PE-OUT PE-A PE-OUT
            REF PRIM-REF:S-OVER EPRIM;
EPRIM: nip   PE-A PE-IN PE-B PE-IN  PE-B PE-OUT REF PRIM-REF:S-NIP EPRIM;
EPRIM: tuck  PE-A PE-IN PE-B PE-IN  PE-B PE-OUT PE-A PE-OUT PE-B PE-OUT
            REF PRIM-REF:S-TUCK EPRIM;
EPRIM: rot   PE-A PE-IN PE-B PE-IN PE-C PE-IN  PE-B PE-OUT PE-C PE-OUT PE-A PE-OUT
            REF PRIM-REF:S-ROT EPRIM;
EPRIM: -rot  PE-A PE-IN PE-B PE-IN PE-C PE-IN  PE-C PE-OUT PE-A PE-OUT PE-B PE-OUT
            REF PRIM-REF:S-UNROT EPRIM;
EPRIM: 2dup  PE-A PE-IN PE-B PE-IN  PE-A PE-OUT PE-B PE-OUT PE-A PE-OUT PE-B PE-OUT
            REF PRIM-REF:S-2DUP EPRIM;
EPRIM: 2drop PE-A PE-IN PE-B PE-IN REF PRIM-REF:S-2DROP EPRIM;
EPRIM: 2swap PE-A PE-IN PE-B PE-IN PE-C PE-IN PE-D PE-IN
            PE-C PE-OUT PE-D PE-OUT PE-A PE-OUT PE-B PE-OUT REF PRIM-REF:S-2SWAP EPRIM;
EPRIM: 2over PE-A PE-IN PE-B PE-IN PE-C PE-IN PE-D PE-IN
            PE-A PE-OUT PE-B PE-OUT PE-C PE-OUT PE-D PE-OUT PE-A PE-OUT PE-B PE-OUT
            REF PRIM-REF:S-2OVER EPRIM;

EPRIM: +      PE-N PE-IN PE-N PE-IN  PE-N PE-OUT REF PRIM-REF:ADD EPRIM;
\ The PE-PTR-B-BASE entries precede `^a ^a`, so `X NULL-PTR -` matches the
\ null's pointee alone and publishes no null kind.
EPRIM: +      PE-PTR-A-OFF PE-IN PE-N PE-IN  PE-PTR-A PE-OUT EPRIM;
EPRIM: +      PE-N PE-IN PE-PTR-A-OFF PE-IN  PE-PTR-A PE-OUT EPRIM;
EPRIM: -      PE-N PE-IN PE-N PE-IN  PE-N PE-OUT REF PRIM-REF:SUB EPRIM;
EPRIM: -      PE-PTR-A-OFF PE-IN PE-N PE-IN  PE-PTR-A PE-OUT EPRIM;
EPRIM: -      PE-PTR-A-ADDR PE-IN PE-PTR-B-BASE PE-IN  PE-N PE-OUT EPRIM;
EPRIM: -      PE-PTR-B-BASE PE-IN PE-PTR-A-ADDR PE-IN  PE-N PE-OUT EPRIM;
EPRIM: -      PE-PTR-A-ADDR PE-IN PE-PTR-A-ADDR PE-IN  PE-N PE-OUT EPRIM;
EPRIM: *      PE-N PE-IN PE-N PE-IN  PE-N PE-OUT REF PRIM-REF:MUL EPRIM;
EPRIM: and    PE-N PE-IN PE-N PE-IN  PE-N PE-OUT REF PRIM-REF:BAND EPRIM;
EPRIM: and    PE-F PE-IN PE-F PE-IN  PE-F PE-OUT REF PRIM-REF:BAND-F EPRIM;
EPRIM: or     PE-N PE-IN PE-N PE-IN  PE-N PE-OUT REF PRIM-REF:BOR EPRIM;
EPRIM: or     PE-F PE-IN PE-F PE-IN  PE-F PE-OUT REF PRIM-REF:BOR-F EPRIM;
EPRIM: xor    PE-N PE-IN PE-N PE-IN  PE-N PE-OUT REF PRIM-REF:BXOR EPRIM;
EPRIM: xor    PE-F PE-IN PE-F PE-IN  PE-F PE-OUT REF PRIM-REF:BXOR-F EPRIM;
EPRIM: 1+     PE-N PE-IN  PE-N PE-OUT REF PRIM-REF:INC EPRIM;
EPRIM: 1+     PE-PTR-A-OFF PE-IN  PE-PTR-A PE-OUT EPRIM;
EPRIM: 1-     PE-N PE-IN  PE-N PE-OUT REF PRIM-REF:DEC EPRIM;
EPRIM: 1-     PE-PTR-A-OFF PE-IN  PE-PTR-A PE-OUT EPRIM;
EPRIM: negate PE-N PE-IN  PE-N PE-OUT REF PRIM-REF:NEG EPRIM;
EPRIM: invert PE-N PE-IN  PE-N PE-OUT REF PRIM-REF:BNOT EPRIM;
\ The zero bits above the highest set bit, and below the lowest: 64 for 0.
EPRIM: leading-zeros  PE-N PE-IN  PE-N PE-OUT REF PRIM-REF:HIGH-ZEROS EPRIM;
EPRIM: trailing-zeros PE-N PE-IN  PE-N PE-OUT REF PRIM-REF:LOW-ZEROS EPRIM;
EPRIM: 0=     PE-A-CELL PE-IN  PE-F PE-OUT EPRIM;
EPRIM: 0<     PE-N PE-IN  PE-F PE-OUT REF PRIM-REF:ZERO-NEG? EPRIM;
EPRIM: 0<>    PE-A-CELL PE-IN  PE-F PE-OUT REF PRIM-REF:NONZERO? EPRIM;
EPRIM: =      PE-N PE-IN PE-N PE-IN  PE-F PE-OUT REF PRIM-REF:EQ EPRIM;
EPRIM: =      PE-PTR-A-ADDR PE-IN PE-PTR-A-ADDR PE-IN  PE-F PE-OUT EPRIM;
\ Two values of one one-cell opaque family are one value when their cells are.
EPRIM: =      PE-A-NOMINAL PE-IN PE-A-NOMINAL PE-IN  PE-F PE-OUT EPRIM;
EPRIM: <      PE-N PE-IN PE-N PE-IN  PE-F PE-OUT REF PRIM-REF:LT EPRIM;
EPRIM: <      PE-PTR-A-ADDR PE-IN PE-PTR-A-ADDR PE-IN  PE-F PE-OUT EPRIM;
EPRIM: >      PE-N PE-IN PE-N PE-IN  PE-F PE-OUT REF PRIM-REF:GT EPRIM;
EPRIM: >      PE-PTR-A-ADDR PE-IN PE-PTR-A-ADDR PE-IN  PE-F PE-OUT EPRIM;
EPRIM: <>     PE-N PE-IN PE-N PE-IN  PE-F PE-OUT REF PRIM-REF:NEQ EPRIM;
EPRIM: <>     PE-PTR-A-ADDR PE-IN PE-PTR-A-ADDR PE-IN  PE-F PE-OUT EPRIM;
EPRIM: <>     PE-A-NOMINAL PE-IN PE-A-NOMINAL PE-IN  PE-F PE-OUT EPRIM;
EPRIM: <=     PE-N PE-IN PE-N PE-IN  PE-F PE-OUT REF PRIM-REF:LE EPRIM;
EPRIM: <=     PE-PTR-A-ADDR PE-IN PE-PTR-A-ADDR PE-IN  PE-F PE-OUT EPRIM;
EPRIM: >=     PE-N PE-IN PE-N PE-IN  PE-F PE-OUT REF PRIM-REF:GE EPRIM;
EPRIM: >=     PE-PTR-A-ADDR PE-IN PE-PTR-A-ADDR PE-IN  PE-F PE-OUT EPRIM;
EPRIM: /      PE-N PE-IN PE-N PE-IN  PE-N PE-OUT REF PRIM-REF:DIV EPRIM;
EPRIM: mod    PE-N PE-IN PE-N PE-IN  PE-N PE-OUT REF PRIM-REF:REM EPRIM;
EPRIM: /mod   PE-N PE-IN PE-N PE-IN  PE-N PE-OUT PE-N PE-OUT REF PRIM-REF:DIVREM EPRIM;
EPRIM: abs    PE-N PE-IN  PE-N PE-OUT REF PRIM-REF:ABSOLUTE EPRIM;
EPRIM: min    PE-N PE-IN PE-N PE-IN  PE-N PE-OUT REF PRIM-REF:MINIMUM EPRIM;
EPRIM: max    PE-N PE-IN PE-N PE-IN  PE-N PE-OUT REF PRIM-REF:MAXIMUM EPRIM;
EPRIM: lshift PE-N PE-IN PE-N PE-IN  PE-N PE-OUT REF PRIM-REF:SHL EPRIM;
EPRIM: rshift PE-N PE-IN PE-N PE-IN  PE-N PE-OUT REF PRIM-REF:SHR EPRIM;
EPRIM: cells  PE-N PE-IN  PE-N PE-OUT REF PRIM-REF:CELL-BYTES EPRIM;
EPRIM: cell+  PE-PTR-A-OFF PE-IN  PE-PTR-A PE-OUT EPRIM;
EPRIM: cell+  PE-N PE-IN  PE-N PE-OUT REF PRIM-REF:CELL-STEP EPRIM;
EPRIM: chars  PE-N PE-IN  PE-N PE-OUT REF PRIM-REF:CHAR-BYTES EPRIM;
EPRIM: char+  PE-PTR-A-OFF PE-IN  PE-PTR-A PE-OUT EPRIM;
EPRIM: char+  PE-N PE-IN  PE-N PE-OUT REF PRIM-REF:CHAR-STEP EPRIM;

EPRIM: @          PE-PTR-A PE-IN  PE-A PE-OUT EPRIM;
EPRIM: !          PE-A PE-IN PE-PTR-A PE-IN EPRIM;
\ `xt!` is `!` plus, while a build has an image open and the cell lies in it, the declaration that the cell holds a code address. No type-variable kind admits
\ only quotations, so into an integer cell it type-checks and the loader would shift the integer.
EPPRIM: BOOT xt!        PE-A PE-IN PE-PTR-A PE-IN EFIXED-ABI ECLOSE-PRIVATE
EPPRIM: BOOT ptr-cell-mark PE-PTR-A PE-IN ECLOSE-PRIVATE
EPPRIM: BOOT scratch-cell-mark PE-PTR-A PE-IN ECLOSE-PRIVATE
\ cell-mark-room makes room in the open image's table, when the cell lies in it, for n more declarations, or throws E-XTCELL-GROW.
EPPRIM: BOOT cell-mark-room PE-PTR-A PE-IN PE-N PE-IN ECLOSE-PRIVATE
\ ptr-cell! is xt!'s store for a cell that holds a DATA pointer: it writes the
\ value and declares the cell as ptr-cell-mark declares it.
EPPRIM: BOOT ptr-cell!  PE-A PE-IN PE-PTR-A PE-IN EFIXED-ABI ECLOSE-PRIVATE
\ ptr-field's b is one cell and no nominal: a field read as a pointer to a
\ record, a span or a nominal is a pointer mint, which only a private CAST: makes.
EPRIM: ptr-field  PE-PTR-A PE-IN PE-N PE-IN  PE-PTR-PTR-B PE-OUT EPRIM;
\ Explicit memory views preserve address bits while changing the access type.
EPRIM: byte-view  PE-PTR-A-STORED PE-IN PE-PTR-U8 PE-OUT EPRIM;
EPRIM: cell-view  PE-PTR-U8 PE-IN PE-PTR-N PE-OUT EPRIM;
\ The only crossing between a string's two cells and `str`, the one value they
\ make: base below length either way.
EPRIM: >str       PE-PTR-U8 PE-IN PE-N PE-IN PE-STR PE-OUT EPRIM;
EPRIM: str>       PE-STR PE-IN PE-PTR-U8 PE-OUT PE-N PE-OUT EPRIM;
\ The crossing between a base and a reach in bytes and `SPAN:span<a>`.
EPRIM: >span      PE-PTR-A-STORED PE-IN PE-N PE-IN PE-SPAN-A PE-OUT EPRIM;
EPRIM: span>      PE-SPAN-A PE-IN PE-PTR-A-STORED PE-OUT PE-N PE-OUT EPRIM;
\ A str's base and its byte count.
EPPRIM: STR data PE-STR PE-IN PE-PTR-U8 PE-OUT ECLOSE-PRIVATE
EPPRIM: STR len PE-STR PE-IN PE-N PE-OUT ECLOSE-PRIVATE
\ Little-endian 16- and 32-bit words at any alignment: a fetch zero-extends, a
\ store writes the value's low bits.
EPPRIM: LE u16@ PE-PTR-U8 PE-IN PE-N PE-OUT ECLOSE-PRIVATE
EPPRIM: LE u32@ PE-PTR-U8 PE-IN PE-N PE-OUT ECLOSE-PRIVATE
EPPRIM: LE u16! PE-N PE-IN PE-PTR-U8 PE-IN ECLOSE-PRIVATE
EPPRIM: LE u32! PE-N PE-IN PE-PTR-U8 PE-IN ECLOSE-PRIVATE
\ Source, destination, count: byte i is written after bytes 0..i-1, so a destination
\ inside the source repeats written bytes, unlike memmove; a count <= 0 copies none.
EPPRIM: BYTES copy-forward PE-PTR-U8 PE-IN PE-PTR-U8 PE-IN PE-N PE-IN REF PRIM-REF:BYTEWISE-COPY ECLOSE-PRIVATE
\ Each byte of the span becomes the value; a reach <= 0 writes none.
EPPRIM: SPAN fill-bytes PE-U8 PE-IN PE-SPAN-U8 PE-IN REF PRIM-REF:BYTEWISE-FILL ECLOSE-PRIVATE
\ The address as a number, for a distance or a hash; the way back is a
\ package's private `CAST:`.
EPRIM: PTR>N      PE-PTR-A-ADDR PE-IN PE-N PE-OUT EPRIM;
EPRIM: +!         PE-N PE-IN PE-PTR-N PE-IN REF PRIM-REF:ADD-TO EPRIM;
EPRIM: c@         PE-PTR-U8 PE-IN  PE-U8 PE-OUT EPRIM;
EPRIM: c!         PE-U8 PE-IN PE-PTR-U8 PE-IN EPRIM;
EPRIM: atomic@    PE-PTR-A PE-IN  PE-A PE-OUT EPRIM;
EPRIM: atomic!    PE-A PE-IN PE-PTR-A PE-IN EPRIM;
EPRIM: atomic-u32@ PE-PTR-U8 PE-IN PE-N PE-OUT EPRIM;
EPRIM: atomic-u32! PE-N PE-IN PE-PTR-U8 PE-IN EPRIM;
EPRIM: atomic-add PE-N PE-IN PE-PTR-N PE-IN  PE-N PE-OUT EPRIM;
EPRIM: atomic-cas PE-A PE-IN PE-A PE-IN PE-PTR-A PE-IN  PE-A PE-OUT EPRIM;
EPRIM: fence      EPRIM;
\ `evaluate-closed` runs its text on a data stack of its own and rejects a text
\ that leaves or takes cells with a record and 70, so whatever the text does
\ its net effect is ( -- ) and the entry states the string alone. `evaluate`,
\ whose effect is the text's, stays elaborated below and unsafe in a body.
EPRIM: evaluate-closed PE-STR PE-IN EPRIM;
EPPRIM: SOURCE-ROOT evaluate-range
   PE-STR PE-IN PE-N PE-IN PE-N PE-IN ECLOSE-PRIVATE
EPRIM: count      PE-PTR-U8 PE-IN  PE-STR PE-OUT REF PRIM-REF:COUNTED$ EPRIM;

EPRIM: .            PE-N PE-IN EPRIM;
EPRIM: .s           EPRIM;
EPRIM: depth        PE-N PE-OUT EPRIM;
EPRIM: here         PE-PTR-A-RAW PE-OUT EPRIM;
EPPRIM: CHECKER-RESOLVE bare-tok-imm? PE-STR PE-IN PE-N PE-OUT ECLOSE-PRIVATE
EPRIM: scope-kind?  PE-N PE-IN PE-N PE-OUT EPRIM;
EPRIM: allot        PE-N PE-IN EPRIM;
EPRIM: align        EPRIM;
EPRIM: ,            PE-N PE-IN EPRIM;
EPRIM: c,           PE-N PE-IN EPRIM;
EPRIM: type         PE-STR PE-IN EPRIM;
EPRIM: throw        PE-N PE-IN EPRIM;
EPPRIM: TASK halt-throw PE-N PE-IN ECLOSE-PRIVATE
EPRIM: die          PE-STR PE-IN PE-N PE-IN EPRIM;
EPPRIM: PROFILER die-closed PE-STR PE-IN PE-N PE-IN ECLOSE-PRIVATE

EPRIM: open     PE-PTR-U8 PE-IN PE-N PE-IN PE-N PE-IN  PE-N PE-OUT EPRIM;
EPRIM: read     PE-N PE-IN PE-SPAN-U8 PE-IN  PE-N PE-OUT EPRIM;
EPRIM: ioctl    PE-N PE-IN PE-N PE-IN PE-PTR-A PE-IN  PE-N PE-OUT EPRIM;
\ Fresh pages are bytes, so no caller types memory it never wrote.
EPRIM: map-anon PE-N PE-IN  PE-PTR-U8 PE-OUT PE-N PE-OUT EPRIM;
EPRIM: mmap     PE-N PE-IN PE-N PE-IN PE-N PE-IN PE-N PE-IN PE-N PE-IN PE-N PE-IN  PE-N PE-OUT EPRIM;
EPRIM: open-rd  PE-PTR-U8 PE-IN  PE-N PE-OUT EPRIM;
EPRIM: access   PE-PTR-U8 PE-IN PE-N PE-IN  PE-N PE-OUT EPRIM;
EPRIM: unlink   PE-PTR-U8 PE-IN  PE-N PE-OUT EPRIM;
EPRIM: rename   PE-PTR-U8 PE-IN PE-PTR-U8 PE-IN  PE-N PE-OUT EPRIM;
EPRIM: chmod    PE-PTR-U8 PE-IN PE-N PE-IN  PE-N PE-OUT EPRIM;
EPRIM: symlink  PE-PTR-U8 PE-IN PE-PTR-U8 PE-IN  PE-N PE-OUT EPRIM;
EPRIM: readlink PE-PTR-U8 PE-IN PE-SPAN-U8 PE-IN  PE-N PE-OUT EPRIM;
EPRIM: realpath PE-PTR-U8 PE-IN PE-SPAN-U8 PE-IN  PE-N PE-OUT EPRIM;
\ The calling thread's C errno, a C int: on Windows its last-error value, the
\ DWORD GetLastError reads and SetLastError writes. The running engine answers
\ it, so a cross-build's top level reads the build machine's.
EPRIM: errno-cell PE-PTR-U32 PE-OUT EPRIM;
\ errno n's text into the span by XSI strerror_r: 0, EINVAL for an errno libc
\ does not know, ERANGE for a text the span cuts. The running engine answers.
EPPRIM: OS-FILE strerror-r PE-N PE-IN PE-SPAN-U8 PE-IN  PE-N PE-OUT ECLOSE-PRIVATE
EPRIM: mkdir    PE-PTR-U8 PE-IN PE-N PE-IN  PE-N PE-OUT EPRIM;
EPRIM: rmdir    PE-PTR-U8 PE-IN  PE-N PE-OUT EPRIM;
EPRIM: stat64   PE-PTR-U8 PE-IN PE-PTR-U8 PE-IN  PE-N PE-OUT EPRIM;
EPRIM: lstat64  PE-PTR-U8 PE-IN PE-PTR-U8 PE-IN  PE-N PE-OUT EPRIM;
\ Opens the directory path names, a final symlink followed, read-only and
\ close-on-exec: fd, or -1 at once for any other file.
EPPRIM: SOURCE-ROOT open-dir    PE-PTR-U8 PE-IN  PE-N PE-OUT ECLOSE-PRIVATE
\ Opens path read-only and close-on-exec, never waiting on a FIFO or device
\ nor making a terminal the controlling one: fd, or -1.
EPPRIM: SOURCE-ROOT open-nowait PE-PTR-U8 PE-IN  PE-N PE-OUT ECLOSE-PRIVATE
\ The stat64 layout of the file fd holds, into buf: 0, or -1 and errno.
EPPRIM: SOURCE-ROOT fstat64     PE-N PE-IN PE-PTR-U8 PE-IN  PE-N PE-OUT ECLOSE-PRIVATE
EPRIM: getdirentries64
   PE-N PE-IN PE-SPAN-U8 PE-IN PE-PTR-N PE-IN  PE-N PE-OUT EPRIM;
EPRIM: pipe     PE-N PE-OUT PE-N PE-OUT PE-N PE-OUT EPRIM;
\ libc's allocator: the arguments in C's order, none when the
\ allocation fails.
EPPRIM: HEAP calloc PE-N PE-IN PE-N PE-IN  PE-NULLABLE-U8 PE-OUT ECLOSE-PRIVATE
EPPRIM: HEAP realloc PE-PTR-U8 PE-IN PE-N PE-IN  PE-NULLABLE-U8 PE-OUT ECLOSE-PRIVATE
EPPRIM: HEAP free PE-PTR-U8 PE-IN ECLOSE-PRIVATE
\ madvise(addr, len, advice): 0, or -1 when the system rejects it.
EPPRIM: HEAP madvise PE-PTR-U8 PE-IN PE-N PE-IN PE-N PE-IN  PE-N PE-OUT ECLOSE-PRIVATE
\ mincore(addr, len) over at most 64 pages: bit i set when page i is resident;
\ -1, as for 64 resident pages, when the system rejects it.
EPPRIM: HEAP mincore PE-PTR-U8 PE-IN PE-N PE-IN  PE-N PE-OUT ECLOSE-PRIVATE
EPPRIM: BOOT block-note PE-PTR-A PE-IN PE-N PE-IN ECLOSE-PRIVATE
EPRIM: dup2     PE-N PE-IN PE-N PE-IN  PE-N PE-OUT EPRIM;
EPRIM: close-range PE-N PE-IN PE-N PE-IN  PE-N PE-OUT EPRIM;   \ ( first last -- 0|-1 ) closes every open descriptor first..last, -1 last for all
EPRIM: fcntl    PE-N PE-IN PE-N PE-IN PE-N PE-IN  PE-N PE-OUT EPRIM;
EPRIM: poll     PE-PTR-A PE-IN PE-N PE-IN PE-N PE-IN  PE-N PE-OUT EPRIM;   \ ( fds nfds ms -- nready|0|-errno ) the one unrestartable wait: callers restart on -EINTR
EPRIM: kill     PE-N PE-IN PE-N PE-IN  PE-N PE-OUT EPRIM;
EPRIM: setpgid  PE-N PE-IN PE-N PE-IN  PE-N PE-OUT EPRIM;

EPRIM: spawn-io  PE-PTR-U8 PE-IN PE-N PE-IN PE-N PE-IN PE-N PE-IN  PE-N PE-OUT EPRIM;
EPRIM: spawn-argv-io
   PE-PTR-U8 PE-IN PE-PTR-A PE-IN PE-N PE-IN PE-N PE-IN PE-N PE-IN  PE-N PE-OUT EPRIM;
EPRIM: spawn-argv-env-io
   PE-PTR-U8 PE-IN PE-PTR-A PE-IN PE-PTR-A PE-IN PE-N PE-IN PE-N PE-IN PE-N PE-IN
   PE-N PE-OUT EPRIM;
EPRIM: spawn-argv-env-cwd-io
   PE-PTR-U8 PE-IN PE-PTR-A PE-IN PE-PTR-A PE-IN PE-PTR-U8 PE-IN
   PE-N PE-IN PE-N PE-IN PE-N PE-IN  PE-N PE-OUT EPRIM;
EPRIM: spawn-fds  PE-PTR-A PE-IN  PE-N PE-OUT EPRIM;   \ ( request -- pid|-errno )
EPRIM: fork          PE-N PE-OUT EPRIM;
EPRIM: wait-status   PE-N PE-IN  PE-N PE-OUT EPRIM;
\ Re-indexing a record under its wordlist cell after a write is package XREF's to do.
EPPRIM: XREF record-rekey PE-N PE-IN ECLOSE-PRIVATE
\ Planting and clearing a breakpoint instruction is package DEBUG's.
EPPRIM: DEBUG patch32 PE-N PE-IN PE-PTR-U8 PE-IN ECLOSE-PRIVATE
\ `code-publish ( src dst len -- )` copies an emission into the code arena.
\ CP is always a code slot, the only address the native driver places code at:
\ a four-byte instruction word on ARM64 and a 16-byte slot on x86-64. Every CP
\ writer keeps it one:
\ `cp!` sets a CP an earlier writer made, the boot starts it past the
\ breakpoint trampolines at DBASE+DICT-SIZE, `code-publish` and `code-place`
\ move it to the first slot at or past dst+len, x86-64 filling the gap with int3,
\ `does-record` pads the name it writes at CP to a slot with zeros,
\ and `namespace-record`, `alias-record` and `def-open` move it past a long
\ name to the next slot, x86-64 padding with zeros.
EPPRIM: NPUB code-publish PE-PTR-U8 PE-IN PE-N PE-IN PE-N PE-IN ECLOSE-PRIVATE
\ `code-place ( src dst len -- )` is `code-publish` without its instruction-cache
\ flush; `code-flush ( start end -- )` is that flush over [start, end).
EPPRIM: NPUB code-place PE-PTR-U8 PE-IN PE-N PE-IN PE-N PE-IN ECLOSE-PRIVATE
EPPRIM: LINKER code-flush PE-N PE-IN PE-N PE-IN ECLOSE-PRIVATE
EPPRIM: NPUB xref-retarget PE-N PE-IN PE-N PE-IN PE-N PE-IN ECLOSE-PRIVATE
EPPRIM: NPUB wide-mark ECLOSE-PRIVATE
EPPRIM: CHECK wide-mark ECLOSE-PRIVATE
\ The native defining-word runtime patch is package NDICT's.
EPPRIM: NDICT does-patch PE-N PE-IN PE-STR PE-IN ECLOSE-PRIVATE
\ `does-record ( entry len -- )` records the pending definition's `;does`
\ clause, writes its name at CP, zero-padded to a code slot, and sets CLAUSE-CELL.
EPPRIM: NPUB does-record PE-N PE-IN PE-N PE-IN ECLOSE-PRIVATE
EPRIM: write         PE-N PE-IN PE-STR PE-IN  PE-N PE-OUT EPRIM;
EPRIM: close         PE-N PE-IN EPRIM;
EPRIM: close-rc      PE-N PE-IN  PE-N PE-OUT EPRIM;   \ close returning host status (0 ok, <0 fail)
EPRIM: epoch-seconds PE-N PE-OUT EPRIM;
EPRIM: epoch-ns      PE-N PE-OUT EPRIM;
EPRIM: mono-ns       PE-N PE-OUT EPRIM;
\ Package PROFILER's thread and timer primitives read no region cell, so a signal
\ handler may run them.
EPPRIM: PROFILER thread-self PE-N PE-OUT ECLOSE-PRIVATE
EPPRIM: PROFILER thread-handle PE-N PE-OUT ECLOSE-PRIVATE
EPPRIM: PROFILER thread-signal PE-N PE-IN PE-N PE-IN ECLOSE-PRIVATE
EPPRIM: PROFILER thread-release PE-N PE-IN ECLOSE-PRIVATE
EPPRIM: PROFILER timer-aim PE-N PE-OUT ECLOSE-PRIVATE       \ a timer signalling this thread, or -errno
EPPRIM: PROFILER timer-set PE-N PE-IN PE-N PE-IN ECLOSE-PRIVATE   \ ns from now, 0 to stop; the timer's id
EPPRIM: PROFILER timer-drop PE-N PE-IN ECLOSE-PRIVATE
EPPRIM: PROFILER sample-signal ECLOSE-PRIVATE           \ SIGALRM enters the sampler's entry

EPRIM: rbase          PE-N PE-OUT EPRIM;
EPRIM: cp@            PE-N PE-OUT EPRIM;
EPPRIM: CHECKER-OVERLAY cp! PE-N PE-IN ECLOSE-PRIVATE
EPPRIM: CODE-RECLAIM cp! PE-N PE-IN ECLOSE-PRIVATE
EPRIM: dbase@         PE-N PE-OUT EPRIM;
EPRIM: check@         PE-N PE-OUT EPRIM;
\ The compiler's prospective trusted-tick order and the owner whose installed
\ query established it. Order 0 is checking first; 1 is trusted gate first.
EPRIM: tick-order@    PE-N PE-OUT PE-NULLABLE-U8 PE-OUT EPRIM;
EPPRIM: CHECK set-check PE-A PE-IN EFIXED-ABI ECLOSE-PRIVATE
EPPRIM: CHECK set-preflight PE-A PE-IN EFIXED-ABI ECLOSE-PRIVATE
EPRIM: ndict@         PE-N PE-OUT EPRIM;
EPPRIM: CHECKER-OVERLAY ndict! PE-N PE-IN ECLOSE-PRIVATE
EPPRIM: GENERATED-DECL-DICTIONARY ndict! PE-N PE-IN ECLOSE-PRIVATE
EPPRIM: INTERPRETER ndict! PE-N PE-IN ECLOSE-PRIVATE
EPPRIM: LINKER ndict! PE-N PE-IN ECLOSE-PRIVATE
EPPRIM: NPUB ndict-append PE-N PE-IN ECLOSE-PRIVATE
EPPRIM: CHECK def-occ-select PE-PTR-N PE-IN PE-N PE-OUT PE-N PE-OUT ECLOSE-PRIVATE
EPPRIM: DEF-OCC def-occ-select PE-PTR-N PE-IN PE-N PE-OUT PE-N PE-OUT ECLOSE-PRIVATE
EPPRIM: DEF-OCC def-occ-resolve PE-N PE-IN PE-N PE-IN PE-PTR-N PE-OUT ECLOSE-PRIVATE
\ What `package`, `export`, `:`, `create`, `does>`, `;`, `immediate`, `cast:`
\ and `defer` change is sealed state after the seal: CUR, WIDN, DEF-WL, TSIG,
\ TCSIG, PKG-*, the body text, COMP-LATCH-CELL and the records behind the
\ PROT window.
\ These entries are how an interpreter written in Habu writes it. A rejection exits
\ and never throws: 79 on a task's thread (the four dictionary entries), 84 for a
\ protected wid after the seal (`alias-record`, `def-open`) and 83 for every
\ other rejection. A caller checks first and prints the engine's own text. While a
\ checker overlay is open, `namespace-private`, `alias-record` and `def-open`
\ throw E-OVERLAY-OPEN instead.
\
\ The three record writers store a name of at least one byte: up to DNAME-INL
\ bytes inline, a longer one at CP rounded up to a code slot, 4 bytes on ARM64
\ and 16 on x86-64, as `:` stores one. Each rejects an empty name, a name the wid already holds,
\ NDICT at DICT-CAP, a name copy that would reach the code ceiling (REGION -
\ $4000 above DBASE, compared unsigned) and a pending definition, whose record
\ occupies slot NDICT.
\
\ namespace-record ( ^u8 n bool -- n ): publish a namespace record at NDICT and
\ answer its index: [0] a fresh wid, [8] a second fresh wid when the flag is
\ set and else 0, [40] WL:NAMESPACE. It rejects a colon at an edge of the
\ name and a second colon: a name with one is a part's path, `A:B`.
EPPRIM: CHECKER-OVERLAY namespace-record PE-STR PE-IN PE-F PE-IN  PE-N PE-OUT ECLOSE-PRIVATE
EPPRIM: INTERPRETER namespace-record PE-STR PE-IN PE-F PE-IN  PE-N PE-OUT ECLOSE-PRIVATE
\ namespace-private ( n -- ): give namespace record n, whose [8] is 0, a fresh
\ private wid. It rejects an index at or above NDICT, unsigned, a record that is
\ not a namespace record and one that already has a private wid.
EPPRIM: INTERPRETER namespace-private PE-N PE-IN ECLOSE-PRIVATE
\ alias-record ( ^u8 n n n -- ) name, source index, wid: a record for the source's code, as
\ `export` makes. It rejects a negative wid and a source at or above NDICT, unsigned.
EPPRIM: INTERPRETER alias-record PE-STR PE-IN PE-N PE-IN PE-N PE-IN ECLOSE-PRIVATE
\ package-scope! ( n n -- ) namespace index, parent wid: PKG-PUB and PKG-PRI
\ from the record's [0] and [8], PKG-REC the record's address and PKG-PARENT the
\ wid. A record whose name holds a colon is a part, which first moves the four
\ open cells into ENCLOSING; any other record clears ENCLOSING, and
\ `-1 0` clears all eight. It rejects any other index at or above NDICT,
\ unsigned, a record that is not a namespace record, one without a private wid, and
\ a part when no package or a part is open.
\ It has no task guard of its own: the package keywords reject one, and a throw
\ puts the scope back through this primitive.
EPPRIM: CHECKER-OVERLAY package-scope! PE-N PE-IN PE-N PE-IN ECLOSE-PRIVATE
EPPRIM: INTERPRETER package-scope! PE-N PE-IN PE-N PE-IN ECLOSE-PRIVATE
\ def-open ( ^u8 n n n -- ) name, wid, kind: write record NDICT unpublished,
\ [0] CP after the name, [8] 0, the kind in [16] and
\ the wid in [40]; PEND-CELL is that record; TSIG, TCSIG, DOESB, CLAUSE and
\ TRUSTED clear; COMP-LATCH-CELL takes the compiler latch; LASTC-CELL
\ waits for the body (def-close). It rejects a kind with a bit
\ outside DKIND:MASK, DNAME-CELL, DNAME-ALLOC, DNAME-BUFFER and DNAME-TARGET,
\ a negative wid, and CP at or past the code ceiling.
EPPRIM: INTERPRETER def-open PE-STR PE-IN PE-N PE-IN PE-N PE-IN ECLOSE-PRIVATE
\ body-capture ( ^u8 n -- ): append the bytes and one space to the body text
\ through the capture routine `:` uses, which grows the text block when they do
\ not fit and throws E-BODY-TEXT when it cannot. It rejects BODYLEN past the
\ text capacity and a BODYLEN + u + 1 that wraps, with BODYLEN and u both
\ unsigned.
EPPRIM: INTERPRETER body-capture PE-STR PE-IN ECLOSE-PRIVATE
\ literal ( n -- ): append n to the definition `define-word` opened, which the
\ checker reads as that number; it rejects when no definition is open.
EPRIM: literal PE-N PE-IN EPRIM;
\ compile, ( [ R -- S ] -- ): append a call of the word whose entry the
\ quotation is to the definition define-word opened; it rejects when none is
\ open.
EPRIM: compile, PE-QANY EPRIM;
\ ; ( -- ): end the definition define-word opened, as `;` ends a colon
\ definition; it rejects when none is open.
EPRIM: ; EIMMEDIATE EPRIM;
\ trust-sig! ( ^u8 n -- ): the pending definition's signature span into
\ TSIG-A and TSIG-U. It rejects when no definition is pending.
EPPRIM: INTERPRETER trust-sig! PE-STR PE-IN ECLOSE-PRIVATE
\ created-sig! ( ^u8 n -- ): the inside of the pending definition's `does>`
\ signature, the effect of the words it creates, into TCSIG-A and TCSIG-U: its
\ copy in the body text. It rejects when no definition is
\ pending.
EPPRIM: INTERPRETER created-sig! PE-STR PE-IN ECLOSE-PRIVATE
\ def-close ( -- ): end the pending definition the native compiler compiled:
\ the state def-open set clears:
\ COMP-LATCH-CELL, TSIG, TCSIG, DOESB, CLAUSE, TRUSTED and PEND-CELL. Before
\ PEND-CELL clears, LASTC-CELL takes the record for a nonzero kind other than
\ DKIND:CAST, the record `does-patch` reads. It rejects when
\ no definition is pending and when the pending one is not a native compiler's
\ (COMP-LATCH-CELL zero), as ndict-append does.
EPPRIM: INTERPRETER def-close ECLOSE-PRIVATE
\ def-abort ( -- ): close an abandoned definition's writable code region
\ and compile-only state after a caught source error. The
\ catch's handler, return and loop stacks remain live for the caller.
EPPRIM: INTERPRETER def-abort ECLOSE-PRIVATE
\ stack-clear ( -- ): the REPL's caught-line boundary discards the user's
\ arbitrary stack residue after a rejection. It leaves handler, return and loop
\ state intact so the catching interpreter can continue.
EPPRIM: INTERPRETER stack-clear ECLOSE-PRIVATE
\ imm-mark ( -- ): set DNAME-IMM on the newest record, as the engine's
\ `immediate` sets it. Like that keyword it checks
\ nothing and rejects nothing.
EPPRIM: INTERPRETER imm-mark ECLOSE-PRIVATE
\ Only CHECKER-OVERLAY types these six: elsewhere a checked call is E-UNDEFINED
\ and a TRUSTED: one binds at tier 0 only. Rejections exit 79 on a task, else 83.
\
\ replay-open ( -- ): save NDICT, CP, WIDN, CURRENT, the open package's cells,
\ the using band and a pending definition in the engine's REPLAY-SCOPE band;
\ inside the overlay no definition pends. It rejects an open overlay and a
\ pending definition while a task is live.
\ replay-record ( ^u8 n n -- ) name, wid: publish a codeless record whose
\ entry traps, exit 89. It rejects no overlay, a negative wid and what the
\ three record writers above reject.
\ record-wid! ( n n -- ) wid, index: retire a record (-2) or give it back its
\ wid. It rejects no overlay, an index at or above NDICT, unsigned, a live
\ package record and any negative wid but -2 and -3. A seeded primitive's record
\ retires as the live `undefine` retires it.
\ replay-private ( n bool -- ) namespace index, flag: give a record with no
\ private wid a fresh one (true), as `package` does for a record a qualified
\ definition made, or take back the one given (false). It rejects no overlay,
\ an index at or above NDICT, unsigned, and a record not a live package record; true
\ a record with a private wid, false one whose private wid is 0 or older than the
\ overlay.
\ replay-close ( -- ): zero the records from NDICT up to the highest count
\ reached, put the saved state back, a saved pending definition included, and
\ zero the band. The owner has already retired or dropped the ones below.
\ It rejects no overlay, a definition pending, a parked definition while a
\ task is live, NDICT below the saved count or above the highest count
\ replay-record and namespace-record reached, and CP or WIDN below the saved.
\ replay-widn! ( n -- ): put WIDN back to a mark the owner read inside the
\ overlay, once its rollback dropped what it made since. It rejects no overlay
\ and a mark below the saved WIDN or above WIDN, unsigned.
EPPRIM: CHECKER-OVERLAY replay-open ECLOSE-PRIVATE
EPPRIM: CHECKER-OVERLAY replay-close ECLOSE-PRIVATE
EPPRIM: CHECKER-OVERLAY replay-widn! PE-N PE-IN ECLOSE-PRIVATE
EPPRIM: CHECKER-OVERLAY replay-record PE-STR PE-IN PE-N PE-IN ECLOSE-PRIVATE
EPPRIM: CHECKER-OVERLAY record-wid! PE-N PE-IN PE-N PE-IN ECLOSE-PRIVATE
EPPRIM: CHECKER-OVERLAY replay-private PE-N PE-IN PE-F PE-IN ECLOSE-PRIVATE
EPRIM: DRAIN-PRETRUST EPRIM;
\ data-base is a BASE ADDRESS: the start of the running task's DATA region, not
\ the address of any declared element. Its pointee is TVK-DBASE, so `data-base
\ OFF + @` still answers a number, an xt or a role - what those cells hold - and
\ still subtracts, compares and byte-views like any pointer, while a nominal
\ identity or an address read through it is rejected at EVERY pointee depth: a
\ DATA cell is not the address of an address either.
\ A cell of the region that really holds an address
\ is reached with `ptr-field`, the declared door.
EPPRIM: BOOT data-base PE-PTR-A-DBASE PE-OUT ECLOSE-PRIVATE
\ page-bytes answers the bytes of the running process's page, which only a
\ primitive answers for the host while a cross-build runs.
EPPRIM: BOOT page-bytes PE-N PE-OUT ECLOSE-PRIVATE
\ map-align answers the bytes every map-anon answer of the running OS is a
\ multiple of.
EPPRIM: BOOT map-align PE-N PE-OUT ECLOSE-PRIVATE
\ NULL-PTR is the language's null: a pointer of any pointee, and the address OF
\ nothing. Its value is zero, so the body pushes zero and reads no memory.
\ TVK-NULL keeps every honest use: storing a null into a declared pointer cell,
\ comparing one, subtracting one, testing it with 0= - each binds the pointee
\ INSIDE a `^`, where the kind is permissive, and each means this one literal
\ address. What it rejects is a value read THROUGH it: `NULL-PTR + @` taken as
\ a nominal identity or as an address certified and forged one.
EPRIM: NULL-PTR       PE-PTR-A-NULL PE-OUT EPRIM;
\ The design seal's two writers: admit a
\ package's public wordlist by name, then seal the dictionary as it stands. Both
\ reject once sealed, so a sealed design cannot widen its own vocabulary.
EPRIM: policy-admit   PE-STR PE-IN EPRIM;
EPRIM: policy-seal    EPRIM;
EPRIM: wordlist       PE-N PE-OUT EPRIM;
EPRIM: get-current    PE-N PE-OUT EPRIM;
EPPRIM: CHECKER-RESOLVE bare-search-wl PE-STR PE-IN PE-N PE-IN  PE-N PE-OUT ECLOSE-PRIVATE
EPPRIM: CHECKER-RESOLVE xref-search-wl PE-STR PE-IN PE-N PE-IN  PE-NULLABLE-N PE-OUT ECLOSE-PRIVATE
EPPRIM: CHECKER-RESOLVE bare-scope-find PE-STR PE-IN
   PE-NULLABLE-N PE-OUT PE-NULLABLE-N PE-OUT PE-NULLABLE-N PE-OUT PE-N PE-OUT ECLOSE-PRIVATE
EPRIM: parse-name     PE-STR PE-OUT EPRIM;
\ record-facts! ( n n -- ) offset, index: stores where a record's facts text
\ lies.
EPPRIM: CHECK record-facts! PE-N PE-IN PE-N PE-IN ECLOSE-PRIVATE
\ sha256-blocks ( ^n ^u8 n -- n ) state cells, bytes, block count: how
\ many blocks the CPU's SHA-256 instructions compressed.
EPRIM: sha256-blocks PE-PTR-N PE-IN PE-STR PE-IN  PE-N PE-OUT EPRIM;
EPRIM: ffi-call       PE-PTR-A PE-IN PE-N PE-IN PE-N PE-IN  PE-N PE-OUT
   ETRUSTED-ONLY EPRIM;
EPPRIM: TASK task-entry PE-N PE-OUT ECLOSE-PRIVATE
\ The native routines that run a Windows pipe write and close on the thread
\ pool; only a Windows target calls them, so other seams answer 0.
EPPRIM: OS-FILE write-entry PE-N PE-OUT ECLOSE-PRIVATE
EPPRIM: OS-FILE close-entry PE-N PE-OUT ECLOSE-PRIVATE
EPRIM: dlopen-entry PE-N PE-OUT EPRIM;
EPRIM: dlsym-entry PE-N PE-OUT EPRIM;
\ callback-entry answers the shared raw C thunk a compiler-owned stub branches to.
EPPRIM: FFI callback-entry PE-N PE-OUT ECLOSE-PRIVATE

EPPRIM: FFI ffi-call-n PE-PTR-A PE-IN PE-N PE-IN PE-N PE-IN  PE-N PE-OUT ECLOSE-PRIVATE
\ ffi-call-k ( x1 .. xk fn -- n ): a C call of fn with k integer arguments
\ taken from the stack, x1 the first.
EPPRIM: FFI ffi-call-0 PE-N PE-IN  PE-N PE-OUT ECLOSE-PRIVATE
EPPRIM: FFI ffi-call-1 PE-N PE-IN PE-N PE-IN  PE-N PE-OUT ECLOSE-PRIVATE
EPPRIM: FFI ffi-call-2 PE-N PE-IN PE-N PE-IN PE-N PE-IN  PE-N PE-OUT ECLOSE-PRIVATE
EPPRIM: FFI ffi-call-3 PE-N PE-IN PE-N PE-IN PE-N PE-IN PE-N PE-IN  PE-N PE-OUT
                       ECLOSE-PRIVATE
EPPRIM: FFI ffi-call-4 PE-N PE-IN PE-N PE-IN PE-N PE-IN PE-N PE-IN PE-N PE-IN
                       PE-N PE-OUT ECLOSE-PRIVATE
EPPRIM: FFI ffi-call-5 PE-N PE-IN PE-N PE-IN PE-N PE-IN PE-N PE-IN PE-N PE-IN
                       PE-N PE-IN  PE-N PE-OUT ECLOSE-PRIVATE
EPPRIM: FFI ffi-call-6 PE-N PE-IN PE-N PE-IN PE-N PE-IN PE-N PE-IN PE-N PE-IN
                       PE-N PE-IN PE-N PE-IN  PE-N PE-OUT ECLOSE-PRIVATE
EPPRIM: FFI ffi-call-7 PE-N PE-IN PE-N PE-IN PE-N PE-IN PE-N PE-IN PE-N PE-IN
                       PE-N PE-IN PE-N PE-IN PE-N PE-IN  PE-N PE-OUT ECLOSE-PRIVATE
EPPRIM: FFI ffi-call-8 PE-N PE-IN PE-N PE-IN PE-N PE-IN PE-N PE-IN PE-N PE-IN
                       PE-N PE-IN PE-N PE-IN PE-N PE-IN PE-N PE-IN  PE-N PE-OUT ECLOSE-PRIVATE
EPPRIM: FFI ffi-call-abi PE-PTR-A PE-IN PE-PTR-B PE-IN PE-PTR-C PE-IN PE-N PE-IN PE-N PE-IN
                        PE-N PE-OUT ECLOSE-PRIVATE
EPPRIM: FFI ffi-call-abi-r PE-PTR-A PE-IN PE-PTR-B PE-IN PE-PTR-C PE-IN PE-N PE-IN PE-N PE-IN
                          PE-R PE-OUT ECLOSE-PRIVATE
EPPRIM: FFI ffi-call-struct PE-PTR-A PE-IN PE-PTR-B PE-IN PE-PTR-C PE-IN PE-N PE-IN PE-PTR-N PE-IN
                           PE-N PE-IN  PE-N PE-OUT PE-N PE-OUT ECLOSE-PRIVATE

EPRIM: f+      PE-R PE-IN PE-R PE-IN  PE-R PE-OUT EPRIM;
EPRIM: f-      PE-R PE-IN PE-R PE-IN  PE-R PE-OUT EPRIM;
EPRIM: f*      PE-R PE-IN PE-R PE-IN  PE-R PE-OUT EPRIM;
EPRIM: f/      PE-R PE-IN PE-R PE-IN  PE-R PE-OUT EPRIM;
EPRIM: fnegate PE-R PE-IN  PE-R PE-OUT EPRIM;
EPRIM: fabs    PE-R PE-IN  PE-R PE-OUT EPRIM;
EPRIM: fsqrt   PE-R PE-IN  PE-R PE-OUT EPRIM;
\ x y z -- x*y + z, rounded once to nearest even.
EPRIM: fma     PE-R PE-IN PE-R PE-IN PE-R PE-IN  PE-R PE-OUT EPRIM;
EPRIM: f<      PE-R PE-IN PE-R PE-IN  PE-F PE-OUT EPRIM;
EPRIM: f>      PE-R PE-IN PE-R PE-IN  PE-F PE-OUT EPRIM;
EPRIM: f=      PE-R PE-IN PE-R PE-IN  PE-F PE-OUT EPRIM;
EPRIM: f<=     PE-R PE-IN PE-R PE-IN  PE-F PE-OUT EPRIM;
EPRIM: f>=     PE-R PE-IN PE-R PE-IN  PE-F PE-OUT EPRIM;
EPRIM: f0<     PE-R PE-IN  PE-F PE-OUT EPRIM;
EPRIM: f0=     PE-R PE-IN  PE-F PE-OUT EPRIM;
EPRIM: s>f     PE-N PE-IN  PE-R PE-OUT EPRIM;
EPRIM: f>s     PE-R PE-IN  PE-N PE-OUT EPRIM;
\ F32's own: the f32 whose bits are a cell's low 32 to the double of equal
\ value, and a double rounded to nearest even to an f32's bits, the upper 32
\ zero.
EPPRIM: F32 widen PE-N PE-IN PE-R PE-OUT ECLOSE-PRIVATE
EPPRIM: F32 narrow PE-R PE-IN PE-N PE-OUT ECLOSE-PRIVATE
EPRIM: f.      PE-R PE-IN EPRIM;
EPRIM: emit   PE-N PE-IN EPRIM;
EPRIM: cr     EPRIM;
EPRIM: space  EPRIM;
EPRIM: u.     PE-N PE-IN EPRIM;

EPRIM: create   EPRIM;
EPRIM: getpid   PE-N PE-OUT EPRIM;
EPRIM: proc-watch-open PE-N PE-IN PE-N PE-OUT EPRIM;   \ ( pid -- fd|-errno ) process-lifetime watch
EPRIM: kill-errno PE-N PE-IN PE-N PE-IN  PE-N PE-OUT EPRIM;   \ ( pid sig -- 0|-errno ) signal with errno detail
EPRIM: execve   PE-PTR-U8 PE-IN PE-PTR-A PE-IN PE-PTR-A PE-IN  PE-N PE-OUT EPRIM;   \ ( pathz argv envp -- -errno ) child-side exec; only returns on failure
\ On Linux at the process's mapping limit (vm.max_map_count), a munmap or a
\ shrinking mremap that would split a mapping answers 0 with the pages given
\ back and their addresses still mapped; anonymous pages there read zero.
EPRIM: munmap   PE-PTR-A PE-IN PE-N PE-IN  PE-N PE-OUT EPRIM;   \ ( addr len -- 0|-1 ) release a mapping
EPRIM: mremap   PE-PTR-A PE-IN PE-N PE-IN PE-N PE-IN  PE-PTR-A PE-OUT PE-N PE-OUT EPRIM;   \ ( addr old new -- addr' 0|addr -1 ) resize a mapping
\ ( entry query -- n ): the value's byte offset in the NAME=value entry when
\ the entry begins with the query followed by `=`, else -1. On Windows the
\ comparison ignores case, by Windows' ordinal rule.
EPRIM: env-match PE-PTR-U8 PE-IN PE-STR PE-IN  PE-N PE-OUT EPRIM;

\ execute-floor ( xt -- flag ): execute the xt, then answer whether it left the
\ data stack below its base. When it did, the stack is reset to the base before
\ the true flag is pushed, so no cell is written to the stack's low guard page.
\ `depth` and `catch` both push, so this is the one word an interpreter loop
\ written in Habu can use to observe a token that underflowed. The entry states
\ no effect for the xt, so the xt travels as a number: outside package
\ INTERPRETER, that loop, a checked caller is rejected.
EPPRIM: INTERPRETER execute-floor PE-N PE-IN  PE-F PE-OUT ECLOSE-PRIVATE

\ Primitives whose effect the checker elaborates.
\ These have engine bodies and deliberately no effect: their effect depends on the
\ call site. An entry here
\ states that, so the completeness gate accepts the body without an effect.
ELAB: execute
ELAB: catch
ELAB: evaluate
ELAB: 2>r
ELAB: 2r>
ELAB: 2r@

ENTRIES-INDEX

;package
