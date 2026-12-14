\ link.f - WLINK (src/arch/wasm/link.f) on the host engine: function
\ bodies, a data image and table slots become one Wasm module. Byte fixtures
\ pin the module shape and ABI, the run wrapper's task DATA header stores
\ included; the device gate validates and runs linked modules. Call and address
\ fields are the padded LEB WLINK writes, where a text assembler writes the
\ shortest.

require src/lib/test/assert.f
require src/lib/error.f
require src/lib/string.f
require src/lib/span.f
require src/core/sha256.f
require src/arch/wasm/leb.f
require src/arch/wasm/profile.f
require src/arch/wasm/link.f
require test/wasm/w03.f
require src/compiler/native/emission.f

package WASM-LINK-TEST
private
using WASM-W03

\ ---- the module under test -----------------------------------------------------
1 constant S-TYPE
3 constant S-FUNCTION
4 constant S-TABLE
5 constant S-MEMORY
7 constant S-EXPORT
9 constant S-ELEMENT
10 constant S-CODE
11 constant S-DATA
12 constant ID-MOST

PTR-VARIABLE MOD-A
variable MOD-U
ID-MOST 1+ TYPED-BUFFER SEC-AT n      \ each section's content, where it starts
ID-MOST 1+ TYPED-BUFFER SEC-LEN n
variable IDS                          \ the section ids in order, a hex digit each
variable POS                          \ where the walk reads next
variable WALKED                       \ where the walk of the sections ended

: MBUF ( -- ^u8 )  MOD-A @ ;

: B@ ( n -- n )  MBUF + c@ ;

: BYTE> ( -- n )
   POS @ B@  1 POS +! ;

: U32> ( -- n )
   MBUF POS @ +  MOD-U @ POS @ - >str WLEB:U32@  POS +! ;

: SECTION> ( -- )
   BYTE> U32> {: id:n len:n :}
   IDS @ 4 lshift id or IDS !
   POS @ id SEC-AT !  len id SEC-LEN !
   len POS +! ;

\ The module run calling function e, its sections walked from past the magic
\ and version.
: LINKED ( n -- )
   WLINK:LINK dup STR:LEN MOD-U ! STR:DATA MOD-A !
   0 IDS !  8 POS !
   begin POS @ MOD-U @ < while SECTION> repeat
   POS @ WALKED ! ;

: FROM ( n -- )  SEC-AT @ POS ! ;

\ Section id's count and whether its entries, each passed by xt, end at its end.
: ENTRIES ( n [ -- ] -- n bool )
   {: id:n xt :}
   id FROM  U32> {: cnt:n :}
   cnt 0 ?do  xt execute  loop
   cnt  POS @  id SEC-AT @ id SEC-LEN @ +  = ;

\ Code entry k's body: where it starts in the module and its size.
: BODY@ ( n -- n n )
   {: k:n :}
   S-CODE FROM  U32> drop
   k 0 ?do  U32> POS +!  loop
   U32> {: u:n :}
   POS @ u ;

: TYPE-OF ( n -- n )
   {: k:n :}
   S-FUNCTION FROM  U32> drop
   k 0 ?do  U32> drop  loop
   U32> ;

\ ---- bytes in hex ----------------------------------------------------------------
$800 constant HEX-CAP
HEX-CAP BUFFER: GOT-BUF
HEX-CAP BUFFER: WANT-BUF
TYPED-VARIABLE WANT-U len

: HEX$ ( n n -- str )
   {: at:n len:n :}
   len 0 ?do  at i + B@  GOT-BUF i 2 * +  BYTE>HEX  loop
   GOT-BUF len 2 * >str ;

: SECTION$ ( n -- str )
   {: id:n :}
   id SEC-AT @ id SEC-LEN @ HEX$ ;

: WANT-RESET ( -- )
   WANT-U BUF-RESET ;

: W+ ( str -- )
   WANT-BUF HEX-CAP WANT-U BUF-APPEND ;

: WANT$ ( -- str )
   WANT-BUF WANT-U @ LEN>N >str ;

\ The text as WLINK's data image.
: IMAGE! ( str -- )
   {: s:str :}
   s STR:LEN WLINK:DATA-SIZE!  s 0 WLINK:DATA-BYTES! ;

\ ---- rejections ----------------------------------------------------------------------
: LINK0 ( -- )  0 WLINK:LINK drop ;

0 constant ADDR-NONE                 \ the address kind of a field holding no address

$7FFFFFFFFFFFFFFF constant MAX-N

\ ---- bodies ----------------------------------------------------------------------
\ RET-BODY and CALL-BODY build a body in WASM-W03's buffer, test/wasm/w03.f.
: PAD10, ( n -- )   ROOM WLEB:S64-PAD! BODY-U +! ;

\ i64.const v dropped, then status 0. The field is at 2.
: ADDR-BODY ( n -- )
   {: v:n :}
   0 BODY-U !
   0 B,  $42 B, v PAD10,  $1A B,  $41 B, 0 B,  $0B B, ;

\ The body built, as a function of in and out lanes, a frame variant and an
\ origin.
: ADD ( n n n WLINK:origin -- n )
   {: in:n out:n var:n o:WLINK:origin :}
   BODY$ in out var o WLINK:FUNCTION+ ;

: KERNEL ( n -- n )
   0 RET-BODY  0 0 0 WLINK-ORIGIN:KERNEL ADD ;

\ ---- whole modules ---------------------------------------------------------------
\ Functions are numbered kernel, captured, adapter, each in the order added,
\ then the wrappers; types are deduplicated in first-use order, so a function in
\ the aligned frame shares the type of one of no lanes and only the latter can
\ be the entry. A call field holds its callee's index; an address field or data
\ cell holds WPROF's DATA base plus a target in the image (its end included),
\ or a table slot. The table lists the slots' functions from slot 1; slot 0
\ holds none. The data section holds one segment per run of the image's
\ non-zero bytes, at the DATA base plus the run's offset. Memory's minimum is
\ the pages the DATA region or the image ends in, whichever is later, its
\ maximum memory32's 65536, which map-anon grows toward.

\ The process's first link, so its image buffers have never held a byte.
: MIN-TEST ( -- )
   WLINK:RESET
   0 KERNEL drop
   BODY-BUF 0 >str IMAGE!
   0 LINKED
   s" one function, no image: memory and eight wrappers with task header stores" T-LABEL
   WANT-RESET
   s" 0061736d01000000010e0360017f017f6000017f6000017e030a090001020101010201010506010132808004076109066d65" W+
   s" 6d6f727902000372756e00010a7468726f772d636f64650002086f75742d626173650003076f75742d6c656e00040a666175" W+
   s" 6c742d6b696e6400050a6661756c742d616464720006086572722d626173650007076572722d6c656e00080ae10109040041" W+
   s" 000b93010041d0a3144280a00837030041e8af154280800437030041e8aa144280800437030041c8a01442808004370300418080" W+
   s" 0441808004360200418080044180800436020841808004410036021041808004410036025041808004280248450440418080" W+
   s" 044180a0043602404180800441808003360248418080044180a00736025841808004418080013602600b4180800410000b09" W+
   s" 00418080042903180b0900418080042802400b0900418080042802100b0900418080042802200b0900418080042903280b09" W+
   s" 00418080042802580b0900418080042802500b0b0100" W+
   0 MOD-U @ HEX$ WANT$ T$= ;

\ Handles 0..4 are an adapter, a kernel, a captured, a kernel and a captured
\ function, of 0, 1, 3, 2 and 4 lanes in; each answers status 10 + its handle.
: ORDER-TEST ( -- )
   WLINK:RESET
   10 0 RET-BODY  0 0 0 WLINK-ORIGIN:ADAPTER ADD drop
   11 0 RET-BODY  1 0 0 WLINK-ORIGIN:KERNEL ADD drop
   12 0 RET-BODY  3 0 0 WLINK-ORIGIN:CAPTURED ADD drop
   13 0 RET-BODY  2 0 0 WLINK-ORIGIN:KERNEL ADD drop
   14 0 RET-BODY  4 0 0 WLINK-ORIGIN:CAPTURED ADD drop
   0 LINKED
   s" kernel, captured, adapter, each as added, then the wrappers; (i32) -> (i32), then types as first used" T-LABEL
   WANT-RESET
   s" 0061736d01000000012c0760017f017f60027f7e017f60037f7e7e017f60047f7e7e7e017f60057f7e7e7e7e017f6000017f" W+
   s" 6000017e030e0d010203040005060505050605050506010132808004076109066d656d6f727902000372756e00050a746872" W+
   s" 6f772d636f64650006086f75742d626173650007076f75742d6c656e00080a6661756c742d6b696e6400090a6661756c742d" W+
   s" 61646472000a086572722d62617365000b076572722d6c656e000c0af5010d0400410b0b0400410d0b0400410c0b0400410e" W+
   s" 0b0400410a0b93010041d0a3144280a00837030041e8af154280800437030041e8aa144280800437030041c8a01442808004" W+
   s" 3703004180800441808004360200418080044180800436020841808004410036021041808004410036025041808004280248" W+
   s" 450440418080044180a0043602404180800441808003360248418080044180a00736025841808004418080013602600b4180" W+
   s" 800410040b0900418080042903180b0900418080042802400b0900418080042802100b0900418080042802200b0900418080" W+
   s" 042903280b0900418080042802580b0900418080042802500b0b0100" W+
   0 MOD-U @ HEX$ WANT$ T$= ;

\ Kernels 0..4: no lanes; 17 in, in the aligned frame; one in, twice; one out.
: TYPES-TEST ( -- )
   WLINK:RESET
   1 0 RET-BODY  0 0 0 WLINK-ORIGIN:KERNEL ADD drop
   2 0 RET-BODY  17 0 1 WLINK-ORIGIN:KERNEL ADD drop
   3 0 RET-BODY  1 0 0 WLINK-ORIGIN:KERNEL ADD drop
   4 0 RET-BODY  1 0 0 WLINK-ORIGIN:KERNEL ADD drop
   5 1 RET-BODY  0 1 0 WLINK-ORIGIN:KERNEL ADD drop
   0 LINKED
   s" types deduplicated by structure: the aligned frame shares the type of no lanes" T-LABEL
   WANT-RESET
   s" 0061736d01000000011a0560017f017f60027f7e017f60017f027f7e6000017f6000017e030e0d0000010102030403030304" W+
   s" 03030506010132808004076109066d656d6f727902000372756e00050a7468726f772d636f64650006086f75742d62617365" W+
   s" 0007076f75742d6c656e00080a6661756c742d6b696e6400090a6661756c742d61646472000a086572722d62617365000b07" W+
   s" 6572722d6c656e000c0af7010d040041010b040041020b040041030b040041040b0600410542000b93010041d0a3144280a0" W+
   s" 0837030041e8af154280800437030041e8aa144280800437030041c8a01442808004370300418080044180800436020041808004" W+
   s" 4180800436020841808004410036021041808004410036025041808004280248450440418080044180a00436024041808004" W+
   s" 41808003360248418080044180a00736025841808004418080013602600b4180800410000b0900418080042903180b090041" W+
   s" 8080042802400b0900418080042802100b0900418080042802200b0900418080042903280b0900418080042802580b090041" W+
   s" 8080042802500b0b0100" W+
   0 MOD-U @ HEX$ WANT$ T$=
   s" an entry in the aligned frame is rejected though its type is the entry's" T-LABEL
   [: 1 WLINK:LINK drop ;] E-WLINK-ARITY TTHROWSQ
   s" an entry taking a lane is rejected" T-LABEL
   [: 2 WLINK:LINK drop ;] E-WLINK-ARITY TTHROWSQ
   s" an entry answering a lane is rejected" T-LABEL
   [: 4 WLINK:LINK drop ;] E-WLINK-ARITY TTHROWSQ ;

: ADD0 ( n n n -- )
   WLINK-ORIGIN:KERNEL ADD drop ;

\ ---- sites ----------------------------------------------------------------------
\ Two calls, the first one's status dropped: fields at 4 and 13.
: TWO-CALLS ( -- )
   0 BODY-U !
   0 B,  $20 B, 0 B,  $10 B, 0 PAD5,  $1A B,  $20 B, 0 B,  $10 B, 0 PAD5,  $0B B, ;

\ Handle 0, captured, calls kernel 3 and adapter 4.
: CALLS-TEST ( -- )
   WLINK:RESET
   TWO-CALLS  0 0 0 WLINK-ORIGIN:CAPTURED ADD drop
   1 KERNEL drop  2 KERNEL drop  3 KERNEL drop
   4 0 RET-BODY  0 0 0 WLINK-ORIGIN:ADAPTER ADD drop
   0 4 3 WLINK:CALL+
   0 13 4 WLINK:CALL+
   4 LINKED
   s" each call field holds its callee's index, padded: kernel 3 is 2, the adapter 4" T-LABEL
   3 BODY@ HEX$ s" 0020001082808080001a20001084808080000b" T$= ;

24 constant IMAGE-LEN
IMAGE-LEN BUFFER: IMAGE-BUF            \ byte i holds i

: IMAGE-FILL ( -- )
   IMAGE-LEN 0 do  i >U8 IMAGE-BUF i + c!  loop ;

\ Kernels 0 and 1 hold a data and a code address, 2 and 3 are slots 2 and 1,
\ and slot 0 holds none; the image's cells at 0 and at its last eight bytes
\ hold the same kinds.
: TABLE-TEST ( -- )
   WLINK:RESET
   IMAGE-FILL
   IMAGE-BUF IMAGE-LEN >str IMAGE!
   0 ADDR-BODY  0 0 0 ADD0
   0 ADDR-BODY  0 0 0 ADD0
   2 KERNEL drop  3 KERNEL drop
   s" table slots number from 1 in the order added" T-LABEL
   3 WLINK:TABLE+ 1 T=
   2 WLINK:TABLE+ 2 T=
   0 2 NEMIT:ADDR-DATA IMAGE-LEN WLINK:ADDRESS+
   1 2 NEMIT:ADDR-CODE 2 WLINK:ADDRESS+
   0 NEMIT:ADDR-DATA 8 WLINK:DATA-CELL+
   IMAGE-LEN 8 - NEMIT:ADDR-CODE 1 WLINK:DATA-CELL+
   2 LINKED
   s" type, function, table, memory, export, element, code, data, ending at the module's end" T-LABEL
   IDS @ $134579AB T=
   WALKED @ MOD-U @ T=
   s" the table holds three slots and the element segment, from slot 1, functions 3 and 2" T-LABEL
   S-TABLE SECTION$ s" 0170010303" T$=
   S-ELEMENT SECTION$ s" 010041010b020302" T$=
   s" a data address is the DATA base plus its target, the image's length included" T-LABEL
   MBUF MOD-U @ >str  0 BODY@ drop 2 +  WLEB:S64-PAD@  WPROF:DATA-VA IMAGE-LEN + T=
   s" a code address is its slot" T-LABEL
   MBUF MOD-U @ >str  1 BODY@ drop 2 +  WLEB:S64-PAD@  2 T=
   s" data cells hold the same, low byte first; the image's trailing zeros are in no segment" T-LABEL
   S-DATA SECTION$ s" 01004180a0140b11081005000000000008090a0b0c0d0e0f01" T$= ;

\ Zero images of up to 3 MB: a DYNAMIC-BUFFER's storage starts zeroed and
\ lies outside the dictionary, where a BUFFER: would hold them.
DYNAMIC-BUFFER BIG u8

: ZEROS ( n -- ^u8 )
   BIG-RESERVE  0 BIG ;

\ The DATA region ends at $311000, in page 50; page 53 ends at $350000.
$350000 constant PAGE-53-END

: PAGES-TEST ( -- )
   WLINK:RESET
   0 KERNEL drop
   64 ZEROS 64 >str IMAGE!
   0 LINKED
   s" an image inside the DATA region: memory's minimum the region's 50 pages, its maximum 65536" T-LABEL
   S-MEMORY SECTION$ s" 010132808004" T$=
   s" an image of zeros writes no segment" T-LABEL
   S-DATA SECTION$ s" 00" T$=
   PAGE-53-END WPROF:DATA-VA - {: u:n :}
   u 1+ ZEROS u >str IMAGE!
   0 LINKED
   s" an image ending at page 53's end: a minimum of 53 pages" T-LABEL
   S-MEMORY SECTION$ s" 010135808004" T$=
   0 BIG u 1+ >str IMAGE!
   0 LINKED
   s" one byte more: a minimum of 54 pages" T-LABEL
   S-MEMORY SECTION$ s" 010136808004" T$= ;


\ ---- runs ---------------------------------------------------------------------------
32 BUFFER: GAP-BUF

\ An image of u bytes, 1 at offset 0 and 2 at its last byte, linked.
: GAP-LINKED ( n -- )
   {: u:n :}
   WLINK:RESET
   0 KERNEL drop
   32 0 do  0 GAP-BUF i + c!  loop
   1 GAP-BUF c!  2 GAP-BUF u 1- + c!
   GAP-BUF u >str IMAGE!
   0 LINKED ;

: RUNS-TEST ( -- )
   17 GAP-LINKED
   s" a gap of 15 zero bytes stays in one segment" T-LABEL
   S-DATA SECTION$ s" 01004180a0140b110100000000000000000000000000000002" T$=
   18 GAP-LINKED
   s" a gap of 16 zero bytes makes two segments" T-LABEL
   S-DATA SECTION$ s" 02004180a0140b0101004191a0140b0102" T$=
   WLINK:RESET
   0 KERNEL drop
   16 ZEROS 16 >str IMAGE!
   8 NEMIT:ADDR-DATA 0 WLINK:DATA-CELL+
   0 LINKED
   s" a cell in zero image bytes lands in a run once its address is stored" T-LABEL
   S-DATA SECTION$ s" 01004189a0140b021005" T$= ;

\ ---- W03 --------------------------------------------------------------------------
\ WASM-W03:BUILD's module, test/wasm/w03.f.

\ Function k's body in the module is as added, its field holding k + 1.
: CHAIN-OK? ( n -- bool )
   {: k:n :}
   k k 1+ CHAIN-BODY
   k BODY@ {: at:n u:n :}
   MBUF at + u >str  BODY$  STR:= ;

\ Run's body, calling the entry at index 135.
: RUN-135 ( -- )
   WANT-RESET
   s" 0041d0a3144280a00837030041e8af154280800437030041e8aa144280800437030041c8a0144280800437030041808004418080" W+
   s" 04360200418080044180800436020841808004410036021041808004410036025041808004280248450440418080044180a0" W+
   s" 043602404180800441808003360248418080044180a00736025841808004418080013602600b418080041087010b" W+ ;

: W03-TEST ( -- )
   BUILD
   CHAIN LINKED
   s" W03: the sections walk out to the module's end" T-LABEL
   IDS @ $1357AB T=
   WALKED @ MOD-U @ T=
   s" W03: 137 types walk out to the type section's end" T-LABEL
   S-TYPE [: 1 POS +!  U32> POS +!  U32> POS +! ;] ENTRIES TTRUE 137 T=
   s" W03: 144 type indices walk out to the function section's end" T-LABEL
   S-FUNCTION [: U32> drop ;] ENTRIES TTRUE 144 T=
   s" W03: 144 bodies walk out to the code section's end" T-LABEL
   S-CODE [: U32> POS +! ;] ENTRIES TTRUE 144 T=
   s" W03: types past 127: the chain's last 134, the entry 0, run 135, throw-code 136" T-LABEL
   134 TYPE-OF 134 T=
   135 TYPE-OF 0 T=
   136 TYPE-OF 135 T=
   137 TYPE-OF 136 T=
   s" W03: every body is as added, its call field the next function's index" T-LABEL
   0  CHAIN 0 do  i CHAIN-OK? 0= if 1+ then  loop  0 T=
   s" W03: the entry calls function 0, run calls the entry, 135, in two bytes" T-LABEL
   CHAIN BODY@ HEX$ s" 0020001080808080000b" T$=
   RUN-135  CHAIN 1+ BODY@ HEX$ WANT$ T$=
   s" W03: the wrappers are exported at 136 to 143" T-LABEL
   WANT-RESET
   s" 09066d656d6f727902000372756e0088010a7468726f772d636f6465008901086f75742d62617365008a01076f75742d6c65" W+
   s" 6e008b010a6661756c742d6b696e64008c010a6661756c742d61646472008d01086572722d62617365008e01076572722d6c" W+
   s" 656e008f01" W+
   S-EXPORT SECTION$ WANT$ T$= ;

\ ---- rejections ----------------------------------------------------------------------
\ Kernel 0 returns, 1's 10-byte body has a call site at 3 that names no callee
\ and 2 holds the image's end at 2; slot 1 is function 0 and the image's cell at
\ 8 its descriptor.
: BASE-UNCALLED ( -- )
   WLINK:RESET
   IMAGE-FILL
   IMAGE-BUF 16 >str IMAGE!
   0 KERNEL drop
   0 0 0 0 CALL-BODY  0 0 0 ADD0
   0 ADDR-BODY  0 0 0 ADD0
   2 2 NEMIT:ADDR-DATA 16 WLINK:ADDRESS+
   0 WLINK:TABLE+ drop
   8 NEMIT:ADDR-CODE 1 WLINK:DATA-CELL+ ;

\ Function 1 calls 0 at 4 and it links: each rejection is one entry added to it.
: BASE ( -- )
   BASE-UNCALLED  1 4 0 WLINK:CALL+  0 LINKED ;

: ENTRY-TESTS ( -- )
   s" an entry past the functions is rejected" T-LABEL
   BASE  [: 3 WLINK:LINK drop ;] E-WLINK-UNRESOLVED TTHROWSQ
   s" an entry below zero is rejected" T-LABEL
   BASE  [: -1 WLINK:LINK drop ;] E-WLINK-UNRESOLVED TTHROWSQ ;

: RESERVE-TESTS ( -- )
   s" a reserve callee past the functions is rejected" T-LABEL
   BASE  3 WLINK:RESERVE!  [: LINK0 ;] E-WLINK-UNRESOLVED TTHROWSQ
   s" a reserve callee outside the aligned frame is rejected" T-LABEL
   BASE  0 WLINK:RESERVE!  [: LINK0 ;] E-WLINK-ARITY TTHROWSQ ;

: CALL-TESTS ( -- )
   s" a call of no function is rejected" T-LABEL
   BASE  1 4 3 WLINK:CALL+  [: LINK0 ;] E-WLINK-UNRESOLVED TTHROWSQ
   s" a call site in no function is rejected" T-LABEL
   BASE  3 4 0 WLINK:CALL+  [: LINK0 ;] E-WLINK-UNRESOLVED TTHROWSQ
   s" a call field that is not padded is rejected" T-LABEL
   BASE  0 BODY-U !  0 B, $20 B, 0 B, $10 B, 0 B, $0B B,  0 0 0 ADD0
   3 4 0 WLINK:CALL+  [: LINK0 ;] WLEB:E-UNPADDED TTHROWSQ
   s" a call field past its function's body is rejected" T-LABEL
   BASE  1 11 0 WLINK:CALL+  [: LINK0 ;] E-SPAN-RANGE TTHROWSQ ;

: NO-CALL-TESTS ( -- )
   s" a call site written as no call drops the context and answers status 0" T-LABEL
   BASE-UNCALLED  1 3 WLINK:NO-CALL!  0 LINKED
   1 BODY@ drop 3 + 6 HEX$ s" 1a4100010101" T$=
   s" a call site in no function is rejected" T-LABEL
   BASE-UNCALLED  [: 3 3 WLINK:NO-CALL! ;] E-WLINK-UNRESOLVED TTHROWSQ
   s" a call site past its function's body is rejected" T-LABEL
   BASE-UNCALLED  [: 1 5 WLINK:NO-CALL! ;] E-SPAN-RANGE TTHROWSQ ;

: ADDRESS-TESTS ( -- )
   s" an address site in no function is rejected" T-LABEL
   BASE  3 2 NEMIT:ADDR-DATA 0 WLINK:ADDRESS+  [: LINK0 ;] E-WLINK-UNRESOLVED TTHROWSQ
   s" a data address past the image's end is rejected" T-LABEL
   BASE  2 2 NEMIT:ADDR-DATA 17 WLINK:ADDRESS+  [: LINK0 ;] E-WLINK-UNRESOLVED TTHROWSQ
   s" a data address below the image is rejected" T-LABEL
   BASE  2 2 NEMIT:ADDR-DATA -1 WLINK:ADDRESS+  [: LINK0 ;] E-WLINK-UNRESOLVED TTHROWSQ
   s" a code address past the table is rejected" T-LABEL
   BASE  2 2 NEMIT:ADDR-CODE 2 WLINK:ADDRESS+  [: LINK0 ;] E-WLINK-UNRESOLVED TTHROWSQ
   s" a code address of slot 0, which holds no function, is rejected" T-LABEL
   BASE  2 2 NEMIT:ADDR-CODE 0 WLINK:ADDRESS+  [: LINK0 ;] E-WLINK-UNRESOLVED TTHROWSQ
   s" an address of kind none names nothing and is rejected" T-LABEL
   BASE  2 2 ADDR-NONE 0 WLINK:ADDRESS+  [: LINK0 ;] E-WLINK-UNRESOLVED TTHROWSQ
   s" an address of a kind past code is rejected" T-LABEL
   BASE  2 2 NEMIT:ADDR-CODE 1+ 0 WLINK:ADDRESS+  [: LINK0 ;] E-WLINK-KIND TTHROWSQ
   s" an address of a kind below none is rejected" T-LABEL
   BASE  2 2 ADDR-NONE 1- 0 WLINK:ADDRESS+  [: LINK0 ;] E-WLINK-KIND TTHROWSQ
   s" an address field that is not padded is rejected" T-LABEL
   BASE  0 BODY-U !  0 B, $42 B, 0 B, $1A B, $41 B, 0 B, $0B B,  0 0 0 ADD0
   3 2 NEMIT:ADDR-DATA 0 WLINK:ADDRESS+  [: LINK0 ;] WLEB:E-UNPADDED TTHROWSQ ;

: SLOT-TESTS ( -- )
   s" a table slot of no function is rejected" T-LABEL
   BASE  3 WLINK:TABLE+ drop  [: LINK0 ;] E-WLINK-UNRESOLVED TTHROWSQ
   s" a cell past the image's end is rejected" T-LABEL
   BASE  9 NEMIT:ADDR-DATA 0 WLINK:DATA-CELL+  [: LINK0 ;] E-SPAN-RANGE TTHROWSQ
   s" a cell below the image is rejected" T-LABEL
   BASE  -1 NEMIT:ADDR-DATA 0 WLINK:DATA-CELL+  [: LINK0 ;] E-SPAN-RANGE TTHROWSQ
   s" a cell at MAX-N, whose end would wrap, is rejected" T-LABEL
   BASE  MAX-N NEMIT:ADDR-DATA 0 WLINK:DATA-CELL+  [: LINK0 ;] E-SPAN-RANGE TTHROWSQ
   s" a cell addressing past the image's end is rejected" T-LABEL
   BASE  0 NEMIT:ADDR-DATA 17 WLINK:DATA-CELL+  [: LINK0 ;] E-WLINK-UNRESOLVED TTHROWSQ
   s" an image of a negative length is rejected" T-LABEL
   [: -1 WLINK:DATA-SIZE! ;] E-SPAN-LENGTH TTHROWSQ ;

\ ---- memory ---------------------------------------------------------------------
$100000000 constant MEMORY32-BYTES     \ 65536 pages of 64 KiB

\ DATA-SIZE! rejects on the length alone, before it reserves a byte.
: MEMORY-TEST ( -- )
   s" an image ending one byte past memory32's 4 GiB is rejected" T-LABEL
   [: MEMORY32-BYTES WPROF:DATA-VA - 1+ WLINK:DATA-SIZE! ;] E-WLINK-MEMORY TTHROWSQ
   s" an image of MAX-N bytes, whose end would wrap, is rejected" T-LABEL
   [: MAX-N WLINK:DATA-SIZE! ;] E-WLINK-MEMORY TTHROWSQ ;

: DICTIONARY-TEST ( -- )
   s" the record image must be aligned, whole and in bounds" T-LABEL
   BASE 64 WLINK:DATA-SIZE!
   [: 1 48 WLINK:ENGINE-DICTIONARY! ;] E-SPAN-RANGE TTHROWSQ
   [: 0 47 WLINK:ENGINE-DICTIONARY! ;] E-SPAN-RANGE TTHROWSQ
   [: 24 48 WLINK:ENGINE-DICTIONARY! ;] E-SPAN-RANGE TTHROWSQ
   s" the engine entry initializes dictionary and callable-slot metadata" T-LABEL
   0 LINKED
   3 BODY@ nip {: app-bytes:n :}
   8 48 WLINK:ENGINE-DICTIONARY!
   0 LINKED
   3 BODY@ nip app-bytes > TTRUE ;

public

: RUN ( -- )
   T-RESET
   MIN-TEST
   ORDER-TEST
   TYPES-TEST
   CALLS-TEST
   TABLE-TEST
   PAGES-TEST
   RUNS-TEST
   W03-TEST
   ENTRY-TESTS
   RESERVE-TESTS
   CALL-TESTS
   NO-CALL-TESTS
   ADDRESS-TESTS
   SLOT-TESTS
   MEMORY-TEST
   DICTIONARY-TEST
   T-REPORT ;

;package

WASM-LINK-TEST:RUN
