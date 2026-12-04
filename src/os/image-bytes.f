\ image-bytes.f - shared executable image byte cursor and patch helpers, and
\ the checked reads of an untrusted image.
\ It names no machine's code package, so it compiles the same under every
\ target writer and links as any file does; the writer sizes the buffer.

require src/core/exit-status.f
require src/core/rejection.f
require src/core/bytes.f
require src/lib/span.f
require src/lib/le.f

package IMAGE-BYTES
\ The buffer's bytes: the largest image a target writer has named.
variable MSIZE-N
public
: MSIZE ( -- n ) MSIZE-N @ ;
\ The image cursors hold addresses in the creating process's mapped buffer, so
\ they are pointer cells; a snapshot builder clears them in a named reset.
PTR-VARIABLE MBUF-A
PTR-VARIABLE MP
variable MLEN
private
PTR-VARIABLE M-A
variable M-N
variable M-O
: M-ALLOC-BUF ( -- ^u8 )
   MSIZE map-anon 0 <> if drop MSIZE s" the image buffer" REJECTION:MAP-PASS then ;

: MBUF-A@ ( -- ^u8 )
   MBUF-A @ ;

: MBUF-A! ( ^u8 -- )
   MBUF-A ! ;

: M-ENSURE-BUF ( -- )
   MBUF-A@ 0= if M-ALLOC-BUF MBUF-A! then ;

: M-UNMAP ( -- )
   MBUF-A@ MSIZE munmap 0 <> if s" image-bytes: munmap failed" EXIT-STATUS:SYSTEM die then
   NULL-PTR MBUF-A! ;

public
\ A target writer names the bytes its next image takes, at load or before that
\ image's M-RESET; the largest wins, and one above a mapped buffer's unmaps it for
\ the next use.
: MSIZE! ( n -- )
   $FFFF + $10000 / $10000 * {: n:n :}
   n MSIZE > if
      MBUF-A@ 0= 0= if M-UNMAP then
      n MSIZE-N !
   then ;

: MBUF ( -- ^u8 )
   M-ENSURE-BUF
   MBUF-A@ ;

private
: MP@ ( -- ^u8 ) MP @ ;

public
: MLEN@ ( -- n )
   MLEN @ ;

: MLEN! ( n -- )
   MLEN ! ;

private
: M-A@ ( -- ^u8 )
   M-A @ ;

: M-A! ( ^u8 -- )
   M-A ! ;

: M-O@ ( -- off )
   M-O @ >OFF ;

public
: M-BYTE+ ( ^u8 n -- ^u8 )
   + ;

: M-BYTE@ ( ^u8 n -- n )
   M-BYTE+ c@ ;

: M-RESET ( -- )
   MBUF MP ! ;

: M-HERE ( -- n )
   MP@ MBUF - ;

private
create M-FAIL-NL 1 allot

\ Reports before throwing: the drivers exit with the raw throw code, so an
\ unreported overrun exits 88 silently. The write's rc has nowhere to go.
: M-FAIL ( str -- ) {: s:str :}
   2 s write drop
   10 M-FAIL-NL c!
   2 M-FAIL-NL 1 >str write drop
   EXIT-STATUS:IMAGE-BOUNDS throw ;

: M-CHECK-N ( n -- )
   dup 0 < if s" image-bytes: negative span" M-FAIL then
   dup MSIZE > if s" image-bytes: span exceeds buffer" M-FAIL then
   drop ;

public
: M-LEN ( n -- len )
   dup M-CHECK-N
   >LEN ;

: M-OFF ( n -- off )
   dup M-CHECK-N
   >OFF ;

private
: M-ROOM1 ( -- )
   M-HERE MSIZE >= if s" image-bytes: cursor exceeds buffer" M-FAIL then ;

\ `>LEN` is a cast, not a validator, so the length is compared with the room
\ left: in a sum, a length near the maximum cell wraps back under MSIZE.
: M-CHECK-ROOM ( len -- )
   LEN>N {: u:n :}
   u 0 < u MSIZE M-HERE - > or if s" image-bytes: write exceeds buffer" M-FAIL then ;

: M-ADVANCE ( len -- )
   LEN>N MP@ swap M-BYTE+ MP ! ;

public
: IMG-M8 ( n -- )
   M-ROOM1
   MP@ c!
   MP@ 1 M-BYTE+ MP ! ;

: IMG-M16 ( n -- )
   dup IMG-M8
   8 rshift IMG-M8 ;

: IMG-M32 ( n -- )
   dup IMG-M16
   16 rshift IMG-M16 ;

: IMG-M64 ( n -- )
   dup IMG-M32
   32 rshift IMG-M32 ;

: M-ZEROS-LEN ( len -- )
   {: u:len :}
   u M-CHECK-ROOM
   0 MP@ u LEN>N SPAN:MAKE SPAN:FILL
   u M-ADVANCE ;

: M-ZEROS ( n -- )
   M-LEN M-ZEROS-LEN ;

: M-BYTES ( str -- )
   {: s:str :}
   s STR:LEN M-LEN {: u:len :}
   u M-CHECK-ROOM
   s STR:DATA MP@ u BYTE-COPY-LEN
   u M-ADVANCE ;

: M-NAME16 ( str -- )
   dup STR:LEN dup M-N ! $10 > if s" image-bytes: name exceeds 16 bytes" M-FAIL then
   M-BYTES $10 M-N @ - M-ZEROS ;

: M-PAD-OFF ( off -- )
   OFF>N M-HERE - M-ZEROS ;

private
: M-PAD ( n -- )
   M-OFF M-PAD-OFF ;

: M-ADDR ( off -- ^u8 )
   OFF>N MBUF swap M-BYTE+ ;

public
: M-LE32@ ( off -- n )
   M-ADDR
   dup c@
   over 1 M-BYTE@ 8 lshift or
   over 2 M-BYTE@ 16 lshift or
   swap 3 M-BYTE@ 24 lshift or ;

: M-LE32! ( n off -- )
   M-ADDR M-A! M-N !
   M-N @ $FF and M-A@ c!
   M-N @ 8 rshift $FF and M-A@ 1 M-BYTE+ c!
   M-N @ 16 rshift $FF and M-A@ 2 M-BYTE+ c!
   M-N @ 24 rshift $FF and M-A@ 3 M-BYTE+ c! ;

: M-LE64! ( n off -- )
   M-O !
   dup M-O@ M-LE32!
   32 rshift M-O@ OFF>N $4 + M-OFF M-LE32! ;

private
variable MBC

public
: M-BE-RESET ( off -- )
   OFF>N MBC ! ;

: M-BE-HERE ( -- n )
   MBC @ ;

: M-BE-PTR ( -- ^u8 )
   MBUF MBC @ M-BYTE+ ;

: M-BE-SKIP ( len -- )
   LEN>N MBC @ + MBC ! ;

: M-BE8 ( n -- )
   M-BE-PTR c!
   1 M-LEN M-BE-SKIP ;

: M-BE32 ( n -- )
   dup 24 rshift $FF and M-BE8
   dup 16 rshift $FF and M-BE8
   dup 8 rshift $FF and M-BE8
   $FF and M-BE8 ;

: M-BE64 ( n -- )
   dup 32 rshift M-BE32
   $FFFFFFFF and M-BE32 ;

: M-BE-BYTES ( str -- )
   {: s:str :}
   s STR:LEN M-LEN {: u:len :}
   s STR:DATA M-BE-PTR u BYTE-COPY-LEN
   u M-BE-SKIP ;

\ An untrusted image a reader reads, and its format's name, which opens the
\ rejection of an extent past the image's end.
STRUCTURE image OPAQUE DERIVE addr
   FIELD text str
   FIELD format str
;STRUCTURE

: IMAGE! ( str str ^image -- ) {: text:str name:str img:^ :}
   text img IMAGE-TEXT !  name img IMAGE-FORMAT ! ;

: LEN ( ^image -- n ) IMAGE-TEXT @ STR:LEN ;

private
: PAST-END ( ^image -- ) IMAGE-FORMAT @ {: name:str :}
   2 name write drop
   s" : an extent passes the file's end" EXIT-STATUS:DATAERR die ;

public
\ The address of the size bytes at off; dies unless the image holds them.
: EXTENT ( ^image n n -- ^u8 ) {: img:^ off:n size:n :}
   img LEN {: len:n :}
   off 0 >= size 0 >= and off len <= and size len off - <= and
   0= if img PAST-END then
   img IMAGE-TEXT @ STR:DATA off + ;

: U8@ ( ^image n -- n ) 1 EXTENT c@ ;
: U16@ ( ^image n -- n ) 2 EXTENT LE:U16@ ;
: U32@ ( ^image n -- n ) 4 EXTENT LE:U32@ ;
: U64@ ( ^image n -- n ) 8 EXTENT LE:U64@ ;
;package
