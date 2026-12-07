\ bytes.f - core byte-buffer helpers every engine loads at startup, so
\ low-level code needs no library require. BYTE-VIEW ( ^a -- ^u8 ) is an engine word: checked code rejects
\ a cell @ or ! on its view (src/lib/string-test.f BAD-BYTE-VIEW-LOAD).

package BYTES
global

: BYTE+ ( ^u8 n -- ^u8 )
   + ;

: BYTE@ ( ^u8 n -- n )
   BYTE+ c@ ;

: BYTE-COPY-LEN ( ^u8 ^u8 len -- )
   LEN>N copy-forward ;

: BYTE-COPY ( ^u8 ^u8 n -- )
   >LEN BYTE-COPY-LEN ;

;package
