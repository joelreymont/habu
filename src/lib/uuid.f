\ uuid.f - UUID, the text form of a UUID (RFC 9562 section 4): 32 hex digits
\ of either case in groups of 8-4-4-4-12, joined by hyphens.

require src/lib/string.f

package UUID
private

36 constant TEXT-BYTES

: HYPHEN-AT? ( n -- bool )
   {: at:n :}
   at 8 = at 13 = or at 18 = or at 23 = or ;

: BYTE-FITS? ( u8 n -- bool )
   {: c:u8 at:n :}
   at HYPHEN-AT? if c [char] - = else c STR:HEX-DIGIT? then ;

public

: TEXT? ( str -- bool )
   {: s:str :}
   s STR:LEN TEXT-BYTES <> if false exit then
   TEXT-BYTES 0 ?do
      s STR:DATA i + c@ i BYTE-FITS? 0= if false unloop exit then
   loop true ;

;package
