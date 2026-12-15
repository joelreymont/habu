\ test-issuer.f - TEST-ISSUER served on a loopback port for suites that cannot
\ load it. Prints `issuer http://127.0.0.1:<port>` and serves until stdin ends.
\ Usage: bin/hb --load tools/test-issuer.f -- [--client <id> <secret>]...
\ [--withhold <client-id> <resource> [<oid>]]...
\ --withhold withholds the resource from the client's On-Behalf-Of requests
\ for the person of that oid, else for every person.

require src/lib/string.f
require src/lib/fmt.f
require src/lib/span.f
require src/lib/fd.f
require src/lib/aio.f
require src/lib/net/http.f
require src/lib/net/test-issuer.f
require src/os/script-argv.f
require src/core/exit-status.f

package TEST-ISSUER-TOOL
private

$7F000001 constant LOOPBACK
500 constant IDLE-MS
$100 constant SINK-CAP

TYPED-VARIABLE CFG HTTP:config

: SERVER-CONFIG ( -- ^HTTP:config )
   LOOPBACK CFG HTTP-CONFIG:ADDRESS !
   0 CFG HTTP-CONFIG:PORT !
   IDLE-MS >MS CFG HTTP-CONFIG:IDLE !
   CFG ;

SINK-CAP BUFFER: SINK

: USAGE ( -- )
   s" usage: hb --load tools/test-issuer.f -- [--client <id> <secret>]... [--withhold <client-id> <resource> [<oid>]]..." EXIT-STATUS:USAGE die ;

\ The --client at n stated; the index after it.
: CLIENT ( n -- n )
   {: at:n :}
   at 2 + SCRIPT-ARGC >= if USAGE then
   at 1+ SCRIPT-ARGV$ at 2 + SCRIPT-ARGV$ s" " TEST-ISSUER:CLIENT+
   at 3 + ;

\ The argument at n is there and is no flag.
: OPERAND? ( n -- bool )
   {: at:n :}
   at SCRIPT-ARGC >= if false exit then
   at SCRIPT-ARGV$ s" --" STR:STARTS-WITH? 0= ;

\ The --withhold at n stated, for its oid when one follows; the index after
\ it.
: WITHHOLD ( n -- n )
   {: at:n :}
   at SCRIPT-ARGV$ s" --withhold" STR:= 0= if USAGE then
   at 2 + SCRIPT-ARGC >= if USAGE then
   at 1+ SCRIPT-ARGV$ {: id:str :}
   at 2 + SCRIPT-ARGV$ {: res:str :}
   at 3 + OPERAND? 0= if
      id res TEST-ISSUER:WITHHOLD-CONSENT at 3 + exit
   then
   id res at 3 + SCRIPT-ARGV$ TEST-ISSUER:WITHHOLD-FOR at 4 + ;

: OPTIONS ( -- )
   0 begin dup SCRIPT-ARGC < while
      {: at:n :}
      at SCRIPT-ARGV$ s" --client" STR:=
      if at CLIENT else at WITHHOLD then
   repeat drop ;

\ Whether stdin still has bytes; false at its end.
: OPEN? ( -- bool )
   FD:STDIN SINK SINK-CAP SPAN:MAKE FD:READ-EXACT MATCH FD:fill
      full OF true ENDOF
      eof OF drop false ENDOF
   ;MATCH ;

: SERVE ( -- )
   OPTIONS
   TEST-ISSUER:ROUTES
   SERVER-CONFIG HTTP:START
   SB-RESET s" issuer http://127.0.0.1:" SB-APPEND HTTP:PORT FMT:SB-U 10 SB-APPEND-C SB$ type
   begin OPEN? while repeat
   HTTP:STOP ;

SERVE

;package
