\ process-command-case-test.f - how src/lib/process-command.f matches
\ environment names.
\ Run: bin/hb --load src/lib/process-command-case-test.f

require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/test/assert.f
require src/lib/process-env.f
require src/lib/adt/result.f
require src/lib/engine-candidate.f
require src/lib/time.f
require src/lib/process-command.f
require src/lib/utf16.f
require src/lib/span.f
require src/lib/ffi-abi.f

\ CMD names a variable as the target's own lookup does: Windows ignores case
\ (ordinal, by its uppercase table), Linux and macOS compare bytes. Each run's
\ child, an engine reading its program from stdin, prints every entry it was
\ handed that holds `habu-case-`, in the order it got them.
package PROCESS-COMMAND-CASE-TEST
private

: CHILD$ ( -- str )
   SB-RESET
   S\" require src/lib/string.f\n" SB-APPEND
   S\" : SHOW ( ^u8 -- ) {: z:^ :} z z ZLEN >str {: e:str :}\n" SB-APPEND
   S\"    e s\" habu-case-\" STR:CONTAINS? if e type cr then ;\n" SB-APPEND
   S\" : MAIN ( -- ) 0 begin dup ENVP 0= 0= while\n" SB-APPEND
   S\"    dup ENVP SHOW 1+ repeat drop ;\n" SB-APPEND
   S\" MAIN\n" SB-APPEND
   SB$ ;

: RESULT-CODE ( result<n,n> -- n )
   MATCH result ok OF ENDOF err OF ENDOF ;MATCH ;

: RUN ( CMD:command -- CMD:command str )
   CHILD$ CMD:IN!
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-RC RESULT-CODE {: rc:n :}
   CMD:ERR$ s" " T$=
   rc 0 T=
   CMD:OUT$ ;

HB-TARGET-WINDOWS? [if]
LIBRARY KERNEL32.dll
FUNCTION: SET-VAR SetEnvironmentVariableW ( ^u8 n -- i32 ) ;FUNCTION
FUNCTION: GET-VAR GetEnvironmentVariableW ( ^u8 ^u8 n -- u32 ) ;FUNCTION

create UPPER-W 32 allot
create LOWER-W 32 allot
create VALUE-W 8 allot

: WIDE ( str ^u8 -- ) {: s:str dst:^ :}
   s dst 30 SPAN:MAKE UTF16:WTF8>LE {: len:n :}
   0 dst len + c!  0 dst len 1+ + c! ;

\ Whether GetEnvironmentVariableW, asked for `get`, finds a variable set as
\ `set`; the variable is gone again before any child runs.
: FINDS? ( str str -- bool ) {: set:str get:str :}
   set UPPER-W WIDE  s" x" VALUE-W WIDE  get LOWER-W WIDE
   UPPER-W VALUE-W PTR>N SET-VAR 0<> TTRUE
   LOWER-W VALUE-W 4 GET-VAR {: units:n :}
   UPPER-W 0 SET-VAR 0<> TTRUE
   units 0 > ;

\ Windows' uppercase table maps ä to Ä but leaves ß, which Unicode case
\ folding makes one with ẞ.
: FOLDS ( -- )
   s" ÄNAME" s" äname" FINDS? TTRUE
   s" ẞNAME" s" ßNAME" FINDS? TFALSE ;

: EXPLICIT$ ( -- str ) S\" Path=habu-case-explicit\n" ;
: UNSET$ ( -- str ) s" " ;
: UMLAUT$ ( -- str ) S\" äname=habu-case-explicit\n" ;
[then]
HB-TARGET-WINDOWS? 0= [if]
: FOLDS ( -- ) ;
: EXPLICIT$ ( -- str )
   S\" Path=habu-case-explicit\nPATH=habu-case-inherited\n" ;
: UNSET$ ( -- str ) S\" PATH=habu-case-inherited\n" ;
: UMLAUT$ ( -- str )
   S\" äname=habu-case-explicit\nÄNAME=habu-case-inherited\n" ;
[then]

\ On Windows an explicit Path replaces an inherited PATH, so the child gets one
\ entry, spelt as the caller spelt it; elsewhere they are two names.
: EXPLICIT ( CMD:command -- CMD:command )
   s" Path" s" habu-case-explicit" CMD:ENV+
   RUN EXPLICIT$ T$= ;

\ On Windows unsetting path keeps an inherited PATH from the child; elsewhere
\ path is another name.
: UNSET ( CMD:command -- CMD:command )
   s" path" CMD:UNSETENV
   RUN UNSET$ T$= ;

\ On Windows an explicit äname replaces an inherited ÄNAME; elsewhere they are
\ two names.
: UMLAUT ( CMD:command -- CMD:command )
   s" äname" s" habu-case-explicit" CMD:ENV+
   RUN UMLAUT$ T$= ;

\ An explicit ßNAME leaves an inherited ẞNAME on every target. OS-PROCESS
\ sorts Windows' block, so each entry is found and nothing else, in any order.
: SHARP ( CMD:command -- CMD:command )
   s" ßNAME" s" habu-case-explicit" CMD:ENV+
   RUN {: out:str :}
   out S\" ßNAME=habu-case-explicit\n" STR:CONTAINS? TTRUE
   out S\" ẞNAME=habu-case-inherited\n" STR:CONTAINS? TTRUE
   out STR:LEN
   S\" ßNAME=habu-case-explicit\nẞNAME=habu-case-inherited\n" STR:LEN T= ;

public

: RUN-ALL ( -- )
   FOLDS
   s" PATH" s" habu-case-inherited" PROC-ENV-DEFAULT+
   [: EXPLICIT ;] CMD:WITH-COMMAND
   [: UNSET ;] CMD:WITH-COMMAND
   PROC-ENV-DEFAULT-RESET
   s" ÄNAME" s" habu-case-inherited" PROC-ENV-DEFAULT+
   [: UMLAUT ;] CMD:WITH-COMMAND
   PROC-ENV-DEFAULT-RESET
   s" ẞNAME" s" habu-case-inherited" PROC-ENV-DEFAULT+
   [: SHARP ;] CMD:WITH-COMMAND
   PROC-ENV-DEFAULT-RESET ;

: MAIN ( -- )
   T-RESET
   RUN-ALL
   T-REPORT
   s" process-command-case-test: ok" type cr ;

;package

PROCESS-COMMAND-CASE-TEST:MAIN
