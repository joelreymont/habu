\ E2E of package REGISTRY against keys every Windows install holds; it writes
\ no key. A windows-x86-64 program: build it and run its MAIN by hand; it
\ reads the host's registry, so it runs in no suite. Fails on: a view not
\ passed to RegOpenKeyExW, HKCU not opening, a REG_SZ or REG_EXPAND_SZ value
\ or the default value misread, one past the first read's 256 bytes
\ included, a REG_EXPAND_SZ left unexpanded or cut past 256 units, a
\ REG_BINARY's bytes or a REG_DWORD misread, a value of another type, one
\ of four bytes included, a missing value or a key under a missing key not
\ answering false, a denied key not throwing E-REGISTRY, a subkey not
\ listed, or OPEN-STATUS not answering a missing key's ERROR_FILE_NOT_FOUND
\ and a null key, or an existing key's 0 and a key that reads, a key
\ DISPOSE closed still reading, or DISPOSE of a key whose close fails
\ throwing, stating a text or, in a cleanup, replacing its body's code or
\ text.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/registry.f
require src/lib/arena.f
require src/lib/ffi-abi.f
require src/lib/fmt.f
require src/lib/le.f
require src/lib/reason.f
require src/lib/span.f
require src/lib/string.f
require src/lib/utf16.f
require src/lib/vector.f
require src/lib/test/assert.f

package REGISTRY-TEST
private

: NT$ ( -- str ) s" SOFTWARE\Microsoft\Windows NT\CurrentVersion" ;
: WINDOWS$ ( -- str ) s" SOFTWARE\Microsoft\Windows\CurrentVersion" ;
: SCRIPTING$ ( -- str )
   s" CLSID\{0D43FE01-F093-11CF-8940-00A0C9054228}\InprocServer32" ;

\ "HKLM\<path> exists", in the arena.
: EXISTS$ ( ^ARENA:arena str -- str )
   {: a:^ path:str :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   s" HKLM\" v VEC:APPEND
   path v VEC:APPEND
   s"  exists" v VEC:APPEND
   v VEC:BYTES ;

\ The value of the key at the path under HKLM in the view, which exists.
: VALUE ( ^ARENA:arena n str str -- str bool )
   {: a:^ view:n path:str name:str :}
   REGISTRY:HKLM view path REGISTRY:OPEN
   a path EXISTS$ T-LABEL TTRUE {: k:REGISTRY:key :}
   [: a k name REGISTRY:TEXT ;] [: k REGISTRY:CLOSE ;] finally ;

: TEST-VIEWS ( ^ARENA:arena -- )
   {: a:^ :}
   a REGISTRY:VIEW-64 NT$ s" ProductName" VALUE
   s" ProductName reads in the 64-bit view" T-LABEL TTRUE
   s" ProductName is Windows'" T-LABEL
   s" Windows" STR:STARTS-WITH? TTRUE
   a REGISTRY:VIEW-64 WINDOWS$ s" ProgramFilesDir" VALUE
   s" ProgramFilesDir reads in the 64-bit view" T-LABEL TTRUE
   s" the 64-bit view's ProgramFilesDir" T-LABEL
   s" C:\Program Files" T$=
   a REGISTRY:VIEW-32 WINDOWS$ s" ProgramFilesDir" VALUE
   s" ProgramFilesDir reads in the 32-bit view" T-LABEL TTRUE
   s" the 32-bit view's ProgramFilesDir" T-LABEL
   s" C:\Program Files (x86)" T$= ;

: TEST-TYPES ( ^ARENA:arena -- )
   {: a:^ :}
   a REGISTRY:VIEW-64 WINDOWS$ s" ProgramFilesPath" VALUE
   s" ProgramFilesPath, a REG_EXPAND_SZ, reads" T-LABEL TTRUE
   s" ProgramFilesPath reads expanded" T-LABEL
   s" C:\Program Files" T$=
   a REGISTRY:VIEW-64 NT$ s" CurrentMajorVersionNumber" VALUE
   s" CurrentMajorVersionNumber, a REG_DWORD, answers false" T-LABEL
   TFALSE drop
   a REGISTRY:VIEW-64 NT$ s" NoSuchValue-registry-test" VALUE
   s" a missing value answers false" T-LABEL
   TFALSE drop ;

: SUBSYSTEMS$ ( -- str )
   s" SYSTEM\CurrentControlSet\Control\Session Manager\SubSystems" ;

\ csrss's command line, a REG_EXPAND_SZ longer than the first read.
: TEST-LONG ( ^ARENA:arena -- )
   {: a:^ :}
   a REGISTRY:VIEW-64 SUBSYSTEMS$ s" Windows" VALUE
   s" a value past the first read's 256 bytes reads" T-LABEL TTRUE
   s" it reads whole" T-LABEL
   s" MaxRequestThreads=16" STR:ENDS-WITH? TTRUE ;

: TEST-MISSING-KEY ( -- )
   s" a key under a missing key answers false" T-LABEL
   REGISTRY:HKLM REGISTRY:VIEW-64 s" SOFTWARE\NoSuchKey-registry-test\Deeper"
   REGISTRY:OPEN TFALSE drop ;

CAST: KEY>N ( REGISTRY:key -- n )

: TEST-STATUS-MISSING ( -- )
   REGISTRY:HKLM REGISTRY:VIEW-64 s" SOFTWARE\NoSuchKey-registry-test\Deeper"
   REGISTRY:OPEN-STATUS
   s" OPEN-STATUS of a missing key answers ERROR_FILE_NOT_FOUND" T-LABEL 2 T=
   s" OPEN-STATUS of a missing key answers a null key" T-LABEL KEY>N 0 T= ;

: TEST-STATUS-OPEN ( ^ARENA:arena -- )
   {: a:^ :}
   REGISTRY:HKLM REGISTRY:VIEW-64 NT$ REGISTRY:OPEN-STATUS
   s" OPEN-STATUS of an existing key answers 0" T-LABEL 0 T=
   {: k:REGISTRY:key :}
   [: a k s" ProductName" REGISTRY:TEXT ;] [: k REGISTRY:CLOSE ;] finally
   s" OPEN-STATUS's key reads ProductName" T-LABEL TTRUE
   s" OPEN-STATUS's ProductName is Windows'" T-LABEL
   s" Windows" STR:STARTS-WITH? TTRUE ;

TYPED-VARIABLE WINLOGON bool

: WINLOGON? ( str -- ) s" Winlogon" STR:= if true WINLOGON ! then ;

: TEST-SUBKEYS ( -- )
   false WINLOGON !
   REGISTRY:HKLM REGISTRY:VIEW-64 NT$ REGISTRY:OPEN
   s" the key exists" T-LABEL TTRUE {: k:REGISTRY:key :}
   [: k [: WINLOGON? ;] REGISTRY:EACH-SUBKEY ;]
   [: k REGISTRY:CLOSE ;] finally
   s" EACH-SUBKEY lists Winlogon" T-LABEL
   WINLOGON @ TTRUE ;

: TEST-DEFAULT ( ^ARENA:arena -- )
   {: a:^ :}
   REGISTRY:HKCR REGISTRY:VIEW-64 SCRIPTING$ REGISTRY:OPEN
   s" Scripting.FileSystemObject's InprocServer32 exists" T-LABEL
   TTRUE {: k:REGISTRY:key :}
   [: a k s" " REGISTRY:TEXT ;] [: k REGISTRY:CLOSE ;] finally
   s" the default value reads" T-LABEL TTRUE
   s" the default value names scrrun.dll" T-LABEL
   s" scrrun.dll" STR:ENDS-WITH? TTRUE ;

: TEST-USER ( -- )
   s" HKCU's Environment opens" T-LABEL
   REGISTRY:HKCU REGISTRY:VIEW-64 s" Environment" REGISTRY:OPEN
   if REGISTRY:CLOSE true else drop false then TTRUE ;

\ HKLM\SECURITY grants KEY_READ to SYSTEM alone.
: OPEN-SECURITY ( -- )
   REGISTRY:HKLM REGISTRY:VIEW-64 s" SECURITY" REGISTRY:OPEN
   if REGISTRY:CLOSE else drop then ;

: TEST-DENIED ( -- )
   s" a denied key throws E-REGISTRY" T-LABEL
   [: OPEN-SECURITY ;] REGISTRY:E-REGISTRY TTHROWSQ ;

LIBRARY advapi32.dll
FUNCTION: REG-CLOSE RegCloseKey ( n -- i32 ) READ-ONLY ;FUNCTION

\ A plain code nothing else in this program throws.
7 constant BODY-CODE

: NT-KEY ( -- REGISTRY:key )
   REGISTRY:HKLM REGISTRY:VIEW-64 NT$ REGISTRY:OPEN
   s" the key exists" T-LABEL TTRUE ;

\ A key closed already, so that a close of it fails: RegCloseKey answers
\ ERROR_INVALID_HANDLE (6) until another open takes the handle's value.
: CLOSED-KEY ( -- REGISTRY:key )
   NT-KEY {: k:REGISTRY:key :}
   s" the first RegCloseKey succeeds" T-LABEL k KEY>N REG-CLOSE 0 T=
   s" a second RegCloseKey fails" T-LABEL k KEY>N REG-CLOSE 6 T=
   k ;

: TEST-DISPOSE ( ^ARENA:arena -- )
   {: a:^ :}
   NT-KEY {: k:REGISTRY:key :}
   k REGISTRY:DISPOSE
   s" a disposed key's read throws E-REGISTRY" T-LABEL
   [: a k s" ProductName" REGISTRY:TEXT drop drop ;]
   REGISTRY:E-REGISTRY TTHROWSQ
   s" its handle is closed" T-LABEL
   REGISTRY:E-REGISTRY REASON:TEXT$ s" Win32 error 6" STR:ENDS-WITH? TTRUE ;

\ A text stated before DISPOSE still answers only when DISPOSE began no throw.
: TEST-DISPOSE-FAILED ( -- )
   CLOSED-KEY {: k:REGISTRY:key :}
   [: s" the body's text" BODY-CODE REASON:THROW ;] BODY-CODE TTHROWSQ
   s" DISPOSE of a key whose close fails throws nothing" T-LABEL
   [: k REGISTRY:DISPOSE ;] 0 TTHROWSQ
   s" it states no text" T-LABEL
   BODY-CODE REASON:TEXT$ s" the body's text" T$= ;

: TEST-DISPOSE-CLEANUP ( -- )
   CLOSED-KEY {: k:REGISTRY:key :}
   s" a cleanup's failed DISPOSE keeps its body's code" T-LABEL
   [: [: s" the body's text" BODY-CODE REASON:THROW ;]
      [: k REGISTRY:DISPOSE ;] finally ;]
   BODY-CODE TTHROWSQ
   s" and its body's text" T-LABEL
   BODY-CODE REASON:TEXT$ s" the body's text" T$= ;

LIBRARY kernel32.dll
FUNCTION: SET-ENV SetEnvironmentVariableW ( ^u8 ^u8 -- i32 ) ;FUNCTION

\ The long text's x's, taking it past the expansion's first 256 units.
300 constant LONG-UNITS

\ The text as NUL-terminated UTF-16LE in the arena.
: WIDE ( ^ARENA:arena str -- ^u8 )
   {: a:^ s:str :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   s v s STR:LEN 2 * 2 + VEC:EXTEND-N UTF16:WTF8>LE {: len:n :}
   v VEC:BYTES STR:DATA {: p:^ :}
   0 p len + LE:U16!
   p ;

: LONG-TEXT ( ^ARENA:arena -- str )
   {: a:^ :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   s" C:\" v VEC:APPEND
   [char] x v LONG-UNITS VEC:EXTEND-N SPAN:FILL
   v VEC:BYTES ;

\ Sets this process's ProgramFiles and keeps it: RUN runs it last.
: TEST-LONG-EXPAND ( ^ARENA:arena -- )
   {: a:^ :}
   a LONG-TEXT {: long:str :}
   a s" ProgramFiles" WIDE a long WIDE SET-ENV
   s" SetEnvironmentVariableW succeeds" T-LABEL 0<> TTRUE
   a REGISTRY:VIEW-64 WINDOWS$ s" ProgramFilesPath" VALUE
   s" an expansion past 256 units reads" T-LABEL TTRUE
   s" it expands whole" T-LABEL
   long T$= ;

: ZONES$ ( -- str )
   s" SOFTWARE\Microsoft\Windows NT\CurrentVersion\Time Zones\" ;

\ The key at Time Zones\<tail> under HKLM, which exists.
: ZONE-KEY ( ^ARENA:arena str -- REGISTRY:key )
   {: a:^ tail:str :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   ZONES$ v VEC:APPEND
   tail v VEC:APPEND
   v VEC:BYTES {: path:str :}
   REGISTRY:HKLM REGISTRY:VIEW-64 path REGISTRY:OPEN
   a path EXISTS$ T-LABEL TTRUE ;

: ZONE-BINARY ( ^ARENA:arena REGISTRY:key -- )
   {: a:^ k:REGISTRY:key :}
   a k s" TZI" REGISTRY:BINARY
   s" TZI, a REG_BINARY, reads" T-LABEL TTRUE {: tzi:str :}
   s" TZI is a REG_TZI_FORMAT's 44 bytes" T-LABEL tzi STR:LEN 44 T=
   a k s" Display" REGISTRY:BINARY
   s" BINARY of Display, a REG_SZ, answers false" T-LABEL TFALSE drop
   a k s" NoSuchValue-registry-test" REGISTRY:BINARY
   s" BINARY of a missing value answers false" T-LABEL TFALSE drop
   \ After Display's read, which refills a freed scratch block.
   s" TZI's Bias is UTC+1's -60 minutes" T-LABEL
   tzi STR:DATA LE:S32@ -60 T= ;

: ZONE-DWORD ( REGISTRY:key -- )
   {: k:REGISTRY:key :}
   k s" NoSuchValue-registry-test" REGISTRY:DWORD
   s" DWORD of a missing value answers false" T-LABEL TFALSE drop ;

: TEST-ZONE ( ^ARENA:arena -- )
   {: a:^ :}
   a s" W. Europe Standard Time" ZONE-KEY {: k:REGISTRY:key :}
   [: a k ZONE-BINARY k ZONE-DWORD ;] [: k REGISTRY:CLOSE ;] finally ;

\ Dynamic DST holds a REG_TZI_FORMAT named by each year from FirstEntry to
\ LastEntry.
: DYNAMIC ( ^ARENA:arena REGISTRY:key -- )
   {: a:^ k:REGISTRY:key :}
   k s" FirstEntry" REGISTRY:DWORD
   s" FirstEntry, a REG_DWORD, reads" T-LABEL TTRUE {: first:n :}
   k s" LastEntry" REGISTRY:DWORD
   s" LastEntry, a REG_DWORD, reads" T-LABEL TTRUE {: last:n :}
   s" FirstEntry is no later than LastEntry" T-LABEL first last <= TTRUE
   a k first FMT:INT$ REGISTRY:BINARY
   s" FirstEntry's year names a rule" T-LABEL TTRUE
   s" the rule is 44 bytes" T-LABEL STR:LEN 44 T= ;

: TEST-DYNAMIC ( ^ARENA:arena -- )
   {: a:^ :}
   a s" Russian Standard Time\Dynamic DST" ZONE-KEY {: k:REGISTRY:key :}
   [: a k DYNAMIC ;] [: k REGISTRY:CLOSE ;] finally ;

\ FontSmoothing, a REG_SZ of one character and its NUL, is four bytes, as a
\ REG_DWORD is.
: SHORT-TEXT ( ^ARENA:arena REGISTRY:key -- )
   {: a:^ k:REGISTRY:key :}
   a k s" FontSmoothing" REGISTRY:TEXT
   s" FontSmoothing, a REG_SZ, reads" T-LABEL TTRUE
   s" FontSmoothing is one character" T-LABEL STR:LEN 1 T=
   k s" FontSmoothing" REGISTRY:DWORD
   s" DWORD of a four-byte REG_SZ answers false" T-LABEL TFALSE drop ;

: TEST-SHORT-TEXT ( ^ARENA:arena -- )
   {: a:^ :}
   s" HKCU's Control Panel\Desktop opens" T-LABEL
   REGISTRY:HKCU REGISTRY:VIEW-64 s" Control Panel\Desktop" REGISTRY:OPEN
   TTRUE {: k:REGISTRY:key :}
   [: a k SHORT-TEXT ;] [: k REGISTRY:CLOSE ;] finally ;

: RUN ( ^ARENA:arena -- )
   {: a:^ :}
   a TEST-VIEWS
   a TEST-TYPES
   a TEST-LONG
   TEST-MISSING-KEY
   TEST-STATUS-MISSING
   a TEST-STATUS-OPEN
   TEST-SUBKEYS
   a TEST-DEFAULT
   TEST-USER
   TEST-DENIED
   a TEST-DISPOSE
   TEST-DISPOSE-FAILED
   TEST-DISPOSE-CLEANUP
   a TEST-ZONE
   a TEST-DYNAMIC
   a TEST-SHORT-TEXT
   a TEST-LONG-EXPAND ;

global
: MAIN ( -- )
   T-RESET
   [: RUN ;] ARENA:WITH
   T-REPORT ;
private
;package
