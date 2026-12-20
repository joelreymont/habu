\ registry.f - reads the Windows registry, package
\ REGISTRY, writing nothing.
\ A string value reads as .NET's RegistryKey.GetValue reads
\ one by default, REG_EXPAND_SZ expanded by
\ ExpandEnvironmentStringsW, which stops at the first NUL; a
\ REG_BINARY value reads as its bytes and a REG_DWORD as a
\ signed 32-bit number. Names and texts are WTF-8, so any
\ UTF-16 name converts unchanged. A missing key or value
\ reads as absent, and so does a value of a key deleted
\ after it opened; any other Win32 failure, enumerating a
\ deleted key's subkeys included, throws E-REGISTRY, its
\ REASON text naming the call and the error's number.
\ OPEN-STATUS answers an open's Win32 error instead, for a
\ caller that tells failures apart.
\ STORAGE CLASS. CALLER-OWNED: the module keeps no state; a
\ key OPEN or OPEN-STATUS answers is the caller's to CLOSE,
\ or to DISPOSE in a cleanup.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/arena.f
require src/lib/error.f
require src/lib/ffi-abi.f
require src/lib/fmt.f
require src/lib/heap.f
require src/lib/le.f
require src/lib/memory.f
require src/lib/reason.f
require src/lib/span.f
require src/lib/string.f
require src/lib/utf16.f
require src/lib/vector.f

package REGISTRY
private

\ Codes -10330..-10339, the block after DB's.
-10330 constant E-FIRST
-10339 constant E-LAST

public

-10330 s" a registry read failed with a Win32 error other than a missing key or value"
   ERROR:FAULT E-REGISTRY

\ An open key or a predefined root.
NEWTYPE key

private

CAST: >KEY ( n -- key )
CAST: KEY>N ( key -- n )

public

\ The predefined roots: HKEY_CLASSES_ROOT,
\ HKEY_CURRENT_USER and HKEY_LOCAL_MACHINE, 32-bit LONGs
\ sign-extended to the 64-bit HKEY.
: HKCR ( -- key ) -2147483648 >KEY ;
: HKCU ( -- key ) -2147483647 >KEY ;
: HKLM ( -- key ) -2147483646 >KEY ;

$100 constant VIEW-64                  \ KEY_WOW64_64KEY
$200 constant VIEW-32                  \ KEY_WOW64_32KEY

private

LIBRARY advapi32.dll
FUNCTION: REG-OPEN RegOpenKeyExW
   ( n ^u8 n n ^u8 -- i32 ) READ-ONLY ;FUNCTION
FUNCTION: REG-ENUM RegEnumKeyExW
   ( n n ^u8 ^u8 nullable<u8> nullable<u8> nullable<u8>
     nullable<u8> -- i32 )
   READ-ONLY
;FUNCTION
FUNCTION: REG-QUERY RegQueryValueExW
   ( n ^u8 nullable<u8> ^u8 ^u8 ^u8 -- i32 )
   READ-ONLY
;FUNCTION
FUNCTION: REG-CLOSE RegCloseKey
   ( n -- i32 ) READ-ONLY ;FUNCTION
LIBRARY kernel32.dll
FUNCTION: EXPAND ExpandEnvironmentStringsW
   ( ^u8 ^u8 n -- u32 ) READ-ONLY ;FUNCTION

2 constant ERROR-FILE-NOT-FOUND
1018 constant ERROR-KEY-DELETED
234 constant ERROR-MORE-DATA
259 constant ERROR-NO-MORE-ITEMS
$20019 constant KEY-READ
1 constant REG-SZ
2 constant REG-EXPAND-SZ
3 constant REG-BINARY
4 constant REG-DWORD
\ A key name's most UTF-16 units, 255, and its NUL.
256 constant NAME-UNITS
\ The first read's room for a value.
256 constant VALUE-BYTES
256 constant EXPAND-UNITS      \ the first expansion's room

\ A block's byte offsets: a u32 count or the value's type,
\ the value's size in bytes, then a NUL-terminated UTF-16LE
\ name.
0 constant TYPE-AT
4 constant SIZE-AT
8 constant NAME-AT
\ EACH-SUBKEY's block holds the name read and then its
\ WTF-8, 3 bytes a unit.
NAME-AT NAME-UNITS 2 * + constant UTF8-AT
UTF8-AT NAME-UNITS 3 * + constant LIST-BYTES

: FAIL ( n str -- )
   {: err:n call:str :}
   REASON:OPEN
   REASON:EXPECTED call REASON:APPEND
   s"  to succeed" REASON:APPEND
   REASON:FOUND s" Win32 error " REASON:APPEND
   err FMT:INT$ REASON:APPEND
   E-REGISTRY REASON:STOP ;

: CHECKED ( n str -- )
   {: err:n call:str :}
   err 0<> if err call FAIL then ;

\ Bytes for the text as NUL-terminated UTF-16LE: 2 a byte
\ at most.
: WIDE-BYTES ( str -- n ) STR:LEN 2 * 2 + ;

: WIDE! ( str ^u8 -- )
   {: s:str dst:^ :}
   s dst s WIDE-BYTES SPAN:MAKE UTF16:WTF8>LE {: len:n :}
   0 dst len + LE:U16! ;

\ The UTF-16LE as WTF-8 in the arena.
: >TEXT ( ^ARENA:arena str -- str )
   {: a:^ s:str :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   s v UTF16:APPEND-LE>WTF8
   v VEC:BYTES ;

\ The block holds the opened key's cell at 0 and the path
\ at NAME-AT.
: OPEN-AT ( ^u8 key n str -- key n )
   {: buf:^ root:key view:n path:str :}
   path buf NAME-AT + WIDE!
   root KEY>N buf NAME-AT + 0 KEY-READ view or buf REG-OPEN
   {: err:n :}
   err 0<> if 0 >KEY err exit then
   buf CELL-VIEW @ >KEY 0 ;

public

\ The key at the path under root or under a key opened
\ here, opened to read in the view, and 0; when the open
\ fails, a key of 0 and RegOpenKeyExW's Win32 error, such
\ as 2 (ERROR_FILE_NOT_FOUND) for a missing key or 5
\ (ERROR_ACCESS_DENIED) for a denied one. It throws nothing
\ for a failed open.
: OPEN-STATUS ( key n str -- key n )
   {: root:key view:n path:str :}
   path WIDE-BYTES NAME-AT + MEM:BYTES-ALLOC-LEN
   [: drop root view path OPEN-AT ;] MEM:WITH-BYTES ;

\ OPEN-STATUS's key and true; false when no such key
\ exists, the key then 0. Any other failure throws
\ E-REGISTRY.
: OPEN ( key n str -- key bool )
   OPEN-STATUS {: k:key err:n :}
   err ERROR-FILE-NOT-FOUND = if k false exit then
   err s" RegOpenKeyExW" CHECKED
   k true ;

: CLOSE ( key -- ) KEY>N REG-CLOSE s" RegCloseKey" CHECKED ;

\ Closes the key, ignoring RegCloseKey's status: it states
\ no text and never throws, as .NET's RegistryKey.Dispose. A
\ cleanup (`finally`) closes with it so that a failed close
\ cannot replace its body's failure, code and text. A
\ predefined root needs no close and takes this as it takes
\ CLOSE.
: DISPOSE ( key -- ) KEY>N REG-CLOSE drop ;

private

\ Subkey i's name lent from the block, and true; false past
\ the last.
: NAME-AT-INDEX ( ^u8 key n -- str bool )
   {: buf:^ k:key i:n :}
   NAME-UNITS buf LE:U32!
   k KEY>N i buf NAME-AT + buf
   NULLABLE:NONE NULLABLE:NONE NULLABLE:NONE NULLABLE:NONE
   REG-ENUM {: err:n :}
   err ERROR-NO-MORE-ITEMS = if s" " false exit then
   err s" RegEnumKeyExW" CHECKED
   buf NAME-AT + buf LE:U32@ 2 * >str
   buf UTF8-AT + NAME-UNITS 3 * SPAN:MAKE UTF16:LE>WTF8
   {: len:n :}
   buf UTF8-AT + len >str true ;

: EACH-IN ( ^u8 key [ &str -- ] -- )
   {: buf:^ k:key q :}
   0 begin
      dup buf k rot NAME-AT-INDEX
   while
      q execute 1+
   repeat
   drop drop ;

public

\ Lends each subkey's name to the quotation for its run, in
\ RegEnumKeyExW's order. A key deleted after it opened
\ throws E-REGISTRY, as .NET's GetSubKeyNames does.
: EACH-SUBKEY ( key [ &str -- ] -- )
   {: k:key q :}
   LIST-BYTES MEM:BYTES-ALLOC-LEN
   [: drop k q EACH-IN ;] MEM:WITH-BYTES ;

private

: STRING-TYPE? ( n -- bool )
   dup REG-SZ = swap REG-EXPAND-SZ = or ;

\ RegQueryValueExW of the value named at NAME-AT into
\ data's bytes.
: ASK ( ^u8 key ^VEC:vector<u8> -- n )
   {: buf:^ k:key data:^ :}
   data VEC:COUNT buf SIZE-AT + LE:U32!
   k KEY>N buf NAME-AT + NULLABLE:NONE buf TYPE-AT +
   data VEC:BYTES STR:DATA buf SIZE-AT + REG-QUERY ;

\ The status of reading the value whole into data, sized to
\ its bytes; a value of a type the predicate refuses is read
\ no further than the first answer.
: FETCH ( ^u8 key ^VEC:vector<u8> [ n -- bool ] -- n )
   {: buf:^ k:key data:^ want :}
   begin
      buf k data ASK
      dup ERROR-MORE-DATA =
      buf TYPE-AT + LE:U32@ want execute and
   while
      drop data buf SIZE-AT + LE:U32@ VEC:RESIZE-N
   repeat
   dup 0= if data buf SIZE-AT + LE:U32@ VEC:RESIZE-N then ;

\ Whether FETCH's status left a value of a type the
\ predicate takes in data; false for a missing value and for
\ a key deleted after it opened, as .NET's GetValue answers.
: WANTED? ( ^u8 n [ n -- bool ] -- bool )
   {: buf:^ err:n want :}
   err ERROR-FILE-NOT-FOUND = if false exit then
   err ERROR-KEY-DELETED = if false exit then
   err ERROR-MORE-DATA = if false exit then
   err s" RegQueryValueExW" CHECKED
   buf TYPE-AT + LE:U32@ want execute ;

: QUERY ( ^u8 key str ^VEC:vector<u8> [ n -- bool ]
      -- n bool )
   {: buf:^ k:key name:str data:^ want :}
   name buf NAME-AT + WIDE!
   buf buf k data want FETCH want WANTED?
   buf TYPE-AT + LE:U32@ swap ;

\ The value's type, and whether data holds the value whole
\ and the predicate takes its type.
: LOAD ( key str ^VEC:vector<u8> [ n -- bool ] -- n bool )
   {: k:key name:str data:^ want :}
   name WIDE-BYTES NAME-AT + MEM:BYTES-ALLOC-LEN
   [: drop k name data want QUERY ;] MEM:WITH-BYTES ;

: LAST-NUL? ( ^VEC:vector<u8> n -- bool )
   {: data:^ n:n :}
   n 0= if false exit then
   data VEC:BYTES STR:DATA n 1- 2 * + LE:U16@ 0= ;

\ The value's units less one terminating NUL, an odd last
\ byte padded with a zero byte; data then holds them and a
\ NUL unit.
: STRING-UNITS ( ^VEC:vector<u8> -- n )
   {: data:^ :}
   data VEC:COUNT 1+ 2 / {: all:n :}
   data all 2 * VEC:RESIZE-N
   data all LAST-NUL? if all 1- else all then {: n:n :}
   data n 1+ 2 * VEC:RESIZE-N
   n ;

\ The NUL-terminated units at src expanded into out,
\ without their NUL.
: EXPAND-INTO ( ^u8 ^VEC:vector<u8> -- str )
   {: src:^ out:^ :}
   begin
      src out VEC:BYTES STR:DATA out VEC:COUNT 2 / EXPAND
      dup out VEC:COUNT 2 / >
   while
      out over 2 * VEC:RESIZE-N drop
   repeat
   dup 0= if
      FFI:ERRNO s" ExpandEnvironmentStringsW" FAIL
   then
   out VEC:BYTES STR:DATA swap 1- 2 * >str ;

: EXPANDED ( ^ARENA:arena ^VEC:vector<u8> -- str )
   {: a:^ data:^ :}
   HEAP:ALLOCATOR EXPAND-UNITS 2 * [type] u8 VEC:NEW-N
   {: out:^ :}
   [: a data VEC:BYTES STR:DATA out EXPAND-INTO >TEXT ;]
   [: out VEC:DELETE ;] finally ;

\ The string value of the type in data.
: READ-STRING ( ^ARENA:arena n ^VEC:vector<u8> -- str )
   {: a:^ type:n data:^ :}
   data STRING-UNITS {: n:n :}
   type REG-EXPAND-SZ = if a data EXPANDED exit then
   a data VEC:BYTES STR:DATA n 2 * >str >TEXT ;

: READ-TEXT ( ^ARENA:arena key str ^VEC:vector<u8>
      -- str bool )
   {: a:^ k:key name:str data:^ :}
   k name data [: STRING-TYPE? ;] LOAD
   0= if drop s" " false exit then
   a swap data READ-STRING true ;

: READ-BINARY ( ^ARENA:arena key str ^VEC:vector<u8>
      -- str bool )
   {: a:^ k:key name:str data:^ :}
   k name data [: REG-BINARY = ;] LOAD nip
   0= if s" " false exit then
   data VEC:BYTES a ARENA:COPY true ;

\ .NET's GetValue answers a REG_DWORD as an int only at
\ four bytes, and any other length as a long or bytes.
: READ-DWORD ( key str ^VEC:vector<u8> -- n bool )
   {: k:key name:str data:^ :}
   k name data [: REG-DWORD = ;] LOAD nip
   0= if 0 false exit then
   data VEC:COUNT 4 <> if 0 false exit then
   data VEC:BYTES STR:DATA LE:S32@ true ;

public

\ The value the text names, an empty text naming the key's
\ default value, in the arena, and true when it is REG_SZ or
\ REG_EXPAND_SZ; false when it is missing or of another
\ type, or the key was deleted after it opened.
: TEXT ( ^ARENA:arena key str -- str bool )
   {: a:^ k:key name:str :}
   HEAP:ALLOCATOR VALUE-BYTES [type] u8 VEC:NEW-N
   {: data:^ :}
   [: a k name data READ-TEXT ;]
   [: data VEC:DELETE ;] finally ;

\ The REG_BINARY value the text names, its bytes in the
\ arena, and true; false as TEXT answers it.
: BINARY ( ^ARENA:arena key str -- str bool )
   {: a:^ k:key name:str :}
   HEAP:ALLOCATOR VALUE-BYTES [type] u8 VEC:NEW-N
   {: data:^ :}
   [: a k name data READ-BINARY ;]
   [: data VEC:DELETE ;] finally ;

\ The REG_DWORD value the text names as a signed 32-bit
\ number, and true; false as TEXT answers it, and for a
\ REG_DWORD that is not four bytes.
: DWORD ( key str -- n bool )
   {: k:key name:str :}
   HEAP:ALLOCATOR VALUE-BYTES [type] u8 VEC:NEW-N
   {: data:^ :}
   [: k name data READ-DWORD ;]
   [: data VEC:DELETE ;] finally ;

;package
