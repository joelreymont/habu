\ process-env.f - checked argv/env process helpers and PATH lookup. The prepared
\ environment and the inherited defaults are tables of entry addresses plus entry
\ bytes in chunks of max(entry size, $1000), grown without a ceiling.
\ A RUN-* word's ms bounds its child from the child's start (src/lib/process.f
\ "CAPTURE").
\ STORAGE CLASS. PROCESS-WIDE: both tables are one set for the image, held by
\ the task preparing a spawn until the spawn resets them; a reset keeps the
\ storage. It is scratch, so a build leaves it out. An owned CMD run reads only
\ the defaults.
\ On Windows PATH splits on each `;` outside a pair of `"`, an empty entry is
\ skipped, an entry's enclosing pair of `"` is dropped, and a name with a drive
\ is a path. Only a name whose last component holds a `.` is tried as given,
\ then each candidate with `.com` and `.exe`: Windows marks no file executable,
\ and SPAWN names the program to CreateProcessW, which appends no extension.

\ An entry's bytes never move once added: process-command.f INHERIT-Z holds them
\ from PREPARE to spawn.

require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/memory.f
require src/lib/span.f
require src/lib/vector.f
require src/lib/ffi-abi.f
require src/lib/fs.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/adt/option.f
require src/lib/adt/result.f
require src/lib/process-chunks.f
require src/lib/spawn.f
require src/lib/reason.f

61 constant PROC-ENV-EQUAL
HB-TARGET-WINDOWS? [if] 59 constant PROC-PATH-SEP [then]
HB-TARGET-WINDOWS? 0= [if] 58 constant PROC-PATH-SEP [then]
SCRATCH-VARIABLE PROC-ENV-N
SCRATCH-VARIABLE PROC-ENV-I
SCRATCH-VARIABLE PROC-PATH-I
SCRATCH-VARIABLE PROC-ENV-DEF-N

package PROC-ENV-TABLES
private

DYNAMIC-BUFFER TABLE ^u8
DYNAMIC-BUFFER CHUNKS SPAN:span<u8>
create CONTROL PROC-CHUNKS:CONTROL-CELLS cells SCRATCH-ALLOT
DYNAMIC-BUFFER DEF-TABLE ^u8
DYNAMIC-BUFFER DEF-CHUNKS SPAN:span<u8>
create DEF-CONTROL PROC-CHUNKS:CONTROL-CELLS cells SCRATCH-ALLOT

public

: SLOT ( idx -- ^^u8 )
   {: idx :}
   idx IDX>N 0 < if E-PROC-ENV throw then
   idx IDX>N 1+ TABLE-RESERVE
   idx IDX>N TABLE ;

: DEF-SLOT ( idx -- ^^u8 )
   {: idx :}
   idx IDX>N 0 < if E-PROC-ENV throw then
   idx IDX>N 1+ DEF-TABLE-RESERVE
   idx IDX>N DEF-TABLE ;

: BYTES ( n -- ^u8 )
   CONTROL [: drop CHUNKS ;] [: drop CHUNKS-RESERVE ;] PROC-CHUNKS:ROOM ;

: DEF-BYTES ( n -- ^u8 )
   DEF-CONTROL [: drop DEF-CHUNKS ;] [: drop DEF-CHUNKS-RESERVE ;] PROC-CHUNKS:ROOM ;

: REWIND ( -- )
   CONTROL PROC-CHUNKS:REWIND ;

: DEF-REWIND ( -- )
   DEF-CONTROL PROC-CHUNKS:REWIND ;

;package

: PROC-ENV-TRUE ( -- bool )
   0 0= ;

: PROC-ENV-FALSE ( -- bool )
   0 0= 0= ;

package PROC-RAW
public

: SPAWN-ARGV-ENV ( ^u8 ^a ^a fd fd fd -- pid )
   {: pathz:^ argv:^ envp:^ infd outfd errfd :}
   pathz dup ZLEN >str PROCESS:NEW PROCESS:HERMETIC
   argv STRINGS PROCESS:ARGV
   envp STRINGS PROCESS:ENVP
   infd outfd errfd LAUNCH ;

: SPAWN-ARGV-ENV-CWD ( ^u8 ^a ^a ^u8 fd fd fd -- pid )
   {: pathz:^ argv:^ envp:^ cwdz:^ infd outfd errfd :}
   pathz dup ZLEN >str PROCESS:NEW PROCESS:HERMETIC
   argv STRINGS PROCESS:ARGV
   envp STRINGS PROCESS:ENVP
   cwdz dup ZLEN >str PROCESS:CWD
   infd outfd errfd LAUNCH ;

;package

: PROC-ENV-RESET ( -- )
   0 >COUNT PROC-ENV-N !
   PROC-ENV-TABLES:REWIND ;

: PROC-ENV-DEFAULT-RESET ( -- )
   0 >COUNT PROC-ENV-DEF-N !
   PROC-ENV-TABLES:DEF-REWIND ;

: PROC-ENV-SLOT ( idx -- ^^u8 )
   PROC-ENV-TABLES:SLOT ;

: PROC-ENV-DEF-SLOT ( idx -- ^^u8 )
   PROC-ENV-TABLES:DEF-SLOT ;

\ Held at the maximum cell instead of wrapping: nothing bounds a string's
\ length, and a plain sum near that maximum would come back small. Both
\ operands are nonnegative.
: PROC-ENV-NEED ( n n -- n ) {: used:n u :}
   u MEM-MAX-N used - >= if MEM-MAX-N exit then
   used u + 1 + ;

\ The size of one name=value entry and its terminator, each length rejected when
\ negative before it is summed and the sum rejected when it would not fit a
\ cell. Every entry writer checks it before a byte of the name is read.
: PROC-ENV-ENTRY-NEED ( n n -- n ) {: nameu valu :}
   nameu 0 < if E-PROC-ENV throw then
   valu 0 < if E-PROC-ENV throw then
   0 nameu PROC-ENV-NEED valu PROC-ENV-NEED {: need:n :}
   need MEM-MAX-N >= if E-PROC-ENV throw then
   need ;

\ An entry's name runs to its first `=` after byte 0, as Windows reads it: its
\ hidden entries such as `=C:=C:\dir` name a drive's directory.
: PROC-ENV-HAS-EQUAL? ( str -- bool ) {: s:str :}
   1 begin dup s STR:LEN < while
      dup s STR:DATA + c@ PROC-ENV-EQUAL = if drop PROC-ENV-TRUE exit then
      1+
   repeat drop PROC-ENV-FALSE ;


\ A name is rejected empty or holding `=` or NUL: every reader of an entry stops at
\ its first NUL, so a NUL would make a shorter name of it.
: PROC-ENV-CHECK-NAME ( str -- )
   {: s:str :}
   s STR:LEN 0 <= if E-PROC-ENV throw then
   0 begin dup s STR:LEN < while
      dup s STR:DATA + c@ dup PROC-ENV-EQUAL = swap 0= or if E-PROC-ENV throw then
      1+
   repeat drop ;


: PROC-ENV-CHECK-ENTRY ( str -- ) {: s:str :}
   s STR:LEN 0 <= if E-PROC-ENV throw then
   s PROC-ENV-HAS-EQUAL? 0= if E-PROC-ENV throw then ;

\ The size is checked before the entry is read: a length past it is rejected
\ unread, never scanned for its `=`.
: PROC-ENV-STORE-Z ( str -- ^u8 ) {: s:str :}
   s STR:LEN 0 < if E-PROC-ENV throw then
   0 s STR:LEN PROC-ENV-NEED {: need:n :}
   need MEM-MAX-N >= if E-PROC-ENV throw then
   s PROC-ENV-CHECK-ENTRY
   s need PROC-ENV-TABLES:BYTES need >LEN PROCESS:ZCOPY ;

: PROC-ENV-INSTALL-Z ( ^u8 -- )
   PROC-ENV-N @ COUNT>N >IDX PROC-ENV-SLOT !
   PROC-ENV-N @ COUNT>N 1+ >COUNT PROC-ENV-N ! ;

: PROC-ENV-DEF-INSTALL-Z ( ^u8 -- )
   PROC-ENV-DEF-N @ COUNT>N >IDX PROC-ENV-DEF-SLOT !
   PROC-ENV-DEF-N @ COUNT>N 1+ >COUNT PROC-ENV-DEF-N ! ;

: PROC-ENV-ENTRY+ ( str -- )
   PROC-ENV-STORE-Z PROC-ENV-INSTALL-Z ;

: PROC-ENV-NAME-LEN ( str -- n ) {: s:str :}
   1 s STR:LEN min begin dup s STR:LEN < while
      dup s STR:DATA + c@ PROC-ENV-EQUAL = if exit then
      1+
   repeat ;

: PROC-ENV-SAME-NAME? ( str str -- bool ) {: s:str t:str :}
   s PROC-ENV-NAME-LEN {: au :}
   t PROC-ENV-NAME-LEN {: bv :}
   au bv <> if PROC-ENV-FALSE exit then
   s STR:DATA au >str t STR:DATA bv >str STR:= ;

: PROC-ENV-VEC-NAME? ( n str ^^u8 -- bool ) {: i:n s:str tab:^ :}
   i cells tab + @ {: z:^ :}
   s z z ZLEN >str PROC-ENV-SAME-NAME? ;

: PROC-ENV-VEC-NAME-IDX ( str ^^u8 n -- n ) {: s:str tab:^ entries:n :}
   0 begin dup entries < while
      dup s tab PROC-ENV-VEC-NAME? if exit then
      1+
   repeat drop -1 ;

: PROC-ENV-VEC-HAS-NAME? ( str ^^u8 n -- bool )
   PROC-ENV-VEC-NAME-IDX 0 >= ;

: PROC-ENV-NAME-IDX ( str -- n ) {: s:str :}
   s 0 >IDX PROC-ENV-SLOT PROC-ENV-N @ COUNT>N PROC-ENV-VEC-NAME-IDX ;

: PROC-ENV-HAS-NAME? ( str -- bool )
   PROC-ENV-NAME-IDX 0 >= ;

: PROC-ENV-DEFAULT$? ( str -- str bool ) {: s:str :}
   0 >IDX begin dup IDX>N PROC-ENV-DEF-N @ COUNT>N < while
      dup PROC-ENV-I !
      PROC-ENV-I @ PROC-ENV-DEF-SLOT @ {: z:^ :}
      s z z ZLEN >str PROC-ENV-SAME-NAME? if
         drop
         z ZLEN {: zu:n :}
         z zu >str PROC-ENV-NAME-LEN {: nameu:n :}
         z nameu + 1 + zu nameu - 1 - >str
         PROC-ENV-TRUE
         exit
      then
      IDX>N 1+ >IDX
   repeat drop
   s" " PROC-ENV-FALSE ;

\ One name=value entry in the bytes BYTES answers for its size.
: PROC-ENV-ENTRY ( str str [ n -- ^u8 ] -- ^u8 )
   {: name:str val:str bytes :}
   name STR:LEN val STR:LEN PROC-ENV-ENTRY-NEED {: need:n :}
   name PROC-ENV-CHECK-NAME
   need bytes execute {: dst:^ :}
   val dst name STR:LEN + 1 +
   val STR:LEN FFI:CSTR-ROOM SPAN:MAKE FFI:CSTR drop
   name STR:DATA dst name STR:LEN BYTE-COPY
   PROC-ENV-EQUAL dst name STR:LEN + c!
   dst ;

: PROC-ENV-ENTRY-Z ( str str -- ^u8 )
   [: PROC-ENV-TABLES:BYTES ;] PROC-ENV-ENTRY ;

: PROC-ENV+ ( str str -- )
   PROC-ENV-ENTRY-Z PROC-ENV-INSTALL-Z ;

\ Exactly one entry for the name survives: an existing entry (one copied by
\ PROC-ENV-INHERIT-MISSING, say) is overwritten in place. PROC-ENV+ appends and
\ leaves duplicate keys to the child's getenv.
: PROC-ENV-SET ( str str -- ) {: name:str val:str :}
   name STR:LEN val STR:LEN PROC-ENV-ENTRY-NEED drop
   name PROC-ENV-NAME-IDX {: i:n :}
   i 0 < if name val PROC-ENV+ exit then
   name val PROC-ENV-ENTRY-Z i >IDX PROC-ENV-SLOT ! ;

: PROC-ENV-DEFAULT+ ( str str -- )
   [: PROC-ENV-TABLES:DEF-BYTES ;] PROC-ENV-ENTRY PROC-ENV-DEF-INSTALL-Z ;

\ The envp array the child receives ends at a null entry; the declared null
\ pointer spells it, because the table holds `^u8` and not a bare cell. The
\ base is fetched after the terminator is stored, which may move the table.
: PROC-ENV-PREPARE ( -- ^^u8 )
   NULL-PTR PROC-ENV-N @ COUNT>N >IDX PROC-ENV-SLOT !
   0 >IDX PROC-ENV-SLOT ;

: PROC-ENV-INHERIT-ONE ( idx -- idx ) {: idx :}
   idx IDX>N ENVP dup ZLEN >str {: z:str :}
   z PROC-ENV-CHECK-ENTRY
   z PROC-ENV-HAS-NAME? 0= if z PROC-ENV-ENTRY+ then
   idx IDX>N 1+ >IDX ;

: PROC-ENV-INHERIT-DEFAULT-ONE ( idx -- idx ) {: idx:idx :}
   idx PROC-ENV-DEF-SLOT @ dup ZLEN >str {: z:str :}
   z PROC-ENV-CHECK-ENTRY
   z PROC-ENV-HAS-NAME? 0= if z PROC-ENV-ENTRY+ then
   idx IDX>N 1+ >IDX ;

: PROC-ENV-INHERIT-DEFAULTS ( -- )
   0 >IDX begin dup IDX>N PROC-ENV-DEF-N @ COUNT>N < while
      PROC-ENV-INHERIT-DEFAULT-ONE
   repeat drop ;

: PROC-ENV-INHERIT-MISSING ( -- )
   PROC-ENV-INHERIT-DEFAULTS
   0 >IDX begin dup IDX>N ENVP 0= 0= while
      PROC-ENV-INHERIT-ONE
   repeat drop ;

: PROC-ARGV-ENV-RESET ( -- )
   PROC-ARGV-RESET
   PROC-ENV-RESET ;

: PROC-SPAWN-ARGV-ENV-IO ( str fd fd fd -- pid ) {: s:str infd outfd errfd :}
   [: s PROC-ARGV-PREPARE PROC-ENV-PREPARE infd outfd errfd
      PROC-RAW:SPAWN-ARGV-ENV ;]
   [: PROC-ARGV-ENV-RESET ;] finally ;

: PROC-RUN-ARGV-ENV-IO-RC ( str fd fd fd -- result<n,n> )
   PROC-SPAWN-ARGV-ENV-IO PROCESS:WAIT PROCESS:STATUS>RC PROCESS:RC>RESULT ;

: PROC-SPAWN-ARGV-ENV-CAPTURE ( ^u8 ^a ^a -- ) {: pathz:^ argv:^ envp:^ :}
   [: [: pathz argv envp PROCESS:CAPTURE-NULL-INPUT
         PROCESS:OUT-W @ >FD PROCESS:ERR-W @ >FD PROC-RAW:SPAWN-ARGV-ENV ;]
      [: PROC-ARGV-ENV-RESET ;] finally ;]
   PROCESS:CAPTURE-ADOPT-SPAWN ;

: PROC-SPAWN-ARGV-ENV-STDIN-CAPTURE ( ^u8 ^a ^a -- )
   {: pathz:^ argv:^ envp:^ :}
   [: [: pathz argv envp PROCESS:IN-R @ >FD
         PROCESS:OUT-W @ >FD PROCESS:ERR-W @ >FD PROC-RAW:SPAWN-ARGV-ENV ;]
      [: PROC-ARGV-ENV-RESET ;] finally ;]
   PROCESS:CAPTURE-ADOPT-SPAWN ;

: RUN-ARGV-ENV-CAPTURE ( str ^u8 len ^u8 len ms -- result<pcap:captured,pcap:failed> )
   {: path:str out:^ outcap err:^ errcap timeout :}
   [: path PROC-ARGV-CHECK-PATH
      outcap errcap PROCESS:CAPTURE-CHECK-CAPS
      path PROC-ARGV-PREPARE PROC-ENV-PREPARE
      timeout PROCESS:CAPTURE-BEGIN
      PROC-SPAWN-ARGV-ENV-CAPTURE ;]
   [: PROC-ARGV-ENV-RESET ;] finally
   out outcap err errcap PROCESS:RUN-CAPTURE-LOOP
   PROCESS:CAPTURE-FINISH-RC ;

: RUN-ARGV-ENV-CAPTURE-OUTCOME ( str ^u8 len ^u8 len ms -- len len PROCESS:ending )
   {: path:str out:^ outcap err:^ errcap timeout :}
   [: path PROC-ARGV-CHECK-PATH
      outcap errcap PROCESS:CAPTURE-CHECK-CAPS
      path PROC-ARGV-PREPARE PROC-ENV-PREPARE
      timeout PROCESS:CAPTURE-BEGIN
      PROC-SPAWN-ARGV-ENV-CAPTURE ;]
   [: PROC-ARGV-ENV-RESET ;] finally
   out outcap err errcap PROCESS:RUN-CAPTURE-ENDING-LOOP
   PROCESS:CAPTURE-FINISH-ENDING ;

: RUN-ARGV-ENV-STDIN-CAPTURE ( str str ^u8 len ^u8 len ms -- result<pcap:captured,pcap:failed> )
   {: path:str in:str out:^ outcap err:^ errcap timeout :}
   [: path PROC-ARGV-CHECK-PATH
      in STR:LEN PROCESS:CAPTURE-CHECK-STDIN
      outcap errcap PROCESS:CAPTURE-CHECK-CAPS
      path PROC-ARGV-PREPARE PROC-ENV-PREPARE
      timeout PROCESS:STDIN-CAPTURE-BEGIN
      PROC-SPAWN-ARGV-ENV-STDIN-CAPTURE ;]
   [: PROC-ARGV-ENV-RESET ;] finally
   in out outcap err errcap PROCESS:RUN-STDIN-CAPTURE-LOOP
   PROCESS:CAPTURE-FINISH-RC ;

: RUN-ARGV-ENV-STDIN-CAPTURE-OUTCOME ( str str ^u8 len ^u8 len ms -- len len PROCESS:ending )
   {: path:str in:str out:^ outcap err:^ errcap timeout :}
   [: path PROC-ARGV-CHECK-PATH
      in STR:LEN PROCESS:CAPTURE-CHECK-STDIN
      outcap errcap PROCESS:CAPTURE-CHECK-CAPS
      path PROC-ARGV-PREPARE PROC-ENV-PREPARE
      timeout PROCESS:STDIN-CAPTURE-BEGIN
      PROC-SPAWN-ARGV-ENV-STDIN-CAPTURE ;]
   [: PROC-ARGV-ENV-RESET ;] finally
   in out outcap err errcap
   PROCESS:RUN-STDIN-CAPTURE-ENDING-LOOP
   PROCESS:CAPTURE-FINISH-ENDING ;

\ The child's stdout goes to storage that grows to what it writes: SINK makes
\ room and answers the first byte (src/lib/process.f). The length answered is
\ what the child wrote.
: RUN-ARGV-ENV-STDIN-GROWING-CAPTURE-OUTCOME ( str str [ n -- ^u8 ] ^u8 len ms -- len len PROCESS:ending )
   {: path:str in:str sink err:^ errcap timeout :}
   [: path PROC-ARGV-CHECK-PATH
      in STR:LEN PROCESS:CAPTURE-CHECK-STDIN
      errcap PROCESS:CAPTURE-CHECK-CAP
      path PROC-ARGV-PREPARE PROC-ENV-PREPARE
      timeout PROCESS:STDIN-CAPTURE-BEGIN
      PROC-SPAWN-ARGV-ENV-STDIN-CAPTURE ;]
   [: PROC-ARGV-ENV-RESET ;] finally
   in sink err errcap PROCESS:RUN-STDIN-GROWING-CAPTURE-ENDING-LOOP
   PROCESS:CAPTURE-FINISH-ENDING ;

\ Both streams use independent caller-owned growing storage. Sinks have the
\ same contract as the stdout sink above; their buffers stay with the caller
\ on every outcome, including a timeout or a nonzero child completion.
: RUN-ARGV-ENV-STDIN-GROWING-BOTH-CAPTURE-OUTCOME ( str str [ n -- ^u8 ] [ n -- ^u8 ] ms -- len len PROCESS:ending )
   {: path:str in:str out err timeout :}
   [: path PROC-ARGV-CHECK-PATH
      in STR:LEN PROCESS:CAPTURE-CHECK-STDIN
      path PROC-ARGV-PREPARE PROC-ENV-PREPARE
      timeout PROCESS:STDIN-CAPTURE-BEGIN
      PROC-SPAWN-ARGV-ENV-STDIN-CAPTURE ;]
   [: PROC-ARGV-ENV-RESET ;] finally
   in out err PROCESS:RUN-STDIN-GROWING-BOTH-CAPTURE-ENDING-LOOP
   PROCESS:CAPTURE-FINISH-ENDING ;

: PROC-PATH-NAME? ( str -- bool ) {: s:str :}
   s PATH-ROOT-END 0 > if PROC-ENV-TRUE exit then
   0 begin dup s STR:LEN < while
      dup s STR:DATA + c@ PATH-SEP? if drop PROC-ENV-TRUE exit then
      1+
   repeat drop PROC-ENV-FALSE ;

\ A directory passes FS:EXECUTABLE? (an execute bit on POSIX, existence on
\ Windows), but exec skips it.
: PROC-EXECUTABLE? ( str -- bool ) {: s:str :}
   s FS:FILE? if s FS:EXECUTABLE? exit then
   PROC-ENV-FALSE ;

\ s is a name PROC-EXECUTABLE? accepted: at most PATH-CAP bytes, so it fits dst.
: PROC-COPY-PATH ( str ^u8 -- n ) {: s:str dst:^ :}
   s STR:DATA dst s STR:LEN BYTE-COPY
   s STR:LEN ;

: PROC-AS-GIVEN? ( str -- bool ) {: cmd:str :}
   HB-TARGET-WINDOWS? 0= if PROC-ENV-TRUE exit then
   cmd FS:BASENAME [char] . STR:INDEX-OF MATCH option
     none OF PROC-ENV-FALSE ENDOF
     some OF drop PROC-ENV-TRUE ENDOF
   ;MATCH ;

: PROC-PATH-DIR ( str -- str ) {: seg:str :}
   seg STR:LEN 0= if s" ." exit then
   HB-TARGET-WINDOWS? 0= if seg exit then
   seg STR:LEN 3 < if seg exit then
   seg STR:DATA c@ [char] " <> if seg exit then
   seg STR:DATA seg STR:LEN 1- + c@ [char] " <> if seg exit then
   seg STR:DATA 1+ seg STR:LEN 2 - >str ;

\ An entry too long to join is skipped and the search goes on.
: PROC-JOIN-PATH-SEG ( str str ^u8 -- option<n> )
   {: dir:str cmd:str dst:^ :}
   dir cmd STR:LEN FS:JOIN-LEN PATH-CAP > if OPTION:NONE exit then
   dir cmd dst FS:JOIN-PATH OPTION:SOME ;

: PROC-TRY-EXT ( str str ^u8 -- option<n> ) {: base:str ext:str dst:^ :}
   base STR:LEN ext STR:LEN + {: m :}
   m PATH-CAP > if OPTION:NONE exit then
   base STR:DATA dst base STR:LEN BYTE-COPY
   ext STR:DATA dst base STR:LEN + ext STR:LEN BYTE-COPY
   dst m >str PROC-EXECUTABLE? if m OPTION:SOME exit then
   OPTION:NONE ;

: PROC-TRY-EXTS ( str ^u8 -- option<n> ) {: base:str dst:^ :}
   base s" .com" dst PROC-TRY-EXT MATCH option
     none OF ENDOF
     some OF OPTION:SOME exit ENDOF
   ;MATCH
   base s" .exe" dst PROC-TRY-EXT ;

: PROC-TRY-PATH-SEG ( str str ^u8 -- option<n> )
   {: seg:str cmd:str dst:^ :}
   HB-TARGET-WINDOWS? seg STR:LEN 0= and if OPTION:NONE exit then
   seg PROC-PATH-DIR cmd dst PROC-JOIN-PATH-SEG MATCH option
     none OF OPTION:NONE exit ENDOF
     some OF ENDOF
   ;MATCH {: gotu :}
   cmd PROC-AS-GIVEN? if
      dst gotu >str PROC-EXECUTABLE? if gotu OPTION:SOME exit then
   then
   HB-TARGET-WINDOWS? if dst gotu >str dst PROC-TRY-EXTS exit then
   OPTION:NONE ;

\ The index of the `;` that ends the entry at i, or s's length.
: PROC-PATH-END ( str n -- n ) {: s:str i :}
   PROC-ENV-FALSE i begin dup s STR:LEN < while
      dup s STR:DATA + c@ [char] " = if swap 0= swap then
      over 0= over s STR:DATA + c@ PROC-PATH-SEP = and if nip exit then
      1+
   repeat nip ;

: PROC-PATH-NEXT ( str n -- str n bool ) {: path:str i :}
   HB-TARGET-WINDOWS? 0= if path PROC-PATH-SEP i STR:SPLIT-NEXT exit then
   i path STR:LEN > if path STR:DATA 0 >str i PROC-ENV-FALSE exit then
   path i PROC-PATH-END {: e :}
   path STR:DATA i + e i - >str e 1+ PROC-ENV-TRUE ;

: FIND-EXECUTABLE-IN-PATH ( str str ^u8 -- option<n> )   \ SOME resolved length in dst, else NONE
   {: cmd:str path:str dst:^ :}
   cmd PROC-PATH-NAME? if
      cmd PROC-AS-GIVEN? if
         cmd PROC-EXECUTABLE? if cmd dst PROC-COPY-PATH OPTION:SOME exit then
      then
      HB-TARGET-WINDOWS? if cmd dst PROC-TRY-EXTS exit then
      OPTION:NONE exit
   then
   0 >OFF PROC-PATH-I !
   begin path PROC-PATH-I @ OFF>N PROC-PATH-NEXT
   while
      >OFF PROC-PATH-I !
      cmd dst PROC-TRY-PATH-SEG MATCH option
        none OF ENDOF
        some OF OPTION:SOME exit ENDOF
      ;MATCH
   repeat
   drop drop OPTION:NONE ;

: FIND-EXECUTABLE ( str ^u8 -- option<n> ) {: cmd:str dst:^ :}
   s" PATH" GETENV drop {: path:str :}
   path STR:LEN 0= cmd PROC-PATH-NAME? 0= and if OPTION:NONE exit then
   cmd path dst FIND-EXECUTABLE-IN-PATH ;

: RESOLVE-EXECUTABLE ( str ^u8 -- n ) {: cmd:str dst:^ :}
   cmd dst FIND-EXECUTABLE MATCH option
     none OF ENDOF
     some OF exit ENDOF
   ;MATCH
   s" PATH" GETENV drop STR:LEN 0= {: unset:bool :}
   REASON:OPEN
   cmd PROC-PATH-NAME? if
      cmd false REASON:QUOTE  s"  names no executable" REASON:APPEND
   else unset if
      s" cannot look up " REASON:APPEND  cmd false REASON:QUOTE
      s" : PATH is empty or unset" REASON:APPEND
   else
      s" no executable " REASON:APPEND  cmd false REASON:QUOTE
      s"  on PATH" REASON:APPEND
   then then
   E-PROC-PATH REASON:STOP ;

\ RESOLVE-EXECUTABLE's path appended to the vector; a rejection leaves it as it was.
: RESOLVE-EXECUTABLE+ ( str ^VEC:vector<u8> -- )
   {: cmd:str v:^ :}
   v VEC:COUNT {: old:n :}
   v PATH-CAP VEC:EXTEND SPAN:$ STR:DATA {: dst :}
   [: cmd dst RESOLVE-EXECUTABLE old + v swap VEC:RESIZE-N ;] catch {: code:n :}
   code 0<> if v old VEC:RESIZE-N code throw then ;
