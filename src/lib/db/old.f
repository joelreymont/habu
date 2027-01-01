\ old.f - a store of the page form before (VERSION), read to be carried into a
\ new one: DB:OLD-SNAPSHOT opens it, OLD-EACH visits every key with its cell or
\ its body's position, as DB:RANGE, SEEK and GET find some, and OLD-READ-BODY
\ and OLD-BODY-CHUNKS read the bodies, which DB's own body words and VERIFY
\ refuse. A change of the page form replaces this file.
\
\ Its body page is one slot: a tree page's head, its count the bytes of data,
\ up to ROOM, then the data and the check in the last word. A position is the
\ page's id times PAGE-BYTES plus an offset into the page past its head. A body
\ is a header there, whole in that page, then its bytes, which run on through
\ the pages with the next ids, each full but the last.
\
\ Keys in order are pages in no order until a collection has laid them so, and
\ a page not in memory costs the disk a read. A walk of a store that memory
\ holds is best after one read of its pages file from start to end.
require src/lib/db.f
require src/lib/error.f
require src/lib/le.f
require src/lib/reason.f
require src/lib/string.f

package DB
private
package OLD
PAGE-BYTES ENTRY-OFF - 8 - constant ROOM
\ A body page's level says how its headers hold owner, kind and length: a cell
\ each, or as UINT@ reads them.
HEIGHT-LIMIT constant CELLS-LEVEL
HEIGHT-LIMIT 1+ constant PACKED-LEVEL
3 cells constant CELLS-HEADER

\ Only COMPACT-RECORD-VERSION's root has packed pages.
: BODY-LEVEL? ( n -- bool ) {: level:n :}
   level CELLS-LEVEL =
   level PACKED-LEVEL = ROOT-VERSION @ COMPACT-RECORD-VERSION = and or ;
\ The map's kind of a body page checked here, not the one DB's body words read
\ unchecked.
TREE-KIND 1+ constant OLD-KIND
\ The committed body page id, checked once, then answered from the map; read
\ into a writer's buffer, since DB's own words trust the page BODY-IN holds.
: PAGE ( n -- ^u8 ) {: id:n :}
   id 0 <= id COMMITTED-END @ >= or if
      id s" its id lies outside the store's pages before the root" PAGE-REASON E-CORRUPT REASON:STOP
   then
   id id KIND OLD-KIND = if id MAPPED exit then
   BODY-OUT {: buf:^ :}  id buf READ-SEALED
   buf LEVEL@ HEIGHT-LIMIT >= if id id OLD-KIND KIND! then buf ;
\ Page id's first byte, its bytes past the head and its level.
: DATA-OF ( n -- ^u8 n n )
   PAGE {: p:^ :} p COUNT@ {: used:n :} p LEVEL@ {: level:n :}
   level BODY-LEVEL? 0= used 0= or used ROOM > or if
      p 24 + LE:U64@ s" its level or count is not a body page's" PAGE-REASON E-CORRUPT REASON:STOP
   then
   p ENTRY-OFF + used level ;
\ The header at h, room bytes before its page's data ends: owner, kind, length
\ and its own bytes, in cells or packed. CELLS@ takes the page's id too.
: CELLS@ ( n ^u8 n -- n n n n ) {: id:n h:^ room:n :}
   room CELLS-HEADER < if
      id s" a body's header runs past its data" PAGE-REASON E-CORRUPT REASON:STOP
   then
   h LE:U64@ h 8 + LE:U64@ h 16 + LE:U64@ CELLS-HEADER ;
: PACKED@ ( ^u8 n -- n n n n ) {: h:^ room:n :}
   h room UINT@ {: a:n :}
   h a + room a - UINT@ a + {: b:n :}
   h b + room b - UINT@ b + ;
public
\ The body of key at pos: its kind, its length, its first byte's offset in its
\ page's data and its pages' level.
: HEAD ( n n -- n n n n ) {: key:n pos:n :}
   OLD-READ? 0= if E-STATE throw then
   VIEW 2drop key pos BODY-ENTRY? 0= if
      s" a body's key or position is not a body entry" FILE-REASON E-CORRUPT REASON:STOP
   then
   pos PAGE-BYTES /mod {: off:n id:n :}
   id DATA-OF {: p:^ used:n level:n :}
   used off <= if
      id s" a body's position lies past its data" PAGE-REASON E-CORRUPT REASON:STOP
   then
   p off + used off - {: h:^ room:n :}
   level CELLS-LEVEL = if id h room CELLS@ else h room PACKED@ then
   {: owner:n kind:n size:n header:n :}
   owner key <> kind 0 <= or size 0< or if
      id s" a body's owner, kind or size is wrong" PAGE-REASON E-CORRUPT REASON:STOP
   then
   off header + {: start:n :}
   size used start - > if
      COMMITTED-END @ 1- id - ROOM * used start - + size <
      used ROOM <> or if
         id s" a body runs on from it, but it is not full or too few pages follow" PAGE-REASON E-CORRUPT REASON:STOP
      then
   then
   kind size start level ;
\ Visits in order the pieces of a body whose HEAD answered size, start, level.
: CHUNKS ( R n n n n [ R str -- R ] -- R )
   {: pos:n size:n start:n level:n visit :}
   pos PAGE-BYTES / start size
   begin dup 0 > while {: id:n off:n left:n :}
      id DATA-OF {: p:^ used:n found:n :}
      found level <> if
         id s" its level is not its body's first page's" PAGE-REASON E-CORRUPT REASON:STOP
      then
      used off - left min {: take:n :}
      take 0< take left < used ROOM <> and or if
         id s" it ends before its part of a body does" PAGE-REASON E-CORRUPT REASON:STOP
      then
      take 0<> if p off + take >str visit execute then
      id 1+ 0 left take -
   repeat 2drop drop ;
\ E-FORMAT unless the root just opened, still in frame 0, is of VERSION.
: ROOT-FORM ( -- )
   0 FRAME 8 + LE:U64@ VERSION = if exit then
   REASON:OPEN s" the store whose root record is " REASON:APPEND ROOT$ REASON:APPEND
   ROOT-VERSION @ FORM? if s"  is of this Habu's own page form: read it with DB:SNAPSHOT"
   else s"  is of a page form this Habu does not read: open it with the release that wrote it" then
   REASON:APPEND E-FORMAT REASON:STOP ;
;package

public
\ DB:SNAPSHOT for a store of the form before and no other: body runs with the
\ selected root's snapshot open, to read only.
: OLD-SNAPSHOT ( R ^session [ R -- S ] -- S ) {: st:^ body :}
   st SESSION-STORAGE @
   [: [: 1 OLD? ! st OPEN-SNAPSHOT OLD:ROOT-FORM body execute ;]
      [: 0 OLD? ! LIVE? @ 0<> if CLOSE then ;] finally ;]
   WITH-HANDLE ;
\ In OLD-SNAPSHOT, visits every key in order, the smallest and largest n
\ included, with its value and whether that is a body's position, else it is a
\ cell. The store itself tells: one that holds bodies has a cell of 0 or less
\ at each key above 0 (PUT), one that holds none has cells alone. A visit may
\ read the body, not find other keys.
: OLD-EACH ( R [ R n n bool -- R ] -- R ) {: visit :}
   OLD-READ? 0= if E-STATE throw then
   $8000000000000000 $7FFFFFFFFFFFFFFF [: 2dup BODY-ENTRY? visit execute ;] RANGE
   \ RANGE stops before its high key.
   $7FFFFFFFFFFFFFFF GET if
      $7FFFFFFFFFFFFFFF swap 2dup BODY-ENTRY? visit execute
   else drop then ;
\ In OLD-SNAPSHOT, the kind and length of the body of key at pos, the value the
\ key holds; its bytes are at dst if cap is at least its length.
: OLD-READ-BODY ( n n ^u8 n -- n n ) {: key:n pos:n dst:^ cap:n :}
   key pos OLD:HEAD {: kind:n size:n start:n level:n :}
   size cap <= if 0 pos size start level [: dst READ-PART ;] OLD:CHUNKS drop then
   kind size ;
\ In OLD-SNAPSHOT, visits the bytes of the body of key at pos in order, in
\ strings lent until the next read, as DB:BODY-RANGE does.
: OLD-BODY-CHUNKS ( R n n [ R str -- R ] -- R ) {: key:n pos:n visit :}
   key pos OLD:HEAD {: kind:n size:n start:n level:n :}
   pos size start level visit OLD:CHUNKS ;
;package
