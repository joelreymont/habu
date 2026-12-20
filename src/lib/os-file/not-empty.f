\ os-file/not-empty.f - what a folder Windows would not remove as not empty
\ still holds, package OS-FILE-NOT-EMPTY, for REMOVE-TREE's ENOTEMPTY reason
\ (src/lib/fs-mutate.f RMDIR-AT).
\ EVIDENCE first reads the failure's NTSTATUS (RtlGetLastNtStatus, which any
\ later failing call would overwrite) and the time, then lists the folder
\ afresh and opens each entry still listed for FILE_READ_ATTRIBUTES only, with
\ all sharing, and closes it. An entry is
\ a late creator when created after REMOVE-TREE began listing the folder,
\ delete pending when its open answers STATUS_DELETE_PENDING, else skipped; one
\ last written after the listing began is also a late writer. A name
\ REMOVE-TREE lists while it is delete pending stops it at its stat with
\ EACCES, never ENOTEMPTY. Times are UTC milliseconds since 1970. NTFS stamps
\ a file from the system clock's tick, which may trail the precise clock
\ REMOVE-TREE reads by up to a tick, so an entry made within a tick after the
\ listing began can read as skipped.
\ An open for FILE_READ_ATTRIBUTES alone is outside NTFS's share-access check,
\ so no holder makes it fail: a hold on an entry REMOVE-TREE removes ends as
\ EACCES at its DELETE open, never ENOTEMPTY. Attributes and times are the
\ folder index's copy, which Windows documents may lag the file's own, so a
\ writer still holding its file can read as no late writer.
\ STORAGE CLASS. CALLER-OWNED: the text buffer. TASK-LOCAL: the listing, the
\ open's buffers and the line, in one MEM:WITH-BYTES scope each EVIDENCE opens
\ and leaves.

HB-TARGET-WINDOWS? ?TARGET
require src/lib/ffi-abi.f
require src/lib/fmt.f
require src/lib/le.f
require src/lib/memory.f
require src/lib/os-file.f

package OS-FILE-NOT-EMPTY
private

LIBRARY KERNEL32.dll
FUNCTION: LIST-INFO GetFileInformationByHandleEx ( n n ^u8 n -- i32 )
   READ-ONLY
;FUNCTION
FUNCTION: CLOSE-HANDLE CloseHandle ( n -- i32 ) ;FUNCTION

LIBRARY ntdll.dll
FUNCTION: CREATE-RELATIVE NtCreateFile ( ^u8 n ^u8 ^u8 n n n n n n n -- i32 )
;FUNCTION
FUNCTION: LAST-STATUS RtlGetLastNtStatus ( -- i32 ) READ-ONLY ;FUNCTION

\ FILE_ID_BOTH_DIR_INFO (winbase.h): the next record's offset, 0 on the last;
\ the name is FileNameLength bytes of UTF-16 with no NUL.
10 constant ID-BOTH-DIR-INFO
18 constant NO-MORE-FILES               \ ERROR_NO_MORE_FILES
0 constant NEXT-OFF
8 constant CREATED-OFF
24 constant WRITTEN-OFF
56 constant ATTRS-OFF
60 constant NAME-BYTES-OFF
104 constant NAME-OFF

\ NtCreateFile's OBJECT_ATTRIBUTES and its fields, FILE_READ_ATTRIBUTES,
\ FILE_SHARE_READ|WRITE|DELETE, FILE_OPEN and FILE_OPEN_REPARSE_POINT.
48 constant OBJECT-BYTES
8 constant OBJECT-ROOT
16 constant OBJECT-NAME
24 constant OBJECT-ATTRS
$40 constant CASE-INSENSITIVE           \ OBJ_CASE_INSENSITIVE
$80 constant READ-ATTRIBUTES
7 constant SHARE-ALL
1 constant FILE-OPEN
$00200000 constant OPEN-REPARSE
$C0000056 constant DELETE-PENDING       \ STATUS_DELETE_PENDING

\ The work buffer: the listing, OBJECT_ATTRIBUTES, the UNICODE_STRING naming
\ the entry, the IO_STATUS_BLOCK, the handle NtCreateFile answers, then one line.
\ A record of 255 units takes 614 bytes, so the listing holds the longest.
16384 constant LIST-BYTES
LIST-BYTES constant OBJECT-AT
OBJECT-AT OBJECT-BYTES + constant NAME-STR-AT
NAME-STR-AT 16 + constant IOSB-AT
IOSB-AT 16 + constant HANDLE-AT
HANDLE-AT 8 + constant LINE-AT
\ A name of 255 units is at most 765 bytes of WTF-8, its fields under 140.
1024 constant LINE-CAP
LINE-AT LINE-CAP + constant WORK-BYTES
\ Kept free after the lines for "; and N more" and the listing's error.
72 constant TAIL-ROOM

\ A FILETIME counts 100 ns ticks from 1601.
116444736000000000 constant EPOCH-TICKS

: FT>MS ( n -- n ) EPOCH-TICKS - 10000 / ;
: NS>MS ( n -- n ) 1000000 / ;

\ The text is written as buf, its length and its cap: each word below takes
\ and answers the three, writing what fits.
: PUT ( ^u8 n n str -- ^u8 n n ) {: buf:^ len cap text:str :}
   text STR:LEN cap len - min 0 max {: k :}
   k 0 ?do text STR:DATA i + c@ buf len i + + c! loop
   buf len k + cap ;

: DEC ( ^u8 n n n -- ^u8 n n ) FMT:INT$ PUT ;

\ v's low 32 bits as 0x and 8 hex digits.
: HEX ( ^u8 n n n -- ^u8 n n ) {: buf:^ len cap v :}
   buf len cap s" 0x" PUT v $FFFFFFFF and 8 FMT:HEX-WIDTH$ PUT ;

: LEN ( ^u8 n n -- n ) {: buf:^ len cap :} len ;

\ The record info's name as WTF-8, `?` when it does not fit.
: NAME ( ^u8 n n ^u8 -- ^u8 n n ) {: buf:^ len cap info:^ :}
   info NAME-OFF + info NAME-BYTES-OFF + LE:U32@ 2 /
   buf len + cap len - OS-FILE:WIDE> {: k :}
   k 0 < if buf len cap s" ?" PUT exit then
   buf len k + cap ;

\ Whether the record info is `.` or `..`.
: DOTS? ( ^u8 -- bool ) {: info:^ :}
   info NAME-BYTES-OFF + LE:U32@ 2 / {: units :}
   info NAME-OFF + {: w:^ :}
   units 1 = if w LE:U16@ [char] . = exit then
   units 2 = if w LE:U16@ [char] . =  w 2 + LE:U16@ [char] . = and exit then
   false ;

\ The entry the record info names under the folder h, opened for
\ FILE_READ_ATTRIBUTES only with all sharing and closed: 0 or the NTSTATUS.
: OPEN-STATUS ( ^u8 n ^u8 -- n ) {: work:^ h info:^ :}
   work NAME-STR-AT + {: str:^ :}
   work OBJECT-AT + {: obj:^ :}
   info NAME-BYTES-OFF + LE:U32@ {: bytes :}
   bytes str LE:U16!
   bytes str 2 + LE:U16!
   info NAME-OFF + PTR>N str 8 + LE:U64!
   OBJECT-BYTES obj LE:U32!
   h obj OBJECT-ROOT + LE:U64!
   str PTR>N obj OBJECT-NAME + LE:U64!
   CASE-INSENSITIVE obj OBJECT-ATTRS + LE:U32!
   work HANDLE-AT + READ-ATTRIBUTES obj work IOSB-AT + 0 0 SHARE-ALL
   FILE-OPEN OPEN-REPARSE 0 0 CREATE-RELATIVE {: status :}
   status 0 < if status $FFFFFFFF and exit then
   work HANDLE-AT + LE:U64@ CLOSE-HANDLE drop
   0 ;

\ The line for the record info under the folder h, in work's line: its
\ length. listed is when REMOVE-TREE began listing, in epoch nanoseconds.
: LINE ( ^u8 n ^u8 n -- n ) {: work:^ h info:^ listed :}
   listed 100 / EPOCH-TICKS + {: since :}
   info CREATED-OFF + LE:U64@ {: made :}
   info WRITTEN-OFF + LE:U64@ {: wrote :}
   work h info OPEN-STATUS {: st :}
   work LINE-AT + 0 LINE-CAP
   s" `" PUT info NAME s" ` attrs " PUT info ATTRS-OFF + LE:U32@ HEX
   s"  created " PUT made FT>MS DEC
   s"  written " PUT wrote FT>MS DEC
   s"  open " PUT st 0= if s" 0" PUT else st HEX then
   made since > if
      s"  late creator" PUT
   else
      st DELETE-PENDING = if s"  delete pending" PUT else s"  skipped" PUT then
   then
   wrote since > if s" , late writer" PUT then
   LEN ;

\ The line of k bytes at line shown when it fits with TAIL-ROOM to spare, else
\ counted among the more.
: SHOW ( ^u8 n n n n ^u8 n -- ^u8 n n n n )
   {: buf:^ len cap shown more line:^ k :}
   len k + 2 + TAIL-ROOM + cap > if buf len cap shown more 1+ exit then
   buf len cap shown 0 > if s" ; " else s"  " then PUT
   line k >str PUT shown 1+ more ;

\ Each record of work's listing from off on but `.` and `..`, shown or counted.
: RECORDS ( ^u8 n n n n ^u8 n n n -- ^u8 n n n n )
   {: buf:^ len cap shown more work:^ h listed off :}
   work off + {: info:^ :}
   info DOTS? if
      buf len cap shown more
   else more 0 > if
      buf len cap shown more 1+
   else
      buf len cap shown more work LINE-AT + work h info listed LINE SHOW
   then then {: b:^ l c s m :}
   info NEXT-OFF + LE:U32@ {: next :}
   next 0= if b l c s m exit then
   b l c s m work h listed off next + RECURSE ;

\ The folder h's entries, a block at a time, to the listing's end: and 0, or
\ the Win32 error that ended it sooner.
: LISTING ( ^u8 n n n n ^u8 n n -- ^u8 n n n n n )
   {: buf:^ len cap shown more work:^ h listed :}
   buf len cap shown more
   begin h ID-BOTH-DIR-INFO work LIST-BYTES LIST-INFO 0<> while
      work h listed 0 RECORDS
   repeat
   FFI:ERRNO {: code :}
   code NO-MORE-FILES = if 0 else code then ;

\ The folder's entries after the header: shown, counted or none.
: ENTRIES ( ^u8 n n n n -- ^u8 n n ) {: buf:^ len cap fd listed :}
   buf len cap 0 0 WORK-BYTES MEM:BYTES-ALLOC-LEN
   [: drop fd OS-FILE:HANDLE-OF listed LISTING ;] MEM:WITH-BYTES
   {: b:^ l c shown more code :}
   b l c
   shown more + 0= code 0= and if s"  none" PUT then
   more 0 > if
      shown 0 > if s" ; and " else s"  and " then PUT more DEC s"  more" PUT
   then
   code 0<> if s" ; the listing stopped: error " PUT code DEC then ;

public
\ ENOTEMPTY's evidence for the folder name names under the directory dir, or
\ the path name for OS-FILE:AT-CWD, whose listing REMOVE-TREE began at listed,
\ epoch nanoseconds: its text, starting `; ` to follow the removal's error, in
\ buf's cap bytes, as much as fits, and its length. Call it after the failed
\ removal with no failing call between: a failing Win32 call overwrites the
\ thread's last NTSTATUS, which this reads first.
: EVIDENCE ( n ^u8 n ^u8 n -- n ) {: dir name:^ listed buf:^ cap :}
   LAST-STATUS {: status :}
   epoch-ns {: failed :}
   buf 0 cap
   s" ; NTSTATUS " PUT status HEX
   s"  at " PUT failed NS>MS DEC
   s" , listing began " PUT listed NS>MS DEC
   s"  (UTC ms since 1970); still listed:" PUT
   dir name OS-FILE:OPEN-DIR-FLAGS 0 OS-FILE:OPEN-AT {: fd :}
   fd 0 < if
      s"  unknown, the folder's open failed: errno " PUT OS-FILE:ERRNO DEC
      LEN exit
   then
   [: ( ^u8 n n -- ^u8 n n ) fd listed ENTRIES ;] [: fd OS-FILE:CLOSE ;] finally
   LEN ;

;package
