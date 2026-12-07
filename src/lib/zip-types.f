\ zip-types.f - inspectable identities; live ownership is checked by ZIP.
\ STORAGE CLASS. CALLER-OWNED: the module keeps no state.
require src/lib/error.f

package ZIP
public
NEWTYPE archive
NEWTYPE entry
NEWTYPE input
\ The DOS code page an archiver wrote an undeclared name in: APPNOTE names
\ 437, and Windows' own zip writes its system's code page.
ENUM code-page cp437 cp775 cp852 ;ENUM
$7A00 constant E-FIRST
$7AFF constant E-LAST
$7A01 s" not an archive this reader takes: its end record or directory is malformed"
   ERROR:CODE E-OPEN
$7A02 s" an archive or member input that is closed or was never opened" ERROR:CODE E-HANDLE
$7A03 s" an entry index outside the archive, an entry of another archive, a removed entry, or a name ADD cannot stage: empty, not UTF-8, starting with / or a member's already"
   ERROR:CODE E-ENTRY
$7A04 s" a member's bytes disagree with the archive's records or its CRC" ERROR:CODE E-READ
$7A06 s" a change to an archive opened read-only: open it with ZIP:EDIT" ERROR:CODE E-READONLY
$7A07 s" a length that is negative or too large for an archive's fields, or no handle numbers left" ERROR:CODE E-SIZE
$7A08 s" the new archive could not be built or written beside the old: the handle stays open to close or commit again"
   ERROR:CODE E-COMMIT
$7A09 s" an empty archive path" ERROR:CODE E-PATH
$7A0A s" a member that is encrypted" ERROR:CODE E-LOCKED
$7A0B s" a member compressed by a method other than stored or deflated" ERROR:CODE E-METHOD
$7A0C s" a split archive given fewer or more parts than it was split into"
   ERROR:CODE E-PARTS
private
CAST: >ARCHIVE ( n -- archive )
CAST: ARCHIVE>N ( archive -- n )
CAST: >ENTRY ( n -- entry )
CAST: ENTRY>N ( entry -- n )
CAST: >INPUT ( n -- input )
CAST: INPUT>N ( input -- n )
CAST: >ARCHIVE-SLOT ( ^n -- ^archive )
CAST: >INPUT-SLOT ( ^n -- ^input )
;package
