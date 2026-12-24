\ boot-cells.f - the header cells the boot writes. The startup list loads it
\ before checker.f, which reads it.
package BOOT
public
\ The running engine's heap floor, a DATA offset in the fixed header.
$47E0 constant HEAP-START-CELL
\ The bounds DP-CHECK holds a new DP to, absolute: every image's header holds
\ DATA + DATA-START and the start of main's task-variable area, which a claim
\ lowers (src/lib/task.f USER-NEXT).
$7D8 constant MAIN-BASE-CELL       \ iOS boot publishes main DATA; task regions copy it
$7E0 constant DP-FLOOR-CELL
$7E8 constant DP-CEILING-CELL
\ The global wordlist and a package record's marker the lookups use: every boot
\ writes 0 and WL:NAMESPACE.
$7F0 constant GLOBAL-WL-CELL
$7F8 constant NAMESPACE-WL-CELL
: GLOBAL-WL ( -- n ) data-base GLOBAL-WL-CELL + @ ;
: NAMESPACE-WL ( -- n ) data-base NAMESPACE-WL-CELL + @ ;
\ The wordlist of type entries, `pkg:tail` (a global type bare), whose names the
\ lookups compare exactly: an engine's types wid, or an open build's, which a
\ task copies from its creator. A stripped program runs no lookup and holds 0.
$2D78 constant TYPES-WL-CELL
private
: TYPES-WL ( -- n ) data-base TYPES-WL-CELL + @ ;
public
\ 0, as every arm64 boot writes it, unless a build is writing an image; then the
\ host address of the image's DATA, whose header holds its address-cell table.
$6C8 constant IMAGE-BASE-CELL
;package
