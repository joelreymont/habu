\ The language server whole-source-read-test.f runs in a child: with a
\ subject open, it publishes one packet about another file, which it reads from
\ disk to range the packet.

require src/lib/string.f
require src/lib/fs.f
require tools/lsp-docs.f
require tools/lsp-diag.f

package WHOLE-SOURCE-READ-CHILD
private

\ The packet, built here rather than in SB, which the server writes while it
\ publishes: a path and the fields around it.
PATH-CAP 256 + constant PKT-CAP
create PKT PKT-CAP allot
variable PKT-U

: PKT+ ( str -- )
   {: s:str :}
   PKT-U @ s STR:LEN + PKT-CAP > if E-STR-CAPACITY throw then
   s STR:DATA PKT PKT-U @ + s STR:LEN BYTE-COPY
   s STR:LEN PKT-U +! ;

public

\ subj is the open document, file the one the packet names: it ranges bytes 10
\ to 11 of file's text.
: MAIN ( str str -- )
   {: subj:str file:str :}
   LSP-DIAG:PREPARE
   SB-RESET s" file://" SB-APPEND subj SB-APPEND
   SB$ 1 subj s" " LSP-DOCS:DOC-OPEN
   0 PKT-U !
   S\" {\"file\":\"" PKT+
   file PKT+
   S\" \",\"byte_start\":10,\"byte_end\":11,\"verdict\":\"rejected\",\"code\":\"E-MISMATCH\",\"message\":\"bad\"}\n" PKT+
   0 PKT PKT-U @ >str LSP-DIAG:PUBLISH ;

;package
