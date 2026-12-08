\ link-kernel.f - the Wasm part of the linker. A Wasm module has no hb kernel:
\ a kernel word it calls is either provided by a word of
\ src/arch/wasm/kernel-words.f, which WKMAP names, or left to the write step.
require src/lib/string.f
require src/lib/string-option.f
require src/habu/xref.f
require src/habu/boot-cells.f
require src/arch/wasm/kernel-map.f

package LINKER
private
EXPORT XREF:XREF-PUBLIC-ENTRY

package WASM
EXPORT XREF:XREF-PRIVATE-WL

\ The name of the dictionary's first record entering at host address a, or an
\ empty spelling.
: NAME-AT ( n -- str )
   {: a:n :}
   ndict@ 0 ?do
      i XREF-REC XREF-START a = if i XREF-REC XREF-NAME$ unloop exit then
   loop
   s" " ;


\ NAME-AT's reverse: the host entry of the dictionary's first record so named,
\ or 0.
: NAMED-ENTRY ( str -- n )
   {: name:str :}
   ndict@ 0 ?do
      i XREF-REC XREF-NAME$ name STR:=CI if i XREF-REC XREF-START unloop exit then
   loop
   0 ;

\ The host entry of word t of the package named p, public or private, or 0.
: ENTRY-OF ( str str -- n )
   {: p:str t:str :}
   p t XREF-PUBLIC-ENTRY {: a:n :}
   a 0<> if a exit then
   p XREF-PRIVATE-WL {: wid:n :}
   wid 0= if 0 exit then
   t wid CHECKER-RESOLVE:WL-PROBE MATCH nullable
      none OF 0 ENDOF
      some OF XREF-START ENDOF
   ;MATCH ;

public

\ The host entry of the kernel-words word that provides the kernel word
\ entering at host address a, or 0.
: PROVIDER ( n -- n )
   NAME-AT WKMAP:WORD-OF {: w:str :}
   w STR:LEN 0= if 0 exit then
   w [char] : STR:INDEX-OF MATCH option
      none OF 0 ENDOF
      some OF IDX>N {: c:n :}
         w STR:DATA c >str
         w STR:DATA c + 1+  w STR:LEN c - 1-  >str
         ENTRY-OF ENDOF
   ;MATCH ;

;package
;package
