\ First native Objective-C binding stage. Read Clang's JSON AST for an
\ Apple arm64 target and emit one checked, private raw FFI declaration.
\ Run: hb --load tools/objc-bind.f -- AST.json CLASS +/- SELECTOR
\ The receiver and selector precede the method arguments; pointers are
\ opaque native cells. This is not yet the managed object vocabulary.
\ Unknown record/block/variadic signatures are rejected before output.
\ STORAGE CLASS. PROCESS-WIDE: one command's input and output buffers.
require src/lib/fs.f
require src/lib/json.f
require src/lib/json/value.f
require src/lib/adt/option.f
require src/lib/codegen.f
require src/lib/memory.f
require src/lib/string.f
require src/lib/error.f
require src/core/exit-status.f
package OBJC-BIND-PROBE

CODEGEN:BUFFER OUT
: +TEXT ( str -- ) OUT CODEGEN:APPEND-STRING ;
: FAIL ( str -- ) EXIT-STATUS:FAILURE die ;

: CHILDREN ( JSON:value -- JSON:value )
   dup s" inner" JSON:MEMBER? if s" inner" JSON:GET exit then
   drop s" []" JSON:PARSE ;

: IS-KIND? ( JSON:value str -- bool )
   {: node want:str :}
   node s" kind" JSON:GET want JSON:STRING= ;

: MATCH-NAME? ( JSON:value str -- bool )
   {: node want:str :}
   node s" name" JSON:MEMBER? 0= if false exit then
   node s" name" JSON:GET want JSON:STRING= ;

: UNIQUE ( option<JSON:value> JSON:value -- option<JSON:value> )
   {: found node :}
   found MATCH option
      none OF node OPTION:SOME ENDOF
      some OF drop s" duplicate declaration" FAIL ENDOF
   ;MATCH ;

: MAYBE-INTERFACE ( option<JSON:value> JSON:value str -- option<JSON:value> )
   {: found node name:str :}
   node s" ObjCInterfaceDecl" IS-KIND?
   node name MATCH-NAME? and if node OPTION:SOME exit then
   found ;

: INTERFACE ( JSON:value str -- JSON:value )
   {: root name:str :}
   OPTION:NONE root CHILDREN
   [: name MAYBE-INTERFACE ;] JSON:EACH
   MATCH option none OF s" interface not found" FAIL ENDOF some OF ENDOF ;MATCH ;

: MAYBE-METHOD ( option<JSON:value> JSON:value str bool -- option<JSON:value> )
   {: found node selector:str instance:bool :}
   node s" ObjCMethodDecl" IS-KIND? if
      node selector MATCH-NAME? if
         node s" instance" JSON:GET JSON:>BOOL if instance else instance 0= then if found node UNIQUE exit then
      then
   then found ;

\ A named interface may occur more than once in Clang's AST (forward
\ declarations). Collect methods at that class level, including categories.
\ Only when no method is declared at this level do we follow its superclass.
: MEMBER-OF? ( JSON:value str -- bool )
   {: node name:str :}
   node s" ObjCInterfaceDecl" IS-KIND? if node name MATCH-NAME? exit then
   node s" ObjCCategoryDecl" IS-KIND? if
      node s" interface" JSON:GET name MATCH-NAME? exit
   then false ;

: LEVEL-METHOD ( option<JSON:value> JSON:value str str bool -- option<JSON:value> )
   {: found node name:str selector:str instance:bool :}
   node name MEMBER-OF? if
      found node CHILDREN [: selector instance MAYBE-METHOD ;] JSON:EACH
   else found then ;

: LOCAL-METHOD ( JSON:value str str bool -- option<JSON:value> )
   {: root name:str selector:str instance:bool :}
   OPTION:NONE root CHILDREN
   [: name selector instance LEVEL-METHOD ;] JSON:EACH ;

: METHOD ( JSON:value str str bool -- JSON:value )
   {: root name:str selector:str instance:bool :}
   root name INTERFACE {: iface :}
   root name selector instance LOCAL-METHOD MATCH option
      some OF ENDOF
      none OF
         iface s" super" JSON:GET {: parent :}
         parent s" name" JSON:MEMBER? 0= if s" method not found" FAIL then
         parent s" name" JSON:GET
         [: root swap selector instance RECURSE ;] JSON:WITH-STRING
      ENDOF
   ;MATCH ;

: CLASS-NAME? ( JSON:value str -- bool )
   {: root name:str :}
   false root CHILDREN
   [: dup s" ObjCInterfaceDecl" IS-KIND? if name MATCH-NAME? or else drop then ;] JSON:EACH ;

: OBJECT-POINTER? ( JSON:value str -- bool )
   {: root t:str :}
   t s"  *" STR:ENDS-WITH? 0= if false exit then
   t 0 t STR:LEN 2 - STR:SLICE {: name:str :}
   name s" >" STR:ENDS-WITH? if
      name [char] < STR:INDEX-OF MATCH option
         none OF false ENDOF
         some OF {: cut :} root name 0 cut IDX>N STR:SLICE CLASS-NAME? ENDOF
      ;MATCH exit
   then
   root name CLASS-NAME? ;

: ABI-TYPE ( JSON:value str -- str )
   {: root t:str :}
   t s" void" STR:= if s" " exit then
   t s" id" STR:= t s" Class" STR:= or t s" SEL" STR:= or
   t s" instancetype" STR:= or if s" n" exit then
   t s" >" STR:ENDS-WITH? if
      t s" id<" STR:STARTS-WITH? t s" Class<" STR:STARTS-WITH? or
      if s" n" exit then
   then
   t s" long" STR:= t s" unsigned long" STR:= or
   t s" long long" STR:= or t s" unsigned long long" STR:= or if s" n" exit then
   t s" int" STR:= if s" i32" exit then
   t s" unsigned int" STR:= if s" u32" exit then
   t s" unsigned char" STR:= t s" _Bool" STR:= or if s" u8" exit then
   t s" unsigned short" STR:= if s" u16" exit then
   t s" double" STR:= if s" r" exit then
   t s" float" STR:= if s" f32" exit then
   root t OBJECT-POINTER? if s" n" exit then
   s" unsupported Objective-C ABI type" FAIL ;

: TYPE+ ( JSON:value JSON:value -- )
   {: root ty :}
   ty s" desugaredQualType" JSON:FIND MATCH option
     none OF ty s" qualType" JSON:GET ENDOF some OF ENDOF
   ;MATCH
   [: root swap ABI-TYPE +TEXT ;] JSON:WITH-STRING ;

: PARAM+ ( JSON:value JSON:value -- ) {: root p :}
   p s" ParmVarDecl" IS-KIND? if
      root p s" type" JSON:GET TYPE+ s"  " +TEXT
   then ;

: DECLARATION ( JSON:value JSON:value -- )
   {: root m :}
   m s" variadic" JSON:FIND MATCH option
      none OF ENDOF some OF JSON:>BOOL if s" variadic method not supported" FAIL then ENDOF
   ;MATCH
   OUT CODEGEN:RESET
   s" FUNCTION: SEND-RAW objc_msgSend ( n n " +TEXT
   m CHILDREN [: root swap PARAM+ ;] JSON:EACH
   s" -- " +TEXT
   root m s" returnType" JSON:GET TYPE+
   s"  ) ;FUNCTION" +TEXT
   10 OUT CODEGEN:APPEND-BYTE
   OUT CODEGEN:CONTENTS type ;

: MAIN ( -- )
   SCRIPT-ARGC 4 <> if s" usage: AST.json CLASS +/- SELECTOR" FAIL then
   2 SCRIPT-ARGV$ s" -" STR:= 2 SCRIPT-ARGV$ s" +" STR:= or 0= if s" method kind must be + or -" FAIL then
   0 SCRIPT-ARGV$ dup FS:FILE-SIZE 1+ MEM-ALLOC-64K-SPAN {: path:str buf:str :}
   path buf STR:DATA buf STR:LEN FS:READ-ALL {: got:n :}
   buf STR:DATA got >str JSON:PARSE {: root :}
   root root 1 SCRIPT-ARGV$
   3 SCRIPT-ARGV$ 2 SCRIPT-ARGV$ s" -" STR:= METHOD
   DECLARATION ;
MAIN
;package
