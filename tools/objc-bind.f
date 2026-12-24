\ First native Objective-C binding stage. Read Clang's JSON AST for an
\ Apple arm64 target and emit one checked, private raw FFI declaration.
\ Run: hb --load tools/objc-bind.f -- AST.json CLASS +/- SELECTOR
\ The receiver and selector precede the method arguments; pointers are
\ opaque native cells. This is not yet the managed object vocabulary.
\ Homogeneous float/double records are classified from their declarations.
\ Other records, blocks and variadic signatures reject before output.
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
CODEGEN:BUFFER CLAUSES
variable ARG-INDEX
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

\ Follow Clang's declaration identities: anonymous typedef records need
\ not have a tag name, and nested HFA members may use the typedef again.
: ID-MATCH? ( JSON:value str -- bool ) {: node id:str :}
   node s" id" JSON:MEMBER? 0= if false exit then
   node s" id" JSON:GET id JSON:STRING= ;

: ID-STEP ( option<JSON:value> JSON:value str -- option<JSON:value> ) {: found node id:str :}
   node id ID-MATCH? if found node UNIQUE exit then found ;

: BY-ID ( JSON:value str -- option<JSON:value> ) {: root id:str :}
   OPTION:NONE root CHILDREN [: id ID-STEP ;] JSON:EACH ;

: COMPLETE? ( JSON:value -- bool ) {: node :}
   node s" completeDefinition" JSON:FIND MATCH option
      none OF false ENDOF some OF JSON:>BOOL ENDOF
   ;MATCH ;

: RECORD-NAMED-STEP ( option<JSON:value> JSON:value str -- option<JSON:value> )
   {: found node name:str :}
   node s" RecordDecl" IS-KIND? if
      node name MATCH-NAME? node COMPLETE? and if found node UNIQUE exit then
   then found ;

: RECORD-NAMED ( JSON:value str -- option<JSON:value> ) {: root name:str :}
   OPTION:NONE root CHILDREN [: name RECORD-NAMED-STEP ;] JSON:EACH ;

defer RECORD-LINK ( JSON:value -- option<JSON:value> )

: LINK-STEP ( option<JSON:value> JSON:value -- option<JSON:value> ) {: found node :}
   node RECORD-LINK MATCH option
      none OF found ENDOF some OF found swap UNIQUE ENDOF
   ;MATCH ;

: LINK-IN ( JSON:value -- option<JSON:value> ) {: node :}
   node s" RecordType" IS-KIND? if
      node s" decl" JSON:GET s" id" JSON:GET OPTION:SOME exit
   then
   node s" TypedefDecl" IS-KIND?
   node s" ElaboratedType" IS-KIND? or
   node s" TypedefType" IS-KIND? or if
      OPTION:NONE node CHILDREN ['] LINK-STEP JSON:EACH exit
   then
   OPTION:NONE ;
: LINK-INIT ( -- ) ['] LINK-IN is RECORD-LINK ;
LINK-INIT

: CANONICAL ( JSON:value -- JSON:value ) {: ty :}
   ty s" desugaredQualType" JSON:FIND MATCH option
      none OF ty s" qualType" JSON:GET ENDOF some OF ENDOF
   ;MATCH ;

: RECORD-COMPLETE ( JSON:value JSON:value -- option<JSON:value> ) {: root node :}
   node COMPLETE? if node OPTION:SOME exit then
   node s" name" JSON:FIND MATCH option
      none OF OPTION:NONE ENDOF
      some OF [: root swap RECORD-NAMED ;] JSON:WITH-STRING ENDOF
   ;MATCH ;

: ALIAS-RECORD ( JSON:value JSON:value -- option<JSON:value> ) {: root alias :}
   alias [: root swap BY-ID ;] JSON:WITH-STRING MATCH option
      none OF OPTION:NONE ENDOF
      some OF RECORD-LINK MATCH option
         none OF OPTION:NONE ENDOF
         some OF [: root swap BY-ID ;] JSON:WITH-STRING MATCH option
            none OF OPTION:NONE ENDOF
            some OF root swap RECORD-COMPLETE ENDOF
         ;MATCH ENDOF
      ;MATCH ENDOF
   ;MATCH ;

: NAMED-TYPE ( JSON:value str -- option<JSON:value> ) {: root name:str :}
   name s" struct " STR:STARTS-WITH? 0= if OPTION:NONE exit then
   root name 7 name STR:LEN 7 - STR:SLICE RECORD-NAMED ;

: TYPE-RECORD ( JSON:value JSON:value -- option<JSON:value> ) {: root ty :}
   ty s" typeAliasDeclId" JSON:FIND MATCH option
      none OF ENDOF
      some OF root swap ALIAS-RECORD MATCH option
         none OF ENDOF some OF OPTION:SOME exit ENDOF
      ;MATCH ENDOF
   ;MATCH
   ty CANONICAL [: root swap NAMED-TYPE ;] JSON:WITH-STRING ;

\ A shape packs the number of elements above their width (4 or 8).
\ Zero means not an HFA; -1 is the empty accumulator before the first
\ field. Attributes and bit-fields are not assumed to have ordinary layout.
: MERGE-SHAPE ( n n -- n ) {: a:n b:n :}
   a 0= b 0= or if 0 exit then
   a -1 = if b exit then
   a 15 and b 15 and <> if 0 exit then
   a 4 rshift b 4 rshift + {: count:n :}
   count 4 > if 0 exit then
   count 4 lshift a 15 and or ;

defer RECORD-SHAPE ( JSON:value JSON:value -- n )

: FIELD-SHAPE ( JSON:value JSON:value -- n ) {: root ty :}
   ty CANONICAL {: name :}
   name s" float" JSON:STRING= if $14 exit then
   name s" double" JSON:STRING= if $18 exit then
   root ty RECORD-SHAPE ;

: FIELD-STEP ( n JSON:value JSON:value -- n ) {: acc field root :}
   field s" FieldDecl" IS-KIND? 0= if 0 exit then
   field s" isBitfield" JSON:MEMBER? if 0 exit then
   0 field CHILDREN [: drop 1+ ;] JSON:EACH 0<> if 0 exit then
   acc root field s" type" JSON:GET FIELD-SHAPE MERGE-SHAPE ;

: RECORD-SHAPE-IN ( JSON:value JSON:value -- n ) {: root ty :}
   root ty TYPE-RECORD MATCH option
      none OF 0 exit ENDOF some OF ENDOF
   ;MATCH {: rec :}
   rec s" tagUsed" JSON:GET s" struct" JSON:STRING= 0= if 0 exit then
   -1 rec CHILDREN [: root FIELD-STEP ;] JSON:EACH
   dup -1 = if drop 0 then ;
: SHAPE-INIT ( -- ) ['] RECORD-SHAPE-IN is RECORD-SHAPE ;
SHAPE-INIT

: CLAUSE+ ( str -- ) CLAUSES CODEGEN:APPEND-STRING ;
: CLAUSE-N ( n -- ) CLAUSES CODEGEN:APPEND-DECIMAL 32 CLAUSES CODEGEN:APPEND-BYTE ;

: SHAPE+ ( n -- ) {: shape:n :}
   shape 4 rshift CLAUSE-N shape 15 and CLAUSE-N ;

: TYPE+ ( JSON:value JSON:value -- )
   {: root ty :}
   ty CANONICAL [: root swap ABI-TYPE +TEXT ;] JSON:WITH-STRING ;

: PARAM+ ( JSON:value JSON:value -- ) {: root p :}
   p s" ParmVarDecl" IS-KIND? if
      p s" type" JSON:GET {: ty :}
      root ty RECORD-SHAPE {: shape:n :}
      shape 0<> if
         s" ^u8" +TEXT
         ARG-INDEX @ CLAUSE-N shape SHAPE+ s" HFA-ARG " CLAUSE+
      else root ty TYPE+ then
      s"  " +TEXT 1 ARG-INDEX +!
   then ;

: DECLARATION ( JSON:value JSON:value -- )
   {: root m :}
   m s" variadic" JSON:FIND MATCH option
      none OF ENDOF some OF JSON:>BOOL if s" variadic method not supported" FAIL then ENDOF
   ;MATCH
   OUT CODEGEN:RESET CLAUSES CODEGEN:RESET 2 ARG-INDEX !
   s" FUNCTION: SEND-RAW objc_msgSend ( n n " +TEXT
   m CHILDREN [: root swap PARAM+ ;] JSON:EACH
   m s" returnType" JSON:GET {: ty :}
   root ty RECORD-SHAPE {: result:n :}
   result 0<> if
      s" ^u8 -- " +TEXT
      result SHAPE+ s" HFA-RESULT " CLAUSE+
   else
      s" -- " +TEXT root ty TYPE+
   then
   s"  ) " +TEXT CLAUSES CODEGEN:CONTENTS +TEXT s" ;FUNCTION" STR:TRIM +TEXT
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
