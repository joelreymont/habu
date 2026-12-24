\ First native Objective-C binding stage. Read Clang's JSON AST for an
\ Apple arm64 target and emit checked raw FFI declarations.
\ Run: hb --load tools/objc-bind.f -- AST.json CLASS +/- SELECTOR
\ Or:  hb --load tools/objc-bind.f -- AST.json --framework NAME
\ The receiver and selector precede the method arguments; pointers are
\ opaque native cells. This is not yet the managed object vocabulary.
\ Homogeneous float/double records are classified from their declarations.
\ Block addresses are raw; other records and variadic signatures reject.
\ STORAGE CLASS. PROCESS-WIDE: one command's input and output buffers.
require src/lib/fs.f
require src/lib/json.f
require src/lib/json/value.f
require src/lib/adt/option.f
require src/lib/codegen.f
require src/lib/memory.f
require src/lib/string.f
require src/lib/error.f
require src/lib/arena.f
require src/lib/vector.f
require src/lib/map-core.f
require src/lib/map.f
require src/core/exit-status.f
package OBJC-BIND-PROBE

CODEGEN:BUFFER OUT
CODEGEN:BUFFER CLAUSES
variable ARG-INDEX
TYPED-VARIABLE BATCH bool
CODEGEN:BUFFER REASON
CODEGEN:BUFFER CURRENT-FILE
CODEGEN:BUFFER FRAMEWORK-PATH
CODEGEN:BUFFER RAW-NAME
variable ATTEMPTED
variable GENERATED
7771 constant E-UNSUPPORTED-ABI
: +TEXT ( str -- ) OUT CODEGEN:APPEND-STRING ;
: FAIL ( str -- )
   BATCH @ if
      REASON CODEGEN:RESET REASON CODEGEN:APPEND-STRING E-UNSUPPORTED-ABI throw
   then
   EXIT-STATUS:FAILURE die ;

: CHILDREN ( JSON:value -- JSON:value )
   dup s" inner" JSON:MEMBER? if s" inner" JSON:GET exit then
   drop s" []" JSON:PARSE ;

: IS-KIND? ( JSON:value str -- bool )
   {: node want:str :}
   node s" kind" JSON:FIND MATCH option
      none OF false ENDOF some OF want JSON:STRING= ENDOF
   ;MATCH ;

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

\ Index root declarations once. AST values borrow the unchanged input.
TYPED-VARIABLE INDEX-ARENA ^ARENA:arena
STRUCTURE indexed DERIVE addr FIELD node JSON:value ;STRUCTURE
TYPED-VARIABLE NODES ^VEC:vector<indexed>
TYPED-VARIABLE IDS ^n
TYPED-VARIABLE RECORDS ^n
TYPED-VARIABLE CLASSES ^n
TYPED-VARIABLE ENUMS ^n
TYPED-VARIABLE TYPEDEFS ^n

: LOOKUP ( ^n str -- option<n> ) {: m:^ key:str :}
   m NULL-PTR = if OPTION:NONE exit then m key MAP:GET ;

: INDEX-PUT ( n ^^n str -- ) {: ix:n mp:^ key:str :}
   key INDEX-ARENA @ ARENA:COPY {: saved:str :}
   mp INDEX-ARENA @ ARENA:ALLOCATOR MAP:ROOM
   ix mp @ saved MAP:SET ;

\ Ambiguity is retained and noticed only if the declaration is used.
: UNIQUE-PUT ( n ^^n str -- ) {: ix:n mp:^ key:str :}
   mp @ key LOOKUP MATCH option
      none OF ix ENDOF some OF drop -1 ENDOF
   ;MATCH mp key INDEX-PUT ;

: CANONICAL ( JSON:value -- JSON:value ) {: ty :}
   ty s" desugaredQualType" JSON:FIND MATCH option
      none OF ty s" qualType" JSON:GET ENDOF some OF ENDOF
   ;MATCH ;

: ENUM-PUT ( n JSON:value str -- ) {: ix:n ty key:str :}
   ENUMS @ key LOOKUP MATCH option
      none OF ix ENUMS key INDEX-PUT ENDOF
      some OF {: old:n :}
         old 0 < if exit then
         NODES @ old VEC:AT INDEXED-NODE @ s" fixedUnderlyingType" JSON:GET CANONICAL {: previous :}
         ty CANONICAL [: previous swap JSON:STRING= ;] JSON:WITH-STRING 0= if
            -1 ENUMS key INDEX-PUT
         then
      ENDOF
   ;MATCH ;

: INDEX-NODE ( JSON:value -- ) {: node :}
   NODES @ VEC:COUNT {: ix:n :}
   node NODES @ VEC:PUSH INDEXED-NODE !
   node s" id" JSON:FIND MATCH option
      none OF ENDOF
      some OF [: ix IDS rot UNIQUE-PUT ;] JSON:WITH-STRING ENDOF
   ;MATCH
   node s" ObjCInterfaceDecl" IS-KIND? if
      node s" name" JSON:FIND MATCH option
         none OF ENDOF
         some OF [: ix CLASSES rot INDEX-PUT ;] JSON:WITH-STRING ENDOF
      ;MATCH
   then
   node s" TypedefDecl" IS-KIND? if
      node s" name" JSON:FIND MATCH option
         none OF ENDOF
         some OF [: ix TYPEDEFS rot INDEX-PUT ;] JSON:WITH-STRING ENDOF
      ;MATCH
   then
   node s" EnumDecl" IS-KIND? if
      node s" fixedUnderlyingType" JSON:FIND MATCH option
         none OF ENDOF
         some OF {: ty :}
            node s" name" JSON:FIND MATCH option
               none OF ENDOF
               some OF [: ix ty rot ENUM-PUT ;] JSON:WITH-STRING ENDOF
            ;MATCH
         ENDOF
      ;MATCH
   then
   node s" RecordDecl" IS-KIND? if
      node s" completeDefinition" JSON:FIND MATCH option
         none OF false ENDOF some OF JSON:>BOOL ENDOF
      ;MATCH if
         node s" name" JSON:FIND MATCH option
            none OF ENDOF
            some OF [: ix RECORDS rot UNIQUE-PUT ;] JSON:WITH-STRING ENDOF
         ;MATCH
      then
   then ;

: INDEX-ROOT ( JSON:value -- ) {: root :}
   ARENA:NEW INDEX-ARENA !
   INDEX-ARENA @ ARENA:ALLOCATOR 0 [type] indexed VEC:NEW NODES !
   root CHILDREN [: INDEX-NODE ;] JSON:EACH ;

: INDEX-FIND ( ^n str -- option<JSON:value> )
   LOOKUP MATCH option
      none OF OPTION:NONE ENDOF
      some OF dup 0 < if drop s" duplicate declaration" FAIL then
         NODES @ swap VEC:AT INDEXED-NODE @ OPTION:SOME ENDOF
   ;MATCH ;

: CLASS-NAME? ( JSON:value str -- bool )
   {: root name:str :}
   CLASSES @ NULL-PTR = if false exit then CLASSES @ name MAP:HAS? ;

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

: STRIP-SUFFIX ( str str -- str ) {: name:str suffix:str :}
   name 0 name STR:LEN suffix STR:LEN - STR:SLICE STR:TRIM ;

\ Clang's ownership/nullability qualifiers change source checking, not
\ the raw calling convention. Keep actual object lifetime explicit.
: ABI-NAME ( str -- str ) {: t:str :}
   t s" __strong" STR:ENDS-WITH? if t s" __strong" STRIP-SUFFIX RECURSE exit then
   t s" __weak" STR:ENDS-WITH? if t s" __weak" STRIP-SUFFIX RECURSE exit then
   t s" __unsafe_unretained" STR:ENDS-WITH? if t s" __unsafe_unretained" STRIP-SUFFIX RECURSE exit then
   t s" __autoreleasing" STR:ENDS-WITH? if t s" __autoreleasing" STRIP-SUFFIX RECURSE exit then
   t s" _Nonnull" STR:ENDS-WITH? if t s" _Nonnull" STRIP-SUFFIX RECURSE exit then
   t s" _Nullable" STR:ENDS-WITH? if t s" _Nullable" STRIP-SUFFIX RECURSE exit then
   t s" _Null_unspecified" STR:ENDS-WITH? if t s" _Null_unspecified" STRIP-SUFFIX RECURSE exit then
   t ;

\ The first parenthesis identifies the outer declarator. A function pointer
\ with a block in its argument list is not an Objective-C block.
: BLOCK-TYPE? ( str -- bool ) {: t:str :}
   t [char] ( STR:INDEX-OF MATCH option
      none OF false ENDOF
      some OF IDX>N {: at:n :}
         t at t STR:LEN at - STR:SLICE s" (^" STR:STARTS-WITH?
      ENDOF
   ;MATCH ;

: ABI-TYPE ( JSON:value str -- str )
   {: root raw:str :}
   raw ABI-NAME {: t:str :}
   t s" enum " STR:STARTS-WITH? if
      ENUMS @ t 5 t STR:LEN 5 - STR:SLICE INDEX-FIND MATCH option
         none OF s" enum underlying type unavailable" FAIL ENDOF
         some OF s" fixedUnderlyingType" JSON:GET CANONICAL
            [: root swap RECURSE ;] JSON:WITH-STRING ENDOF
      ;MATCH exit
   then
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
   t s" unsigned char" STR:= t s" _Bool" STR:= or t s" bool" STR:= or if s" u8" exit then
   t s" unsigned short" STR:= if s" u16" exit then
   t s" double" STR:= if s" r" exit then
   t s" float" STR:= if s" f32" exit then
   root t OBJECT-POINTER? if s" n" exit then
   t BLOCK-TYPE? if s" n" exit then
   \ An ordinary C data address may be NULL. The raw call never dereferences it.
   t s" *" STR:ENDS-WITH? if s" nullable<u8>" exit then
   s" unsupported Objective-C ABI type" FAIL ;

\ Follow Clang's declaration identities: anonymous typedef records need
\ not have a tag name, and nested HFA members may use the typedef again.
: BY-ID ( JSON:value str -- option<JSON:value> ) {: root id:str :}
   IDS @ id INDEX-FIND ;

: COMPLETE? ( JSON:value -- bool ) {: node :}
   node s" completeDefinition" JSON:FIND MATCH option
      none OF false ENDOF some OF JSON:>BOOL ENDOF
   ;MATCH ;

: RECORD-NAMED ( JSON:value str -- option<JSON:value> ) {: root name:str :}
   RECORDS @ name INDEX-FIND ;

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
   field s" ObjCBoxableAttr" IS-KIND? if acc exit then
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

: DECLARATION ( JSON:value JSON:value str -- )
   {: root m raw:str :}
   m s" variadic" JSON:FIND MATCH option
      none OF ENDOF some OF JSON:>BOOL if s" variadic method not supported" FAIL then ENDOF
   ;MATCH
   OUT CODEGEN:RESET CLAUSES CODEGEN:RESET 2 ARG-INDEX !
   s" FUNCTION: " +TEXT raw +TEXT s"  objc_msgSend ( n n " +TEXT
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

: REMEMBER-FILE ( JSON:value -- )
   CURRENT-FILE CODEGEN:RESET
   [: CURRENT-FILE CODEGEN:APPEND-STRING ;] JSON:WITH-STRING ;

\ Clang omits repeated source file names. An expansion location, when
\ present, is the owning declaration's file, not includedFrom's parent.
: SOURCE-LOC ( JSON:value -- ) {: node :}
   node s" loc" JSON:FIND MATCH option
      none OF ENDOF
      some OF {: loc :}
         loc s" file" JSON:FIND MATCH option
            some OF REMEMBER-FILE exit ENDOF none OF ENDOF
         ;MATCH
         loc s" expansionLoc" JSON:FIND MATCH option
            none OF ENDOF
            some OF s" file" JSON:FIND MATCH option
               none OF ENDOF some OF REMEMBER-FILE exit ENDOF
            ;MATCH ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

: RAW-NAME$ ( -- str )
   RAW-NAME CODEGEN:RESET
   s" RAW-" RAW-NAME CODEGEN:APPEND-STRING
   ATTEMPTED @ RAW-NAME CODEGEN:APPEND-DECIMAL RAW-NAME CODEGEN:CONTENTS ;

: COMMENT-METHOD ( JSON:value JSON:value -- ) {: owner m :}
   s" \ " type
   owner [: type ;] JSON:WITH-STRING
   m s" instance" JSON:GET JSON:>BOOL if s"  - " else s"  + " then type
   m s" name" JSON:GET [: type ;] JSON:WITH-STRING ;

: ONE-METHOD ( JSON:value JSON:value JSON:value -- ) {: m root owner :}
   m s" ObjCMethodDecl" IS-KIND? 0= if exit then
   1 ATTEMPTED +!
   owner m COMMENT-METHOD cr
   [: root m RAW-NAME$ DECLARATION ;] catch {: rc:n :}
   rc 0= if 1 GENERATED +! exit then
   rc E-UNSUPPORTED-ABI <> if rc throw then
   s" \ unsupported: " type REASON CODEGEN:CONTENTS type cr ;

: BATCH-NODE ( JSON:value JSON:value -- ) {: node root :}
   node SOURCE-LOC
   CURRENT-FILE CODEGEN:CONTENTS FRAMEWORK-PATH CODEGEN:CONTENTS STR:CONTAINS? 0= if exit then
   node s" ObjCInterfaceDecl" IS-KIND?
   node s" ObjCProtocolDecl" IS-KIND? or if
      node s" name" JSON:GET {: owner :}
      node CHILDREN [: root owner ONE-METHOD ;] JSON:EACH exit
   then
   node s" ObjCCategoryDecl" IS-KIND? if
      node s" interface" JSON:GET s" name" JSON:GET {: owner :}
      node CHILDREN [: root owner ONE-METHOD ;] JSON:EACH
   then ;

: EXTERN? ( JSON:value -- bool ) {: node :}
   node s" storageClass" JSON:FIND MATCH option
      none OF true ENDOF
      some OF s" extern" JSON:STRING= ENDOF
   ;MATCH
   node s" inline" JSON:FIND MATCH option
      none OF false ENDOF some OF JSON:>BOOL ENDOF
   ;MATCH 0= and ;

: C-RESULT-TYPE+ ( JSON:value JSON:value -- ) {: root ty :}
   root ty RECORD-SHAPE {: shape:n :}
   shape 0<> if
      s" ^u8 -- " +TEXT shape SHAPE+ s" HFA-RESULT " CLAUSE+
   else s" -- " +TEXT root ty TYPE+ then ;

: C-RESULT+ ( JSON:value str -- ) {: root signature:str :}
   signature [char] ( STR:INDEX-OF MATCH option
      none OF s" unsupported C function type" FAIL ENDOF
      some OF IDX>N ENDOF
   ;MATCH {: end:n :}
   signature end 1+ signature STR:LEN end 1+ - STR:SLICE STR:TRIM {: args:str :}
   args s" *" STR:STARTS-WITH? args s" ^" STR:STARTS-WITH? or if
      s" function or block pointer result not supported" FAIL
   then
   signature s" __attribute__" STR:CONTAINS? if s" attributed C function type not supported" FAIL then
   signature 0 end STR:SLICE STR:TRIM ABI-NAME {: name:str :}
   \ These three Objective-C ABI handles are not data pointer typedefs.
   name s" id" STR:= name s" Class" STR:= or name s" SEL" STR:= or if
      s" -- n" +TEXT exit
   then
   TYPEDEFS @ name INDEX-FIND MATCH option
      none OF s" -- " +TEXT root name ABI-TYPE +TEXT ENDOF
      some OF s" type" JSON:GET root swap C-RESULT-TYPE+ ENDOF
   ;MATCH ;

: C-DECLARATION ( JSON:value JSON:value -- ) {: root m :}
   m EXTERN? 0= if s" no external function symbol" FAIL then
   false m CHILDREN [: s" AsmLabelAttr" IS-KIND? or ;] JSON:EACH
   if s" renamed C function symbol not supported" FAIL then
   m s" variadic" JSON:FIND MATCH option
      none OF ENDOF some OF JSON:>BOOL if s" variadic function not supported" FAIL then ENDOF
   ;MATCH
   m s" type" JSON:GET s" qualType" JSON:GET {: signature :}
   OUT CODEGEN:RESET CLAUSES CODEGEN:RESET 0 ARG-INDEX !
   s" FUNCTION: C-" +TEXT ATTEMPTED @ OUT CODEGEN:APPEND-DECIMAL
   32 OUT CODEGEN:APPEND-BYTE
   m s" name" JSON:GET [: +TEXT ;] JSON:WITH-STRING s"  ( " +TEXT
   m CHILDREN [: root swap PARAM+ ;] JSON:EACH
   signature [: root swap C-RESULT+ ;] JSON:WITH-STRING
   s"  ) " +TEXT CLAUSES CODEGEN:CONTENTS +TEXT s" ;FUNCTION" STR:TRIM +TEXT
   10 OUT CODEGEN:APPEND-BYTE OUT CODEGEN:CONTENTS type ;

: C-NODE ( JSON:value JSON:value -- ) {: node root :}
   node SOURCE-LOC
   CURRENT-FILE CODEGEN:CONTENTS FRAMEWORK-PATH CODEGEN:CONTENTS STR:CONTAINS? 0= if exit then
   node s" FunctionDecl" IS-KIND? 0= if exit then
   1 ATTEMPTED +!
   s" \ C " type node s" name" JSON:GET [: type ;] JSON:WITH-STRING cr
   [: root node C-DECLARATION ;] catch {: rc:n :}
   rc 0= if 1 GENERATED +! exit then
   rc E-UNSUPPORTED-ABI <> if rc throw then
   s" \ unsupported: " type REASON CODEGEN:CONTENTS type cr ;

: BATCH-SUMMARY ( str -- ) {: kind:str :}
   OUT CODEGEN:RESET
   s" \ translated " +TEXT GENERATED @ OUT CODEGEN:APPEND-DECIMAL
   s"  of " +TEXT ATTEMPTED @ OUT CODEGEN:APPEND-DECIMAL
   32 OUT CODEGEN:APPEND-BYTE kind +TEXT OUT CODEGEN:CONTENTS type cr ;

: FRAMEWORK ( JSON:value str -- ) {: root name:str :}
   true BATCH !
   FRAMEWORK-PATH CODEGEN:RESET
   s" /System/Library/Frameworks/" FRAMEWORK-PATH CODEGEN:APPEND-STRING
   name FRAMEWORK-PATH CODEGEN:APPEND-STRING
   s" .framework/" FRAMEWORK-PATH CODEGEN:APPEND-STRING
   s" require src/lib/ffi-abi.f" type cr
   s" package " type name type s" -RAW" type cr
   s" public" type cr
   s" LIBRARY " type FRAMEWORK-PATH CODEGEN:CONTENTS type name type cr
   s" LIBRARY /usr/lib/libobjc.A.dylib" type cr
   root CHILDREN [: root BATCH-NODE ;] JSON:EACH
   s" Objective-C methods" BATCH-SUMMARY
   0 GENERATED ! 0 ATTEMPTED ! CURRENT-FILE CODEGEN:RESET
   s" LIBRARY " type FRAMEWORK-PATH CODEGEN:CONTENTS type name type cr
   root CHILDREN [: root C-NODE ;] JSON:EACH
   s" C function declarations" BATCH-SUMMARY
   s" ;package" type cr ;

: MAIN ( -- )
   SCRIPT-ARGC {: argc:n :}
   argc 4 = argc 3 = or 0= if s" usage: AST.json CLASS +/- SELECTOR or AST.json --framework NAME" FAIL then
   0 SCRIPT-ARGV$ dup FS:FILE-SIZE 1+ MEM-ALLOC-64K-SPAN {: path:str buf:str :}
   path buf STR:DATA buf STR:LEN FS:READ-ALL {: got:n :}
   buf STR:DATA got >str JSON:PARSE {: root :}
   root INDEX-ROOT
   argc 3 = if
      1 SCRIPT-ARGV$ s" --framework" STR:= 0= if s" expected --framework NAME" FAIL then
      root 2 SCRIPT-ARGV$ FRAMEWORK exit
   then
   2 SCRIPT-ARGV$ s" -" STR:= 2 SCRIPT-ARGV$ s" +" STR:= or 0= if s" method kind must be + or -" FAIL then
   root root 1 SCRIPT-ARGV$
   3 SCRIPT-ARGV$ 2 SCRIPT-ARGV$ s" -" STR:= METHOD
   s" SEND-RAW" DECLARATION ;
MAIN
;package
