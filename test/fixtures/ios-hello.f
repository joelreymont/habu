\ A real single-window UIKit app, using the native FFI and AOT callback
\ entries, not a C or Objective-C shim. Its scene is declared in Info.plist.
require src/lib/ffi-abi.f
require src/lib/ffi-callback.f
require src/lib/objc-block.f
require src/lib/task.f
require src/core/exit-status.f
require src/lib/ieee754.f
require src/lib/le.f
require src/lib/string.f

package IOS-HELLO
private

LIBRARY /usr/lib/libobjc.A.dylib
FUNCTION: GET-CLASS objc_getClass ( ^u8 -- n ) ;FUNCTION
FUNCTION: GET-PROTOCOL objc_getProtocol ( ^u8 -- n ) ;FUNCTION
FUNCTION: SELECTOR sel_registerName ( ^u8 -- n ) ;FUNCTION
FUNCTION: NEW-CLASS objc_allocateClassPair ( n ^u8 n -- n ) ;FUNCTION
FUNCTION: REGISTER-CLASS objc_registerClassPair ( n -- ) ;FUNCTION
FUNCTION: ADD-PROTOCOL class_addProtocol ( n n -- u8 ) ;FUNCTION
FUNCTION: ADD-METHOD class_addMethod ( n n n ^u8 -- u8 ) ;FUNCTION
FUNCTION: SEND objc_msgSend ( n n -- n ) ;FUNCTION
FUNCTION: SEND-OBJECT objc_msgSend ( n n n -- n ) ;FUNCTION
FUNCTION: SEND-STRING objc_msgSend ( n n ^u8 -- n ) ;FUNCTION
FUNCTION: SEND-VOID objc_msgSend ( n n -- ) ;FUNCTION
FUNCTION: SEND-SET objc_msgSend ( n n n -- ) ;FUNCTION
FUNCTION: SEND-BOOL objc_msgSend ( n n u8 -- ) ;FUNCTION
FUNCTION: SEND-2 objc_msgSend ( n n n n -- ) ;FUNCTION
FUNCTION: SEND-3 objc_msgSend ( n n n n n -- ) ;FUNCTION
FUNCTION: SET-FRAME objc_msgSend ( n n ^u8 -- ) 2 4 8 HFA-ARG ;FUNCTION
FUNCTION: GET-FRAME objc_msgSend ( n n ^u8 -- ) 4 8 HFA-RESULT ;FUNCTION

LIBRARY /System/Library/Frameworks/UIKit.framework/UIKit
FUNCTION: APPLICATION-MAIN UIApplicationMain ( i32 n n n -- i32 ) ;FUNCTION

\ UIApplicationMain owns the main thread's event loop. The bound callbacks
\ return through its active FFI context, which is also used for nested sends.
CALLBACK: CONNECT ( n n n n n -- ) ;CALLBACK
CALLBACK: GET-WINDOW ( n n -- n ) 0 FALLBACK ;CALLBACK
CALLBACK: SET-WINDOW ( n n n -- ) ;CALLBACK
CALLBACK: DISCONNECT ( n n n -- ) ;CALLBACK
CALLBACK: TAPPED ( n n n -- ) ;CALLBACK
CALLBACK: ENUMERATED ( n n n ^u8 -- ) ;CALLBACK

variable WINDOW
variable LABEL
32 BUFFER: FRAME
32 BUFFER: OBSERVED
OBJC-BLOCK:BLOCK-BYTES BUFFER: ENUM-BLOCK
OBJC-BLOCK:DESCRIPTOR-BYTES BUFFER: ENUM-DESC
variable ENUMERATOR
variable SEEN
OBJC-BLOCK:CELL-BLOCK-BYTES BUFFER: CAPTURE-SCRATCH
OBJC-BLOCK:DESCRIPTOR-BYTES BUFFER: CAPTURE-DESC
variable CAPTURED
CALLBACK: CAPTURED-ENUM ( n n n ^u8 -- ) ;CALLBACK
CALLBACK: OBJECT-BLOCK ( n n -- ) ;CALLBACK
OBJC-BLOCK:DESCRIPTOR-BYTES BUFFER: OBJECT-DESC
variable OBJECT-SEEN
OBJC-BLOCK:OBJECT-DESCRIPTOR-BYTES BUFFER: FORWARD-DESC
OBJC-BLOCK:OBJECT-BLOCK-BYTES BUFFER: FORWARD-SCRATCH
OBJC-BLOCK:DESCRIPTOR-BYTES BUFFER: NOOP-DESC
OBJC-BLOCK:BLOCK-BYTES BUFFER: NOOP-BLOCK

: RETAIN ( n -- n ) s\" retain\z" STR:DATA SELECTOR SEND ;
: RELEASE ( n -- ) s\" release\z" STR:DATA SELECTOR SEND-VOID ;

: NONZERO ( n -- n )
   dup 0= if s" UIKit example: native object or class is missing" EXIT-STATUS:FAILURE die then ;

: CLASS ( ^u8 -- n ) GET-CLASS NONZERO ;

: MAKE ( ^u8 -- n )
   CLASS s\" new\z" STR:DATA SELECTOR SEND NONZERO ;

: TEXT ( ^u8 -- n ) {: utf8:^ :}
   s\" NSString\z" STR:DATA CLASS s\" alloc\z" STR:DATA SELECTOR SEND
   s\" initWithUTF8String:\z" STR:DATA SELECTOR utf8 SEND-STRING NONZERO ;

: WINDOW! ( n -- ) {: w:n :}
   w RETAIN WINDOW @ RELEASE WINDOW ! ;

: READ-WINDOW ( n n -- n ) 2drop WINDOW @ ;
: WRITE-WINDOW ( n n n -- ) {: self:n cmd:n w:n :} w WINDOW! ;
: CLOSE-WINDOW ( n n n -- ) drop 2drop 0 LABEL ! 0 WINDOW! ;

: CHANGE-TEXT ( n n n -- ) drop 2drop
   LABEL @ {: label:n :}
   label 0= if exit then
   s\" Habu handled the tap!\z" STR:DATA TEXT {: title:n :}
   label s\" setText:\z" STR:DATA SELECTOR title SEND-SET title RELEASE ;

: BUTTON ( n n -- ) {: self:n view:n :}
   s\" UIButton\z" STR:DATA CLASS s\" buttonWithType:\z" STR:DATA SELECTOR 1 SEND-OBJECT NONZERO {: b:n :}
   60.0 IEEE754:F64>BITS FRAME LE:U64!
   140.0 IEEE754:F64>BITS FRAME 8 + LE:U64!
   200.0 IEEE754:F64>BITS FRAME 16 + LE:U64!
   50.0 IEEE754:F64>BITS FRAME 24 + LE:U64!
   b s\" setFrame:\z" STR:DATA SELECTOR FRAME SET-FRAME
   b s\" frame\z" STR:DATA SELECTOR OBSERVED GET-FRAME
   FRAME 32 >str OBSERVED 32 >str STR:= 0= if
      s" UIKit example: CGRect did not round-trip" EXIT-STATUS:FAILURE die
   then
   s\" Tap me\z" STR:DATA TEXT {: title:n :}
   b s\" setTitle:forState:\z" STR:DATA SELECTOR title 0 SEND-2 title RELEASE
   b s\" addTarget:action:forControlEvents:\z" STR:DATA SELECTOR
   self s\" tapped:\z" STR:DATA SELECTOR 64 SEND-3
   view s\" addSubview:\z" STR:DATA SELECTOR b SEND-SET ;

: ALIGN ( n n ^u8 -- ) {: label:n view:n anchor:^ :}
   anchor SELECTOR {: sel:n :}
   label sel SEND view sel SEND {: a:n b:n :}
   a s\" constraintEqualToAnchor:\z" STR:DATA SELECTOR b SEND-OBJECT NONZERO
   s\" setActive:\z" STR:DATA SELECTOR 1 >U8 SEND-BOOL ;


\ Foundation calls this capture-free block synchronously during enumeration.
: ENUM-BODY ( n n n ^u8 -- ) {: block:n object:n index:n stop:^ :}
   index 0= object 0<> and block ENUMERATOR @ = and if
      1 SEEN !
   then ;

: CAPTURE-BODY ( n n n ^u8 -- ) {: block:n object:n index:n stop:^ :}
   block OBJC-BLOCK:CELL@ CAPTURED ! ;

\ The external block shape used by a NSURLSession redirect completion.
: OBJECT-BODY ( n n -- ) {: block:n object:n :}
   block OBJC-BLOCK:CELL@ 333 = object 0= and if 1 OBJECT-SEEN ! then ;

: CHECK-INVOKE ( -- )
   OBJECT-BLOCK TASK:SELF-CONTEXT FFI-CB:ENTRY
   333 OBJECT-DESC CAPTURE-SCRATCH OBJC-BLOCK:COPY-CELL NONZERO {: block:n :}
   block 0 FFI:CALL-OBJECT-BLOCK
   block OBJC-BLOCK:RELEASE
   OBJECT-SEEN @ 1 <> if s" Object block invocation failed" EXIT-STATUS:FAILURE die then ;

: CHECK-COPIES ( n -- ) {: array:n :}
   CAPTURED-ENUM TASK:SELF-CONTEXT FFI-CB:ENTRY {: invoke:n :}
   invoke 111 CAPTURE-DESC CAPTURE-SCRATCH OBJC-BLOCK:COPY-CELL NONZERO {: first:n :}
   invoke 222 CAPTURE-DESC CAPTURE-SCRATCH OBJC-BLOCK:COPY-CELL NONZERO {: second:n :}
   array s\" enumerateObjectsUsingBlock:\z" STR:DATA SELECTOR first SEND-SET
   CAPTURED @ 111 <> if s" First copied block changed capture" EXIT-STATUS:FAILURE die then
   array s\" enumerateObjectsUsingBlock:\z" STR:DATA SELECTOR second SEND-SET
   CAPTURED @ 222 <> if s" Second copied block changed capture" EXIT-STATUS:FAILURE die then
   first OBJC-BLOCK:RELEASE second OBJC-BLOCK:RELEASE ;

\ Foundation invokes the native forward entry, outside the Habu callback
\ dispatcher. Drop the original target owner before using its block copy.
: CHECK-FORWARD ( n -- ) {: array:n :}
   s\" NSMutableArray\z" STR:DATA MAKE {: target:n :}
   target s\" addObject:\z" STR:DATA SELECTOR
   FORWARD-DESC FORWARD-SCRATCH OBJC-BLOCK:COPY-OBJECT-FORWARD NONZERO {: block:n :}
   target RELEASE
   OBJC-BLOCK:OBJECT-BLOCK-BYTES 8 / 0 ?do 0 FORWARD-SCRATCH i 8 * + LE:U64! loop
   array s\" enumerateObjectsUsingBlock:\z" STR:DATA SELECTOR block SEND-SET
   target s\" count\z" STR:DATA SELECTOR SEND 1 <> if
      s" Native object block did not forward or retain" EXIT-STATUS:FAILURE die then
   block OBJC-BLOCK:RELEASE
   s\" v16@?0@8\z" STR:DATA NOOP-DESC NOOP-BLOCK OBJC-BLOCK:INIT-NOOP
   NONZERO 0 FFI:CALL-OBJECT-BLOCK ;

: CHECK-BLOCK ( n -- ) {: object:n :}
   0 SEEN !
   s\" NSArray\z" STR:DATA CLASS s\" arrayWithObject:\z" STR:DATA SELECTOR object SEND-OBJECT NONZERO
   dup s\" enumerateObjectsUsingBlock:\z" STR:DATA SELECTOR ENUMERATOR @ SEND-SET
   dup CHECK-COPIES CHECK-FORWARD
   SEEN @ 1 <> if s" Foundation block did not call Habu" EXIT-STATUS:FAILURE die then ;

: UI ( n n n n n -- ) {: self:n cmd:n scene:n session:n options:n :}
   s\" UIWindow\z" STR:DATA CLASS s\" alloc\z" STR:DATA SELECTOR SEND
   s\" initWithWindowScene:\z" STR:DATA SELECTOR scene SEND-OBJECT NONZERO {: w:n :}
   w WINDOW! w RELEASE
   s\" UIViewController\z" STR:DATA MAKE {: controller:n :}
   controller s\" view\z" STR:DATA SELECTOR SEND NONZERO {: view:n :}
   s\" UIColor\z" STR:DATA CLASS s\" systemBackgroundColor\z" STR:DATA SELECTOR SEND {: background:n :}
   view s\" setBackgroundColor:\z" STR:DATA SELECTOR background SEND-SET
   s\" UILabel\z" STR:DATA MAKE {: label:n :}
   s\" Habu on iOS\z" STR:DATA TEXT {: title:n :}
   label s\" setText:\z" STR:DATA SELECTOR title SEND-SET title RELEASE
   label s\" setTranslatesAutoresizingMaskIntoConstraints:\z" STR:DATA SELECTOR 0 >U8 SEND-BOOL
   view s\" addSubview:\z" STR:DATA SELECTOR label SEND-SET
   label view s\" centerXAnchor\z" STR:DATA ALIGN
   label view s\" centerYAnchor\z" STR:DATA ALIGN
   label CHECK-BLOCK
   CHECK-INVOKE
   label LABEL ! label RELEASE
   self view BUTTON
   w s\" setRootViewController:\z" STR:DATA SELECTOR controller SEND-SET
   controller RELEASE
   w s\" makeKeyAndVisible\z" STR:DATA SELECTOR SEND-VOID ;

: SUBCLASS ( ^u8 ^u8 -- n ) {: name:^ protocol:^ :}
   s\" NSObject\z" STR:DATA CLASS name 0 NEW-CLASS NONZERO {: c:n :}
   c protocol GET-PROTOCOL NONZERO ADD-PROTOCOL 0= if
      s" UIKit example: could not adopt the delegate protocol" EXIT-STATUS:FAILURE die
   then c ;

: METHOD ( n ^u8 FFI-CB:callback ^u8 -- ) {: c:n sel:^ cb types:^ :}
   c sel SELECTOR cb TASK:SELF-CONTEXT FFI-CB:ENTRY types ADD-METHOD 0= if
      s" UIKit example: could not install a delegate method" EXIT-STATUS:FAILURE die
   then ;

: REGISTER ( -- )
   ['] UI CONNECT-BODY !
   ['] READ-WINDOW GET-WINDOW-BODY !
   ['] WRITE-WINDOW SET-WINDOW-BODY !
   ['] CLOSE-WINDOW DISCONNECT-BODY !
   ['] CHANGE-TEXT TAPPED-BODY !
   ['] ENUM-BODY ENUMERATED-BODY !
   ['] CAPTURE-BODY CAPTURED-ENUM-BODY !
   ['] OBJECT-BODY OBJECT-BLOCK-BODY !
   s\" v32@?0@8Q16^B24\z" STR:DATA FORWARD-DESC OBJC-BLOCK:INIT-OBJECT-DESCRIPTOR
   s\" v16@?0@8\z" STR:DATA OBJECT-DESC OBJC-BLOCK:INIT-CELL-DESCRIPTOR
   s\" v32@?0@8Q16^B24\z" STR:DATA CAPTURE-DESC OBJC-BLOCK:INIT-CELL-DESCRIPTOR
   ENUMERATED TASK:SELF-CONTEXT FFI-CB:ENTRY
   s\" v32@?0@8Q16^B24\z" STR:DATA ENUM-DESC ENUM-BLOCK OBJC-BLOCK:INIT-GLOBAL ENUMERATOR !
   s\" HabuAppDelegate\z" STR:DATA s\" UIApplicationDelegate\z" STR:DATA SUBCLASS REGISTER-CLASS
   s\" HabuSceneDelegate\z" STR:DATA s\" UIWindowSceneDelegate\z" STR:DATA SUBCLASS {: c:n :}
   c s\" scene:willConnectToSession:options:\z" STR:DATA CONNECT s\" v@:@@@\z" STR:DATA METHOD
   c s\" window\z" STR:DATA GET-WINDOW s\" @@:\z" STR:DATA METHOD
   c s\" setWindow:\z" STR:DATA SET-WINDOW s\" v@:@\z" STR:DATA METHOD
   c s\" sceneDidDisconnect:\z" STR:DATA DISCONNECT s\" v@:@\z" STR:DATA METHOD
   c s\" tapped:\z" STR:DATA TAPPED s\" v@:@\z" STR:DATA METHOD
   c REGISTER-CLASS ;

global
: MAIN ( -- )
   s\" NSAutoreleasePool\z" STR:DATA MAKE {: pool:n :}
   REGISTER
   s\" HabuAppDelegate\z" STR:DATA TEXT {: delegate:n :}
   ARGC ARGV-BASE FFI:>CELL 0 delegate APPLICATION-MAIN {: rc:n :}
   delegate RELEASE pool RELEASE
   rc 0<> if s" UIApplicationMain failed" rc die then ;
;package
