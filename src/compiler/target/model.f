\ Build targets: names, profiles and the core contract each resolves to.
require src/core/exit-status.f
require src/lib/string.f
require src/compiler/target.f

package RTARGET
public

ENUM profile-id DERIVE eq
   aarch64-apple-darwin
   aarch64-unknown-linux-gnu
   x86-64-unknown-linux-gnu
   aarch64-pc-windows-msvc
   x86-64-pc-windows-msvc
   wasm32-unknown-unknown
   wasm64-unknown-unknown
   aarch64-apple-ios
;ENUM

ENUM native-profile-id DERIVE eq
   darwin-arm64
   linux-arm64
   linux-x64
   windows-x64
;ENUM

ENUM image DERIVE eq
   macho
   elf
   pe
   wasm
;ENUM

\ none is Wasm's: its programs run on no OS.
ENUM os DERIVE eq
   linux
   macos
   windows
   none
   ios
;ENUM

STRUCTURE resolved-target
   FIELD profile profile-id
   FIELD features CTARGET:features
;STRUCTURE

ENUM core-result
   VARIANT supported FIELD contract CTARGET:contract ;VARIANT
   VARIANT unsupported ;VARIANT
;ENUM

\ A target's platform name, one per target; empty for a profile with none.
: PLATFORM-NAME ( profile-id -- str )
   MATCH profile-id
      aarch64-apple-darwin OF s" macos-aarch64" ENDOF
      aarch64-apple-ios OF s" ios-aarch64" ENDOF
      aarch64-unknown-linux-gnu OF s" linux-aarch64" ENDOF
      x86-64-unknown-linux-gnu OF s" linux-x86-64" ENDOF
      wasm32-unknown-unknown OF s" wasm" ENDOF
      aarch64-pc-windows-msvc OF s" " ENDOF
      x86-64-pc-windows-msvc OF s" windows-x86-64" ENDOF
      wasm64-unknown-unknown OF s" " ENDOF
   ;MATCH ;

private

: PROFILE-ARCH ( profile-id -- CTARGET:arch )
   MATCH profile-id
      aarch64-apple-darwin OF CTARGET-ARCH:AARCH64 ENDOF
      aarch64-apple-ios OF CTARGET-ARCH:AARCH64 ENDOF
      aarch64-unknown-linux-gnu OF CTARGET-ARCH:AARCH64 ENDOF
      x86-64-unknown-linux-gnu OF CTARGET-ARCH:X86-64 ENDOF
      aarch64-pc-windows-msvc OF CTARGET-ARCH:AARCH64 ENDOF
      x86-64-pc-windows-msvc OF CTARGET-ARCH:X86-64 ENDOF
      wasm32-unknown-unknown OF CTARGET-ARCH:WASM ENDOF
      wasm64-unknown-unknown OF CTARGET-ARCH:WASM ENDOF
   ;MATCH ;

: PROFILE-OS ( profile-id -- os )
   MATCH profile-id
      aarch64-apple-darwin OF RTARGET-OS:MACOS ENDOF
      aarch64-apple-ios OF RTARGET-OS:IOS ENDOF
      aarch64-unknown-linux-gnu OF RTARGET-OS:LINUX ENDOF
      x86-64-unknown-linux-gnu OF RTARGET-OS:LINUX ENDOF
      aarch64-pc-windows-msvc OF RTARGET-OS:WINDOWS ENDOF
      x86-64-pc-windows-msvc OF RTARGET-OS:WINDOWS ENDOF
      wasm32-unknown-unknown OF RTARGET-OS:NONE ENDOF
      wasm64-unknown-unknown OF RTARGET-OS:NONE ENDOF
   ;MATCH ;

: PROFILE-PTR ( profile-id -- CTARGET:ptr-width )
   MATCH profile-id
      wasm32-unknown-unknown OF CTARGET-PTR--WIDTH:BITS32 ENDOF
      wasm64-unknown-unknown OF CTARGET-PTR--WIDTH:BITS64 ENDOF
      aarch64-apple-darwin OF CTARGET-PTR--WIDTH:BITS64 ENDOF
      aarch64-apple-ios OF CTARGET-PTR--WIDTH:BITS64 ENDOF
      aarch64-unknown-linux-gnu OF CTARGET-PTR--WIDTH:BITS64 ENDOF
      x86-64-unknown-linux-gnu OF CTARGET-PTR--WIDTH:BITS64 ENDOF
      aarch64-pc-windows-msvc OF CTARGET-PTR--WIDTH:BITS64 ENDOF
      x86-64-pc-windows-msvc OF CTARGET-PTR--WIDTH:BITS64 ENDOF
   ;MATCH ;

: PROFILE-IMAGE ( profile-id -- image )
   MATCH profile-id
      aarch64-apple-darwin OF RTARGET-IMAGE:MACHO ENDOF
      aarch64-apple-ios OF RTARGET-IMAGE:MACHO ENDOF
      aarch64-unknown-linux-gnu OF RTARGET-IMAGE:ELF ENDOF
      x86-64-unknown-linux-gnu OF RTARGET-IMAGE:ELF ENDOF
      aarch64-pc-windows-msvc OF RTARGET-IMAGE:PE ENDOF
      x86-64-pc-windows-msvc OF RTARGET-IMAGE:PE ENDOF
      wasm32-unknown-unknown OF RTARGET-IMAGE:WASM ENDOF
      wasm64-unknown-unknown OF RTARGET-IMAGE:WASM ENDOF
   ;MATCH ;

: PROFILE-ENDIAN ( profile-id -- CTARGET:endian )
   drop CTARGET-ENDIAN:LITTLE ;

: DEFAULT-FEATURES ( profile-id -- CTARGET:features )
   MATCH profile-id
      wasm32-unknown-unknown OF CTARGET:F-BASE CTARGET:F-SCALAR-FP CTARGET:WITH ENDOF
      wasm64-unknown-unknown OF CTARGET:F-BASE CTARGET:F-SCALAR-FP CTARGET:WITH ENDOF
      aarch64-apple-darwin OF CTARGET:F-BASE CTARGET:F-FP CTARGET:WITH ENDOF
      aarch64-apple-ios OF CTARGET:F-BASE CTARGET:F-FP CTARGET:WITH ENDOF
      aarch64-unknown-linux-gnu OF CTARGET:F-BASE CTARGET:F-FP CTARGET:WITH ENDOF
      x86-64-unknown-linux-gnu OF CTARGET:F-BASE CTARGET:F-FP CTARGET:WITH ENDOF
      aarch64-pc-windows-msvc OF CTARGET:F-BASE CTARGET:F-FP CTARGET:WITH ENDOF
      x86-64-pc-windows-msvc OF CTARGET:F-BASE CTARGET:F-FP CTARGET:WITH ENDOF
   ;MATCH ;

: LABEL ( profile-id -- str )
   MATCH profile-id
      aarch64-apple-darwin OF s" aarch64-apple-darwin" ENDOF
      aarch64-apple-ios OF s" aarch64-apple-ios" ENDOF
      aarch64-unknown-linux-gnu OF s" aarch64-unknown-linux-gnu" ENDOF
      x86-64-unknown-linux-gnu OF s" x86_64-unknown-linux-gnu" ENDOF
      aarch64-pc-windows-msvc OF s" aarch64-pc-windows-msvc" ENDOF
      x86-64-pc-windows-msvc OF s" x86_64-pc-windows-msvc" ENDOF
      wasm32-unknown-unknown OF s" wasm32-unknown-unknown" ENDOF
      wasm64-unknown-unknown OF s" wasm64-unknown-unknown" ENDOF
   ;MATCH ;

: NAME? ( str str -- bool ) STR:= ;

\ Q runs on each profile, in declaration order.
: EACH-PROFILE ( R [ R profile-id -- R ] -- R )
   {: q :}
   RTARGET-PROFILE--ID:AARCH64-APPLE-DARWIN q execute
   RTARGET-PROFILE--ID:AARCH64-UNKNOWN-LINUX-GNU q execute
   RTARGET-PROFILE--ID:X86-64-UNKNOWN-LINUX-GNU q execute
   RTARGET-PROFILE--ID:AARCH64-PC-WINDOWS-MSVC q execute
   RTARGET-PROFILE--ID:X86-64-PC-WINDOWS-MSVC q execute
   RTARGET-PROFILE--ID:WASM32-UNKNOWN-UNKNOWN q execute
   RTARGET-PROFILE--ID:WASM64-UNKNOWN-UNKNOWN q execute
   RTARGET-PROFILE--ID:AARCH64-APPLE-IOS q execute ;

\ The profile found and true; else p and true when NAMES spells p as the name.
: FIND-STEP ( profile-id bool profile-id str [ profile-id -- str ] -- profile-id bool )
   {: found:profile-id hit:bool p:profile-id name:str names :}
   hit if found true exit then
   p names execute {: s:str :}
   s STR:LEN 0<> s name NAME? and if p true exit then
   found false ;

\ The profile NAMES spells as the name and true; else false over a filler.
: FIND ( str [ profile-id -- str ] -- profile-id bool )
   {: name:str names :}
   RTARGET-PROFILE--ID:AARCH64-APPLE-DARWIN false
   [: name names FIND-STEP ;] EACH-PROFILE ;

\ A platform name's profile and true; else false over a filler profile the caller drops.
: PLATFORM ( str -- profile-id bool )
   ['] PLATFORM-NAME FIND ;

\ A platform name's or a triple's profile and true; else false over a filler.
: PROFILE ( str -- profile-id bool )
   {: name:str :}
   name PLATFORM if true exit then drop
   name ['] LABEL FIND ;

\ Writes a comma before the name unless it is the first; an empty name is skipped.
: SAY-ITEM ( bool str -- bool )
   {: more:bool s:str :}
   s STR:LEN 0= if more exit then
   more if s" , " REJECTION:EMIT-STR then
   s REJECTION:EMIT-STR true ;

: SAY-NAMES ( -- )
   false [: PLATFORM-NAME SAY-ITEM ;] EACH-PROFILE
   [: LABEL SAY-ITEM ;] EACH-PROFILE drop ;

\ The name came from a caller at run time, so the rejection has no source token.
: UNKNOWN ( str -- )
   {: name:str :}
   s" E-UNKNOWN-TARGET" REJECTION:OPEN
   96 REJECTION:EMIT1  name REJECTION:EMIT-STR  96 REJECTION:EMIT1
   s"  is not a target Habu knows" REJECTION:EMIT-STR
   s" targets" REJECTION:NOTE  SAY-NAMES
   REJECTION:HELP
   s" name one of the targets listed, as `aarch64-unknown-linux-gnu`"
   REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: DETECT-NATIVE-PROFILE ( -- native-profile-id )
   HB-TARGET-LINUX? HB-TARGET-ARM64? and if
      RTARGET-NATIVE--PROFILE--ID:LINUX-ARM64 exit
   then
   HB-TARGET-MACOS? HB-TARGET-ARM64? and if
      RTARGET-NATIVE--PROFILE--ID:DARWIN-ARM64 exit
   then
   HB-TARGET-LINUX? HB-TARGET-X86-64? and if
      RTARGET-NATIVE--PROFILE--ID:LINUX-X64 exit
   then
   HB-TARGET-WINDOWS? HB-TARGET-X86-64? and if
      RTARGET-NATIVE--PROFILE--ID:WINDOWS-X64 exit
   then
   s" rtarget: the engine was built for no host it knows" EXIT-STATUS:INTERNAL die ;

: NATIVE-PROFILE ( native-profile-id -- profile-id )
   MATCH native-profile-id
      darwin-arm64 OF RTARGET-PROFILE--ID:AARCH64-APPLE-DARWIN ENDOF
      linux-arm64 OF RTARGET-PROFILE--ID:AARCH64-UNKNOWN-LINUX-GNU ENDOF
      linux-x64 OF RTARGET-PROFILE--ID:X86-64-UNKNOWN-LINUX-GNU ENDOF
      windows-x64 OF RTARGET-PROFILE--ID:X86-64-PC-WINDOWS-MSVC ENDOF
   ;MATCH ;

: FEATURES@ ( resolved-target -- CTARGET:features )
   RTARGET-RESOLVED--TARGET:UNMAKE nip ;

public

\ True for a platform name, one per target; false for a triple.
: PLATFORM? ( str -- bool ) PLATFORM nip ;

: RESOLVE ( str -- resolved-target )
   {: name:str :}
   name PROFILE 0= if drop name UNKNOWN then
   dup DEFAULT-FEATURES RTARGET-RESOLVED--TARGET:MAKE ;

: PROFILE@ ( resolved-target -- profile-id )
   RTARGET-RESOLVED--TARGET:UNMAKE drop ;

: ARCH@ ( resolved-target -- CTARGET:arch )
   PROFILE@ PROFILE-ARCH ;

: OS@ ( resolved-target -- os )
   PROFILE@ PROFILE-OS ;

\ The file format the target's programs are written in.
: IMAGE@ ( resolved-target -- image )
   PROFILE@ PROFILE-IMAGE ;

: PROFILE$ ( resolved-target -- str )
   PROFILE@ LABEL ;

: SAME? ( resolved-target resolved-target -- bool )
   {: x:resolved-target y:resolved-target :}
   x PROFILE@ y PROFILE@ RTARGET-PROFILE--ID:EQ
   x FEATURES@ y FEATURES@ CTARGET-FEATURES:EQ and ;

: HOST-TARGET ( -- resolved-target )
   DETECT-NATIVE-PROFILE NATIVE-PROFILE dup DEFAULT-FEATURES RTARGET-RESOLVED--TARGET:MAKE ;

: CORE ( resolved-target -- core-result )
   {: target:resolved-target :}
   target PROFILE@ {: p:profile-id :}
   p PROFILE-ARCH
   p MATCH profile-id
      aarch64-apple-darwin OF CTARGET-ABI:AAPCS64-DARWIN ENDOF
      aarch64-apple-ios OF CTARGET-ABI:AAPCS64-DARWIN ENDOF
      aarch64-unknown-linux-gnu OF CTARGET-ABI:AAPCS64-LINUX ENDOF
      x86-64-unknown-linux-gnu OF CTARGET-ABI:SYSV-AMD64 ENDOF
      wasm32-unknown-unknown OF CTARGET-ABI:HABU-WASM-CELL64-V1 ENDOF
      wasm64-unknown-unknown OF CTARGET-ABI:HABU-WASM-CELL64-V1 ENDOF
      aarch64-pc-windows-msvc OF drop RTARGET-CORE--RESULT:UNSUPPORTED exit ENDOF
      x86-64-pc-windows-msvc OF CTARGET-ABI:WINDOWS-X64 ENDOF
   ;MATCH
   p PROFILE-ENDIAN p PROFILE-PTR target FEATURES@ CTARGET:CONTRACT
   RTARGET-CORE--RESULT:SUPPORTED ;

;package
