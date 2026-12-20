\ program-id.f - a built program's identity, which hb-build lays in its image:
\ FINGERPRINT, the SHA-256 fold, as 64 lower-case hex digits, of the building
\ hb's sources fingerprint and each source file of the program's build, its
\ path and its bytes: the program and the Habu that built it, not data a
\ program reads while it builds (src/lib/embed.f); a tree moved whole keeps it.
\ VERSION is hb-build's `--program-version` text. Both are empty in a program
\ hb runs from source, and VERSION when the option is not given. hb's own build
\ identity is `hb --version` and `hb --sources`.

require src/lib/string.f

package PROGRAM-ID
public

\ The most bytes VERSION holds; hb-build rejects a longer `--program-version`.
128 constant VERSION-CAP

private

64 constant FINGERPRINT-CAP
create FINGERPRINT-BUF FINGERPRINT-CAP allot
variable FINGERPRINT-U
create VERSION-BUF VERSION-CAP allot
variable VERSION-U

public

: FINGERPRINT ( -- str ) FINGERPRINT-BUF FINGERPRINT-U @ >str ;
: VERSION ( -- str ) VERSION-BUF VERSION-U @ >str ;

\ The build's end file sets these in the image, never at process startup.
: FINGERPRINT! ( str -- ) {: s:str :}
   s STR:LEN FINGERPRINT-CAP min {: n:n :}
   s STR:DATA FINGERPRINT-BUF n BYTE-COPY
   n FINGERPRINT-U ! ;

: VERSION! ( str -- ) {: s:str :}
   s STR:LEN VERSION-CAP min {: n:n :}
   s STR:DATA VERSION-BUF n BYTE-COPY
   n VERSION-U ! ;

;package
