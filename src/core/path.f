\ path.f - the engine's C paths: one capacity, one copier, one shared scratch,
\ a C string's length, a path's root.
\
\ PATH-CAP is the tree's one path capacity, in bytes without the NUL: a path one
\ layer accepts every layer accepts. PATHZ copies (a,u) into the room bytes at d
\ and appends the NUL, so src/core and src/habu write no terminator of their
\ own. A path holding a 0 byte, which the OS would read short, is E-PATH-NUL.
\ Every guard throws, never dies: every file reader opens through here and a
\ caller must get a catchable rejection. The negative check is the memory guard:
\ for u < 0 the copy loop never runs and `0 d u + c!` writes before the buffer.
\ The checker models PATHZ and PATH0 with a stack effect only, so it does not
\ see these throws.
7134 constant E-PATH-RANGE   \ path length negative, or no room for it and its NUL
7165 constant E-PATH-NUL     \ a path holds a 0 byte, which would end it early
: PATHZ ( str ^u8 n -- )
   {: s:str d:^ room :}
   s STR:LEN 0 < IF E-PATH-RANGE throw THEN
   s STR:LEN room >= IF E-PATH-RANGE throw THEN
   0 BEGIN dup s STR:LEN < WHILE
      dup s STR:DATA + c@  dup 0= IF E-PATH-NUL throw THEN  over d + c!  1 +
   REPEAT drop  0 d s STR:LEN + c! ;
create PZB PATH-CAP 1 + allot

: ZBYTE@ ( ^u8 n -- u8 )
   + c@ ;

: ZLEN ( ^u8 -- n )
   0 begin 2dup ZBYTE@ 0= 0= while 1 + repeat swap drop ;

: PATH0 ( str -- ^u8 )
   {: s:str :}
   s PZB PATH-CAP 1 + PATHZ  PZB ;     \ shared scratch

\ A path's root. Win32 takes \ as well as / between components; Habu writes /.
\ A root's bytes: on Windows `C:\` 3, drive-relative `C:` 2, `\\srv\share\`,
\ `\\srv\share` or `\\?\UNC\srv\share\` its whole length; then a leading
\ separator 1, else 0.
package PATH-ROOT

global

: PATH-SEP? ( n -- bool ) {: c :}
   c 47 = if STR:TRUE exit then
   HB-TARGET-WINDOWS? c [char] \ = and ;

private

: DRIVE? ( str -- bool )
   {: s:str :}
   s STR:LEN 2 < if STR:FALSE exit then
   s STR:DATA c@ $20 or {: c :}
   c [char] a >= c [char] z <= and
   s STR:DATA 1+ c@ [char] : = and ;

: SEP-FROM ( str n -- n )
   {: s:str i :}
   i begin dup s STR:LEN < while
      dup s STR:DATA + c@ PATH-SEP? if exit then
      1+
   repeat ;

: SHARE-END ( str n -- n )
   {: s:str i :}
   s i SEP-FROM {: srv :}
   srv i = srv s STR:LEN = or if 0 exit then
   s srv 1+ SEP-FROM {: shr :}
   shr srv 1+ = if 0 exit then
   shr s STR:LEN < if shr 1+ else shr then ;

\ Whether a UNC path's server is `?` or `.` and its share `UNC`, any case.
: DEVICE-UNC? ( str -- bool )
   {: s:str :}
   s STR:LEN 7 < if STR:FALSE exit then
   s STR:LEN 7 > if s STR:DATA 7 + c@ PATH-SEP? 0= if STR:FALSE exit then then
   s STR:DATA 2 + c@ {: c :}
   c [char] ? = c [char] . = or 0= if STR:FALSE exit then
   s STR:DATA 3 + c@ PATH-SEP? 0= if STR:FALSE exit then
   s STR:DATA 4 + 3 >str s" UNC" STR:=CI ;

: UNC-END ( str -- n )
   {: s:str :}
   s STR:LEN 2 < if 0 exit then
   s STR:DATA c@ PATH-SEP? 0= if 0 exit then
   s STR:DATA 1+ c@ PATH-SEP? 0= if 0 exit then
   s DEVICE-UNC? if s 8 SHARE-END exit then
   s 2 SHARE-END ;

: WINDOWS-ROOT-END ( str -- n )
   {: s:str :}
   s DRIVE? 0= if s UNC-END exit then
   s STR:LEN 2 = if 2 exit then
   s STR:DATA 2 + c@ PATH-SEP? if 3 else 2 then ;

global

: PATH-ROOT-END ( str -- n )
   {: s:str :}
   HB-TARGET-WINDOWS? if
      s WINDOWS-ROOT-END dup 0 > if exit then drop
   then
   s STR:LEN 0 > if s STR:DATA c@ PATH-SEP? if 1 exit then then
   0 ;

\ An absolute path's root as one directory name, and the rest from the separator after it:
\ `/a/b` `` and `/a/b`; `C:/a/b` `C` and `/a/b`; `//srv/share/a` `UNC` and `/srv/share/a`.
: PATH-ROOT-NAME ( str -- str str )
   {: s:str :}
   HB-TARGET-WINDOWS? if
      s DRIVE? if  s STR:DATA 1 >str  s STR:DATA 2 +  s STR:LEN 2 - >str  exit then
      s UNC-END 0 > if  s" UNC"  s STR:DATA 1+  s STR:LEN 1- >str  exit then
   then
   s STR:DATA 0 >str  s ;

\ Whether s names one place whatever the working directory: on Windows its root
\ is a drive and a separator or a UNC share, since `\x` and `C:x` hang on the
\ current drive and directory.
: PATH-ABSOLUTE? ( str -- bool )
   {: s:str :}
   HB-TARGET-WINDOWS? if
      s DRIVE? if s WINDOWS-ROOT-END 3 = exit then
      s UNC-END 0 > exit
   then
   s PATH-ROOT-END 0 > ;

;package
