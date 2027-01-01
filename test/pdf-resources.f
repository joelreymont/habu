\ The fonts, graphics states and Forms a page's and its Forms' names find. Each
\ shown string logs its font, H for Helvetica or C for Courier, and line width.
require test/pdf-fixture.f
require src/lib/pdf-font.f
require src/lib/pdf-text.f
require src/lib/pdf-graphics.f
require src/lib/pdf.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/test/assert.f

package PDF-RESOURCES-TEST
private
: LOG ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^PDF-FONT:fonts ^VEC:vector<u8> -- r )
   {: raw:str g:^ m:PDF-GRAPHICS:matrix fonts:^ out:^ :}
   fonts g PDF--TEXT-TEXT--STATE:FONT @ PDF-FONT:METRICS {: name:str up:r down:r known:bool :}
   name STR:DATA 1+ c@ >U8 out VEC:PUSH c!
   g PDF--TEXT-TEXT--STATE:PAINT PDF--GRAPHICS-STYLE:WIDTH @ f>s 48 + >U8 out VEC:PUSH c! 0.0 ;
: VISIT ( ^PDF:index ^PDF:page ^PDF-FONT:fonts ^VEC:vector<u8> bool -- )
   {: ix:^ p:^ fonts:^ out:^ painted:bool :} out 0 VEC:RESIZE-N
   painted if
      ix p [: fonts PDF-FONT:RESOLVE ;] [: fonts out LOG ;]
      [: drop drop 2drop ;] [: 2drop drop ;] [: drop ;] PDF-TEXT:PAGE-VISIT-PAINTED
   else
      ix p [: fonts PDF-FONT:RESOLVE ;] [: fonts out LOG ;]
      [: drop drop 2drop ;] [: 2drop ;] [: drop ;] PDF-TEXT:PAGE-VISIT-CHECKED
   then ;
: BOTH ( ^PDF:index ^PDF:page str ^ARENA:arena -- )
   {: ix:^ p:^ want:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   ix p a PDF-FONT:OPEN {: fonts:^ :}
   [: ix p fonts out false VISIT out VEC:BYTES want T$=
      ix p fonts out true VISIT out VEC:BYTES want T$= ;]
   [: fonts PDF-FONT:CLOSE ;] finally ;
: CASE-OF ( str str str str str ^ARENA:arena -- ^PDF:index )
   {: body:str resources:str first:str second:str shared:str a:^ :}
   body resources s" /G gs BT /F1 10 Tf (A) Tj ET" first second shared a PDF-FIXTURE:SCOPES-DOCUMENT
   VEC:BYTES a PDF:INDEX ;
: SHOWS ( str str str str str str ^ARENA:arena -- )
   {: want:str body:str resources:str first:str second:str shared:str a:^ :}
   body resources first second shared a CASE-OF {: ix:^ :}
   ix [: ix swap want a BOTH ;] PDF:PAGES-EACH 1 T= ;
: THROWS ( n str str ^ARENA:arena -- )
   {: want:n body:str resources:str a:^ :}
   [: s" " body resources s" " s" " s" null" a SHOWS ;] catch want T= ;

: PAGE$ ( -- str )
   s" << /Font << /F1 8 0 R >> /ExtGState << /G << /LW 2 >> >> /XObject << /A 10 0 R /#42 11 0 R /Unused 99 0 R /Odd#G 99 0 R >> >>" ;
: OWN$ ( -- str )
   s" /Resources << /Font << /F#31 9 0 R >> /ExtGState << /#47 << /LW 3 >> >> >>" ;
: SCOPES ( ^ARENA:arena -- )
   {: a:^ :}
   \ Form B has no Resources, so the page's serve it.
   s" H1C3H2C3H1" s" BT /F1 10 Tf (A) Tj ET /A Do /B Do /#41 Do BT /F#31 10 Tf (A) Tj ET"
   PAGE$ OWN$ s" " s" null" a SHOWS
   \ Both Forms name one indirect Resources, whose F1 is not the page's.
   s" C4H1C4" s" /A Do BT /F1 10 Tf (A) Tj ET /B Do"
   s" << /Font << /F1 8 0 R >> /XObject << /A 10 0 R /B 11 0 R >> >>"
   s" /Resources 14 0 R" s" /Resources 14 0 R"
   s" << /Font << /F1 9 0 R >> /ExtGState << /G << /LW 4 >> >> >>" a SHOWS ;
: TWICE ( ^ARENA:arena -- )
   {: a:^ :}
   PDF:E-SYNTAX s" " s" << /Font << /F1 8 0 R /F#31 9 0 R >> >>" a THROWS
   PDF:E-SYNTAX s" " s" << /Font << /F1 8 0 R /F#G 9 0 R >> >>" a THROWS
   PDF:E-SYNTAX s" /A Do" s" << /XObject << /A 10 0 R /B 11 0 R /#41 11 0 R >> >>" a THROWS
   PDF:E-SYNTAX s" /G gs" s" << /ExtGState << /G << >> /G << >> >> >>" a THROWS
   PDF:E-REFERENCE s" /C Do" s" << /XObject << /A 10 0 R /A 11 0 R >> >>" a THROWS
   s" H2" s" /B Do"
   s" << /Font << /F1 8 0 R >> /ExtGState << /G << /LW 2 >> >> /XObject << /A 10 0 R /B 11 0 R /A 11 0 R >> >>"
   s" " s" " s" null" a SHOWS ;

: RETURN-IN ( ^PDF:index ^PDF:page ^PDF-FONT:fonts ^ARENA:arena -- )
   {: ix:^ p:^ fonts:^ a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   2 0 do
      [: ix p fonts out false VISIT ;] catch PDF:E-SYNTAX T=
      out VEC:BYTES s" H1" T$=
      s" /F1" p PDF-PAGE:RESOURCES @ fonts PDF-FONT:RESOLVE 0 T=
   loop ;
: RETURN-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena -- )
   {: ix:^ p:^ a:^ :}
   ix p a PDF-FONT:OPEN {: fonts:^ :}
   [: ix p fonts a RETURN-IN ;] [: fonts PDF-FONT:CLOSE ;] finally ;
\ Form A's Font dictionary breaks off after /F1, which must not be found in it.
: RETURNED ( str ^ARENA:arena -- )
   {: broken:str a:^ :}
   s" BT /F1 10 Tf (A) Tj ET /A Do"
   s" << /Font << /F1 8 0 R >> /ExtGState << /G << >> >> /XObject << /A 10 0 R >> >>"
   broken s" " s" << /F1 9 0 R 5 /F2 >>" a CASE-OF {: ix:^ :}
   ix [: ix swap a RETURN-PAGE ;] PDF:PAGES-EACH 1 T= ;
: RUN ( -- )
   ARENA:NEW {: a:^ :}
   [: a SCOPES a TWICE
      s" /Resources << /Font 14 0 R /ExtGState << /G << >> >> >>" a RETURNED
      s" /Resources << /Font << /F1 9 0 R /F1 8 0 R >> /ExtGState << /G << >> >> >>" a RETURNED ;]
   [: a ARENA:RELEASE ;] finally T-REPORT ;
RUN
;package
