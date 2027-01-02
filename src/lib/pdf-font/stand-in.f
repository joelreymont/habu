\ The font drawn in place of one the file does not hold (ISO 32000-2 9.8.1): one
\ of the fourteen standard fonts, found by its name and, where that tells no
\ family, by its descriptor's Flags. No other font of the machine is taken, so a
\ page looks the same on every machine.
require src/lib/pdf.f
require src/lib/vector.f
require src/lib/string.f

package PDF-FONT
private
package STAND-IN
private
ENUM family fixed serif sans ;ENUM
1 constant FIXED-FLAG
2 constant SERIF-FLAG
64 constant ITALIC-FLAG
$40000 constant BOLD-FLAG
\ A subset's tag, six letters and a plus (9.9.2), is no part of the name.
: TAGLESS ( str -- str )
   {: name:str :}
   name STR:LEN 7 > if name STR:DATA 6 + c@ 43 = if
      name 7 name STR:LEN 7 - STR:SLICE exit
   then then name ;
public
\ A raw name in small letters, without its slash and tag.
: LETTERS ( str ^VEC:vector<u8> -- str )
   {: raw:str buf:^ :} buf 0 VEC:RESIZE-N raw buf PDF:NAME+
   buf VEC:BYTES {: name:str :} name STR:LEN 0= if name exit then
   name STR:LEN 0 ?do name STR:DATA i + {: at:^ :} at c@ STR:ASCII-LOWER at c! loop
   name 1 name STR:LEN 1- STR:SLICE TAGLESS ;
private
\ Word gives every font the Flags of a plain one, so the families that come with
\ Windows and Office are known by name.
: NAMED-FAMILY ( str -- family bool )
   {: name:str :}
   name s" courier" STR:CONTAINS? name s" consol" STR:CONTAINS? or
   name s" mono" STR:CONTAINS? or name s" typewriter" STR:CONTAINS? or
   if construct family fixed true exit then
   name s" sans" STR:CONTAINS? name s" arial" STR:CONTAINS? or
   name s" helvetica" STR:CONTAINS? or name s" gothic" STR:CONTAINS? or
   name s" calibri" STR:CONTAINS? or name s" verdana" STR:CONTAINS? or
   name s" tahoma" STR:CONTAINS? or name s" segoe" STR:CONTAINS? or
   name s" trebuchet" STR:CONTAINS? or
   if construct family sans true exit then
   name s" times" STR:CONTAINS? name s" serif" STR:CONTAINS? or
   name s" cambria" STR:CONTAINS? or name s" georgia" STR:CONTAINS? or
   name s" garamond" STR:CONTAINS? or name s" palatino" STR:CONTAINS? or
   name s" antiqua" STR:CONTAINS? or name s" century" STR:CONTAINS? or
   name s" bookman" STR:CONTAINS? or
   if construct family serif true exit then
   construct family sans false ;
: FAMILY ( str n -- family )
   {: name:str flags:n :}
   name NAMED-FAMILY if exit then drop
   flags FIXED-FLAG and 0<> if construct family fixed exit then
   flags SERIF-FLAG and 0<> if construct family serif else construct family sans then ;
: BOLD? ( str n -- bool )
   {: name:str flags:n :}
   name s" bold" STR:CONTAINS? name s" black" STR:CONTAINS? or
   name s" heavy" STR:CONTAINS? or flags BOLD-FLAG and 0<> or ;
: ITALIC? ( str n -- bool )
   {: name:str flags:n :}
   name s" italic" STR:CONTAINS? name s" oblique" STR:CONTAINS? or flags ITALIC-FLAG and 0<> or ;
: STYLED ( bool bool str str str str -- str )
   {: bold:bool italic:bool plain:str slanted:str dark:str both:str :}
   bold if italic if both else dark then else italic if slanted else plain then then ;
public
\ Whether a name tells that the font is one of letters.
: LATIN? ( str -- bool ) NAMED-FAMILY nip ;
\ The file for a name from LETTERS and its Flags; empty for a font of pictures
\ that none of the fourteen shows.
: FILE ( str n -- str )
   {: name:str flags:n :}
   name s" symbol" STR:STARTS-WITH? if s" StandardSymbolsPS.otf" exit then
   name s" zapfdingbats" STR:CONTAINS? if s" D050000L.otf" exit then
   name s" wingdings" STR:CONTAINS? name s" webdings" STR:CONTAINS? or if s" " exit then
   name flags BOLD? name flags ITALIC? name flags FAMILY MATCH family
      fixed OF s" NimbusMonoPS-Regular.otf" s" NimbusMonoPS-Italic.otf"
         s" NimbusMonoPS-Bold.otf" s" NimbusMonoPS-BoldItalic.otf" ENDOF
      serif OF s" NimbusRoman-Regular.otf" s" NimbusRoman-Italic.otf"
         s" NimbusRoman-Bold.otf" s" NimbusRoman-BoldItalic.otf" ENDOF
      sans OF s" NimbusSans-Regular.otf" s" NimbusSans-Italic.otf"
         s" NimbusSans-Bold.otf" s" NimbusSans-BoldItalic.otf" ENDOF
   ;MATCH STYLED ;
;package
;package
