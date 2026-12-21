\ http-param-test.f - HTTP-PARAM:VALUE$ on Content-Type and Content-Disposition
\ values, read leniently: token and quoted values, a ";" inside quotes,
\ quoted-pairs, obs-text and a CTL, unquoted values with inner SP, the name's
\ case, the first of two, OWS around ";" and "=", the parameters skipped, and
\ the absent, bare, empty and unclosed cases, which answer empty. HTTP-PARAM:RAW$
\ on a quoted value, one holding a quoted-pair, which it keeps, an unquoted one
\ and an absent one.
\ Run: bin/hb --load src/lib/net/http-param-test.f

require src/lib/string.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/test/assert.f
require src/lib/net/http-param.f

package HTTP-PARAM-TEST
private

TYPED-VARIABLE OUT ^VEC:vector<u8>

: ASK ( str str str -- ) {: h:str name:str want:str :}
   h T-LABEL
   h name OUT @ HTTP-PARAM:VALUE$ want T$= ;

: ASK-RAW ( str str str -- ) {: h:str name:str want:str :}
   h T-LABEL
   h name HTTP-PARAM:RAW$ want T$= ;

: VALUES ( -- )
   s" text/html; charset=utf-8" s" charset" s" utf-8" ASK
   s\" text/html;charset=\"windows-1251\"" s" charset"
      s" windows-1251" ASK
   s\" attachment; filename=\"a;b.pdf\"; size=3" s" filename"
      s" a;b.pdf" ASK
   s\" attachment; filename=\"a;b.pdf\"; size=3" s" size" s" 3" ASK
   s\" attachment; filename=\"a\\\"b\"" s" filename" s\" a\"b" ASK
   s\" attachment; filename=\"a\\\\b\"" s" filename" s\" a\\b" ASK
   \ Servers send Windows paths unescaped, so a "\" before any byte but DQUOTE
   \ or "\" is kept.
   s\" attachment; filename=\"T:\\a\\b\\c.docx\"" s" filename"
      s\" T:\\a\\b\\c.docx" ASK
   s\" attachment; filename=\"a\\xb\"" s" filename" s\" a\\xb" ASK
   s\" attachment; filename=\"R\xE8glement.pdf\"" s" filename"
      s\" R\xE8glement.pdf" ASK
   s\" attachment; filename=\"a\x01b.pdf\"" s" filename"
      s\" a\x01b.pdf" ASK
   s\" attachment; filename=R\xE8glement.pdf" s" filename"
      s\" R\xE8glement.pdf" ASK
   s\" attachment; filename=R\xC3\xA8glement.pdf" s" filename"
      s\" R\xC3\xA8glement.pdf" ASK
   s\" attachment; filename=R\xE8glement.pdf; filename*=UTF-8''Cahier%20des%20charges.pdf"
      s" filename*" s" UTF-8''Cahier%20des%20charges.pdf" ASK
   s" text/html; Charset=UTF-8" s" charset" s" UTF-8" ASK
   s" a; charset=x; charset=y" s" charset" s" x" ASK
   s" text/plain; charset=utf-8 x" s" charset" s" utf-8 x" ASK ;

: SPACING ( -- )
   s" text/html ; charset=utf-8 ;q=1" s" charset" s" utf-8" ASK
   s\" text/html;\t;  charset=utf-8\t" s" charset" s" utf-8" ASK
   s" text/html; q=1 ; charset=utf-8;" s" charset" s" utf-8" ASK
   s" text/html; charset =utf-8" s" charset" s" utf-8" ASK
   s" text/html; charset= utf-8" s" charset" s" utf-8" ASK
   s\" attachment; filename = \"s.pdf\"" s" filename" s" s.pdf" ASK ;

: SKIPPED ( -- )
   s" text/plain; x=; charset=utf-8" s" charset" s" utf-8" ASK
   s" attachment; inline; filename=a.pdf" s" filename" s" a.pdf" ASK ;

: EMPTY ( -- )
   s" text/html; charset=utf-8" s" boundary" s" " ASK
   s" text/plain" s" charset" s" " ASK
   s" text/plain; charset=" s" charset" s" " ASK
   s\" text/plain; charset=\"\"" s" charset" s" " ASK
   s\" attachment; filename=\"abc" s" filename" s" " ASK
   s\" attachment; x=\"a; filename=b.pdf" s" filename" s" " ASK
   s\" attachment; filename=\"a.pdf\" filename*=UTF-8''b.pdf" s" filename*"
      s" " ASK
   s" text/plain; charset=utf-8" s" " s" " ASK
   s" text/plain;; charset=utf-8" s" " s" " ASK
   s" text/plain; =utf-8" s" " s" " ASK ;

: RAW ( -- )
   s\" attachment; filename=\"a\\\"b.pdf\"" s" filename"
      s\" a\\\"b.pdf" ASK-RAW
   s" text/plain; charset=utf-8" s" charset" s" utf-8" ASK-RAW
   s" text/plain" s" charset" s" " ASK-RAW ;

public

: RUN ( -- )
   T-RESET
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW OUT !
   VALUES  SPACING  SKIPPED  EMPTY  RAW
   OUT @ VEC:DELETE
   T-REPORT ;

;package

HTTP-PARAM-TEST:RUN
