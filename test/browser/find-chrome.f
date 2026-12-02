\ find-chrome.f - TEST-CHROME: the Google Chrome executable the browser tests
\ drive. FIND looks for macOS's application in /Applications, then
\ google-chrome on PATH, then google-chrome-stable on PATH, the only name some
\ Linux packages install, then chrome on PATH, the name Chrome for Testing's
\ executable carries. It never takes chromium: a snap build keeps its own /tmp,
\ where a profile CHROME's CLOSE removed would stay, and passes falsely.
\ STORAGE CLASS. Stateless: the caller owns the buffer FIND writes.

require src/lib/string.f
require src/lib/fs.f
require src/lib/adt/option.f
require src/lib/process-env.f

package TEST-CHROME
private

: MAC ( -- str )
   s" /Applications/Google Chrome.app/Contents/MacOS/Google Chrome" ;

\ The command's path on PATH written at the address, its length; else 0.
: ON-PATH ( str ^u8 -- n )
   FIND-EXECUTABLE MATCH option
      none OF 0 ENDOF
      some OF ENDOF
   ;MATCH ;

public

\ Chrome's path written into the PATH-CAP-byte buffer, its length; else 0.
: FIND ( ^u8 -- n )
   {: dst:^ :}
   MAC FS:EXISTS? if
      MAC {: m:str :}
      m STR:DATA dst m STR:LEN BYTE-COPY m STR:LEN exit
   then
   s" google-chrome" dst ON-PATH {: n:n :}
   n 0<> if n exit then
   s" google-chrome-stable" dst ON-PATH {: m:n :}
   m 0<> if m exit then
   s" chrome" dst ON-PATH ;

;package
