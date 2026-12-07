\ own-p2-keyword.f - a design word named after a keyword only a body holding a
\ wide local dispatches; sealed, the name is rejected where it is defined.
package MINE
public
: tuck ( -- n ) 5 ;
: W ( option<n> -- option<n> n ) {: o:option<n> :} o tuck ;
;package
