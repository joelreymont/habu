\ file-cut-test.f - a loaded file's end cuts what its compile taught the
\ checker, and a later file's first mention of one of its words reads the
\ word's facts text: test/fixtures/file-cut/words.f's words check and reject
\ here as in their own file. A word this file defined keeps what a file it
\ then loads declared of it, and a word defined under a name such a file
\ undefined takes none of the old word's facts. test/fixtures/file-cut/calls.f
\ calls words.f's families' generated words, typed as in words.f.
require src/lib/test/assert.f
require src/lib/test/eval.f
require test/fixtures/file-cut/words.f
require test/fixtures/file-cut/calls.f

package FILE-CUT-TEST

: DOUBLED ( -- n ) 5 FILECUT:TWICE ;
: TRIPLED ( -- n ) 4 FILECUT:TRIPLE ;
: APPLIED ( -- n ) 5 [: 1 + ;] FILECUT:APPLY ;
: HOOKED ( -- n ) 5 FILECUT:HOOK ;
: SUMMED ( -- n ) 3 4 FILECUT-PAIR:MAKE FILECUT-PAIR:UNMAKE + ;
: COUNTED ( -- n ) 1 FILECUT:TALLY +!  FILECUT:TALLY @ FILECUT:SEVEN + ;
4 FILECUT:CELL-OF FOUR
: MADE ( -- n ) FILECUT:NINE FOUR + ;

s" a definition of an ended file is called" T-LABEL
DOUBLED 10 T=
s" so is its export of another package's word" T-LABEL
TRIPLED 12 T=
s" a word that takes a quotation" T-LABEL
APPLIED 6 T=
s" a deferred word" T-LABEL
HOOKED 6 T=
s" a structure's maker and unmaker" T-LABEL
SUMMED 7 T=
s" a variable and a constant" T-LABEL
COUNTED 8 T=
s" a definer's word and the word this file makes with the definer" T-LABEL
MADE 13 T=

s" a string given to a word of an ended file that takes a number is rejected" T-LABEL
S\" : FCT-BAD ( -- n ) s\" x\" FILECUT:TWICE ;" TEST-EVAL:RC 70 T=
s" so is one given to its export" T-LABEL
S\" : FCT-BAD ( -- n ) s\" x\" FILECUT:TRIPLE ;" TEST-EVAL:RC 70 T=
s" a structure given to it" T-LABEL
s" : FCT-BAD ( -- n ) 3 4 FILECUT-PAIR:MAKE FILECUT:TWICE ;" TEST-EVAL:RC 70 T=
s" a number given as its quotation" T-LABEL
s" : FCT-BAD ( -- n ) 5 FILECUT:NINE FILECUT:APPLY ;" TEST-EVAL:RC 70 T=
s" the number a word its definer made leaves where a string is declared" T-LABEL
s" : FCT-BAD ( -- str ) FILECUT:NINE ;" TEST-EVAL:RC 70 T=

s" a later file's qualified calls of a public family's constructor, maker, unmaker, accessor and AT" T-LABEL
FILECUT:QUALIFIED 33 T=
s" its bare calls under a using" T-LABEL
FILECUT:BARE 50 T=
s" a private family's, called bare in its package" T-LABEL
FILECUT:HIDDEN 30 T=
s" the value a constructor of an ended file's family makes where a number is declared" T-LABEL
s" : FCT-BAD ( -- n ) 2 3 FILECUT-SHAPE:BOX ;" TEST-EVAL:RC 70 T=

\ The text XREF reads at the record of the word named s.
: TEXT-OF ( str -- str )
   XREF-FIND MATCH nullable
      none OF s" " ENDOF
      some OF XREF:EFFECT$ ENDOF
   ;MATCH ;

global
: FCT-SEEK ( str -- ) drop parse-name drop ;   \ fixtures/file-cut/amend.f amends it
public
: FCT-OLD ( n -- ) create , does> ( -- n ) @ ;   \ fixtures/file-cut/retire.f undefines it

\ The second declaration writes the text from what the checker holds of the word.
require test/fixtures/file-cut/amend.f
parses: FCT-SEEK 1
s" a word keeps what a loaded file declared of it when this file declares more" T-LABEL
s" FCT-SEEK" TEXT-OF s" ( str -- ) parses names reads 1 parses 1 " T$=

require test/fixtures/file-cut/retire.f
: FCT-OLD ( n -- n ) 1 + ;
private
s" a word defined under a name a loaded file undefined has none of the old word's facts" T-LABEL
s" FILE-CUT-TEST:FCT-OLD" TEXT-OF s" ( n -- n ) keeps 1 " T$=

T-REPORT
;package
