\ export-text.f - an EXPORT in a package that text a definer evaluates opens.
: RQC-TEXT-OPEN ( -- )
   s" package RQC-TEXT-OPENED : RQC-TEXT-NINE ( -- n ) 9 ; public" evaluate-closed ;
RQC-TEXT-OPEN
EXPORT RQC-TEXT-NINE
;package
