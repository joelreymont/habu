\ Prints many lines, each in writes of its own.
: LINES ( -- ) 100 0 ?do s" line" type space i . loop ;
LINES
