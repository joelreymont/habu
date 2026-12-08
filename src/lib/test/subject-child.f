\ subject-child.f - the program SUBJECT:RUN starts for each case: it reads a
\ source from standard input to its end and evaluates it closed, with no
\ package open. The source requires whatever it names.

require src/lib/heap.f
require src/lib/source.f
require src/lib/vector.f

HEAP:ALLOCATOR VEC:NEW-BYTES dup SOURCE:READ-STDIN-ALL VEC:BYTES evaluate-closed
