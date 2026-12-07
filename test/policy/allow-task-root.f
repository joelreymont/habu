\ allow-task-root.f - a task, which reads no source, seals and then sets a root:
\ the record has no place.
require src/lib/adt/result.f
require src/lib/vocabulary.f
require src/lib/task.f

TASK:MIN-STACK TASK:TASK SEALER

: ROOT-SET ( -- ) s" test/policy" VOCABULARY:SOURCE-ROOT! ;
: SEAL ( -- ) VOCABULARY:RESTRICT ['] ROOT-SET catch . 0 TASK:RETURN ;

: JOIN-CODE ( result<n,n> -- n )
   MATCH result ok OF drop 0 ENDOF err OF ENDOF ;MATCH ;

: RUN ( -- ) ['] SEAL SEALER TASK:ACTIVATE  SEALER TASK:JOIN JOIN-CODE . ;
RUN
