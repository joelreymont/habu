\ sent-die-main.f - its top level keeps a rejection, then ends the process with
\ status 0: the build still fails 70 and names the source.

s" E-SENT-DIE" REJECTION:OPEN  s" kept" REJECTION:EMIT-STR  REJECTION:KEEP
s" " 0 die

: MAIN ( -- ) ;
