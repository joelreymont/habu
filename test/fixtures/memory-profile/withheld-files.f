\ withheld-files.f - a does> definer withheld in a multi-error window, then
\ files.f's sixteen loads. test/memory-profile.f runs it.
CHECK:MULTI-ERR-BEGIN
: WH-BAD ( n -- n ) drop ;
: WH-DEFINER ( n -- ) WH-BAD drop create 0 , does> ( -- n ) @ ;
CHECK:MULTI-ERR-END drop
include test/fixtures/memory-profile/files.f
