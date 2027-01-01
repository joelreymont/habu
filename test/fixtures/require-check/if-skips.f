\ if-skips.f - a `(` and a bad string escape a false `[if]` skips.
false [if] ( [then]
false [if] s\" \xZZ" [then]
1 drop
