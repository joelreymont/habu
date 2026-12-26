\ The float primitive case sets as data, one per float entry of src/habu/prims.f
\ in table order, as test/prim-cases.f holds the integer entries; the file
\ defines no word. Columns are integers: a runner passes each input through s>f
\ and each real answer through f>s, except s>f's input and f>s's answer. A flag
\ is 0 or 1.

\ A runner includes the file (never require) with CASES, ;CASES and the shapes
\ RRR-R ( n n n n -- ), NN-N NN-F RR-R RR-F ( n n n -- ) and N-N N-F R-R R-F
\ R-N N-R ( n n -- ) in scope; NN-N, NN-F, N-N and N-F mean what they mean in
\ prim-cases.f.

\ RRR-R, RR-R and R-R cases are a double's bits in and out. A NaN answer
\ written $7FF8000000000000 is checked only as a NaN, since the NaN an
\ operation makes or passes has the target's sign and payload (docs/xcomp.md
\ "The NaN an operation makes"); every other answer, a NaN fnegate or fabs
\ makes by changing only the sign bit included, is checked by its bits.
\ RR-F cases are two doubles' bits in and a flag out, R-F cases one double's.
\ R-N cases are a double's bits in and an integer out, checked by its bits.
\ N-R cases are an integer in, an f32's bits for `widen`, and a double's bits
\ out, checked as RR-R's answers are.

0 CASES f+
           3           4                   7  NN-N
          -3           4                   1  NN-N
           0           0                   0  NN-N
  $7FF0000000000000  $FFF0000000000000  $7FF8000000000000  RR-R
                  0  $FFF8000000000000  $7FF8000000000000  RR-R
;CASES

0 CASES f-
           7           4                   3  NN-N
           4           7                  -3  NN-N
  $7FF0000000000000  $7FF0000000000000  $7FF8000000000000  RR-R
  $FFF8000000000000                  0  $7FF8000000000000  RR-R
;CASES

0 CASES f*
           6           7                  42  NN-N
          -6           7                 -42  NN-N
                  0  $7FF0000000000000  $7FF8000000000000  RR-R
  $7FF8000000000001  $FFF8000000000002  $7FF8000000000000  RR-R
;CASES

0 CASES f/
          12           3                   4  NN-N
         -12           3                  -4  NN-N
                  0                  0  $7FF8000000000000  RR-R
;CASES

0 CASES fnegate
           5                              -5  N-N
          -5                               5  N-N
                  0                     $8000000000000000  R-R
  $8000000000000000                                     0  R-R
  $7FF0000000000000                     $FFF0000000000000  R-R
  $FFF0000000000000                     $7FF0000000000000  R-R
  $7FF8000000000001                     $FFF8000000000001  R-R
  $FFF8000000000001                     $7FF8000000000001  R-R
                  1                     $8000000000000001  R-R
  $4014000000000000                     $C014000000000000  R-R
;CASES

0 CASES fabs
          -5                               5  N-N
           5                               5  N-N
                  0                                     0  R-R
  $8000000000000000                                     0  R-R
  $7FF0000000000000                     $7FF0000000000000  R-R
  $FFF0000000000000                     $7FF0000000000000  R-R
  $7FF8000000000001                     $7FF8000000000001  R-R
  $FFF8000000000001                     $7FF8000000000001  R-R
  $8000000000000001                                     1  R-R
  $C014000000000000                     $4014000000000000  R-R
;CASES

0 CASES fsqrt
          16                               4  N-N
           0                               0  N-N
  $BFF0000000000000                     $7FF8000000000000  R-R
  $FFF8000000000000                     $7FF8000000000000  R-R
;CASES

\ Each answer is x*y + z worked out exactly and rounded once to nearest even.
\ Where `f*` then `f+` answers otherwise, a comment gives that answer.
0 CASES fma
\ 2^-104; f* then f+: 0.
$3FF0000000000001 $3FF0000000000001 $BFF0000000000002 $3970000000000000  RRR-R
$4008000000000000 $4010000000000000 $C028000000000000                 0  RRR-R
$C008000000000000 $4010000000000000 $4028000000000000                 0  RRR-R
$8000000000000000 $4014000000000000 $8000000000000000 $8000000000000000  RRR-R
$8000000000000000 $4014000000000000                 0                 0  RRR-R
                0 $C014000000000000 $8000000000000000 $8000000000000000  RRR-R
\ A tie that rounds up to the least normal.
$3FEFFFFFFFFFFFFF $0010000000000000                 0 $0010000000000000  RRR-R
\ A tie below it, to the even subnormal; f* then f+: $000FFFFFFFFFFFFF.
$3FEFFFFFFFFFFFFF $0010000000000000 $8000000000000001 $000FFFFFFFFFFFFE  RRR-R
$3FF0000000000001 $0010000000000000 $8010000000000000                 1  RRR-R
\ A tie between the greatest double and 2^1024 rounds to infinity.
$7FEFFFFFFFFFFFFF $3FF0000000000000 $7C90000000000000 $7FF0000000000000  RRR-R
$7FEFFFFFFFFFFFFF $4000000000000000                 0 $7FF0000000000000  RRR-R
$C000000000000000 $7FF0000000000000 $3FF0000000000000 $FFF0000000000000  RRR-R
$3FF0000000000000 $3FF0000000000000 $FFF0000000000000 $FFF0000000000000  RRR-R
$7FF0000000000000 $4000000000000000 $FFF0000000000000 $7FF8000000000000  RRR-R
$7FF8000000000000 $3FF0000000000000 $3FF0000000000000 $7FF8000000000000  RRR-R
$3FF0000000000000 $3FF0000000000000 $FFF8000000000000 $7FF8000000000000  RRR-R
$7FF0000000000000                 0 $3FF0000000000000 $7FF8000000000000  RRR-R
                0 $FFF0000000000000 $7FF8000000000000 $7FF8000000000000  RRR-R
;CASES

0 CASES f<
           3           4                   1  NN-F
           4           3                   0  NN-F
  $7FF8000000000000  $3FF0000000000000                   0  RR-F
  $3FF0000000000000  $7FF8000000000000                   0  RR-F
  $8000000000000000                  0                   0  RR-F
                  0  $8000000000000000                   0  RR-F
;CASES

0 CASES f>
           4           3                   1  NN-F
           3           4                   0  NN-F
  $7FF8000000000000  $3FF0000000000000                   0  RR-F
  $3FF0000000000000  $7FF8000000000000                   0  RR-F
  $8000000000000000                  0                   0  RR-F
                  0  $8000000000000000                   0  RR-F
;CASES

0 CASES f=
           3           3                   1  NN-F
           3           4                   0  NN-F
  $7FF8000000000000  $3FF0000000000000                   0  RR-F
  $3FF0000000000000  $7FF8000000000000                   0  RR-F
  $8000000000000000                  0                   1  RR-F
                  0  $8000000000000000                   1  RR-F
;CASES

0 CASES f<=
           3           3                   1  NN-F
           3           4                   1  NN-F
           4           3                   0  NN-F
  $7FF8000000000000  $3FF0000000000000                   0  RR-F
  $3FF0000000000000  $7FF8000000000000                   0  RR-F
  $8000000000000000                  0                   1  RR-F
                  0  $8000000000000000                   1  RR-F
;CASES

0 CASES f>=
           3           3                   1  NN-F
           3           4                   0  NN-F
           4           3                   1  NN-F
  $7FF8000000000000  $3FF0000000000000                   0  RR-F
  $3FF0000000000000  $7FF8000000000000                   0  RR-F
  $8000000000000000                  0                   1  RR-F
                  0  $8000000000000000                   1  RR-F
;CASES

0 CASES f0<
          -1                               1  N-F
           1                               0  N-F
           0                               0  N-F
  $8000000000000000                                      0  R-F
  $FFF8000000000000                                      0  R-F
;CASES

0 CASES f0=
           0                               1  N-F
           1                               0  N-F
  $8000000000000000                                      1  R-F
  $7FF8000000000000                                      0  R-F
;CASES

0 CASES s>f
           7                               7  N-N
          -7                              -7  N-N
;CASES

0 CASES f>s
           7                               7  N-N
          -7                              -7  N-N
  $C00599999999999A                       -2  R-N
  $43DFFFFFFFFFFFFF        $7FFFFFFFFFFFFC00  R-N
  $43E0000000000000                    MAX-N  R-N
  $FFF0000000000000                    MIN-N  R-N
  $7FF8000000000000                        0  R-N
;CASES

\ An f32's bits to a double's: exact; a NaN keeps its sign and payload and comes
\ out quiet.
0 CASES widen
                  0                        0  N-R
          $80000000        $8000000000000000  N-R
                  1        $36A0000000000000  N-R
          $007FFFFF        $380FFFFFC0000000  N-R
          $00800000        $3810000000000000  N-R
          $3F800000        $3FF0000000000000  N-R
          $7F7FFFFF        $47EFFFFFE0000000  N-R
          $7F800000        $7FF0000000000000  N-R
          $FF800000        $FFF0000000000000  N-R
          $7FC12345        $7FF82468A0000000  N-R
          $7F800001        $7FF8000020000000  N-R
;CASES

\ A double rounded to nearest even to an f32's bits: the half-gap ties above
\ 1.0, the least subnormal and half of it, the tie below the least normal, the
\ tie past the largest finite; a NaN quiet, keeping its sign and high payload
\ bits.
0 CASES narrow
  $3FF0000000000000                $3F800000  R-N
  $3FF0000010000000                $3F800000  R-N
  $3FF0000010000001                $3F800001  R-N
  $3FF0000030000000                $3F800002  R-N
  $8000000000000000                $80000000  R-N
  $36A0000000000000                        1  R-N
  $3690000000000000                        0  R-N
  $369000001AD7F29B                        1  R-N
  $380FFFFFE0000000                $00800000  R-N
  $47EFFFFFE0000000                $7F7FFFFF  R-N
  $47EFFFFFEFFFFFFF                $7F7FFFFF  R-N
  $47EFFFFFF0000000                $7F800000  R-N
  $7FF0000000000000                $7F800000  R-N
  $FFF0000000000000                $FF800000  R-N
  $7FF8000000000000                $7FC00000  R-N
  $FFF0000000000001                $FFC00000  R-N
;CASES
