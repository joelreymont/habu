\ prim-cases.f — the integer primitive case sets, as data.
\
\ One set per entry of src/habu/prims.f, in table order: each line is an entry's
\ inputs and expected outputs, ended by its shape word. The file defines no
\ word. An includer uses `include`, never `require` (a second includer in one
\ image must not be skipped).

\ An includer provides:
\ - `CASES ( n -- )`, which parses the primitive name after it and opens the
\   set for that name's zero-based overload entry, and `;CASES`, which closes it;
\ - the fourteen shape words, a flag column being 0 or 1:
\     SHUF ( n -- )                    1 2 3 4 in, the window's digit spelling out
\     NN-N NN-F FF-F ( n n n -- )      two inputs, the expected result
\     N-N N-F ( n n -- )               one input, the expected result
\     NN-NN ( n n n n -- )             two inputs, the two expected results
\     NN-THROWS ( n n n -- )           two inputs, the expected throw code
\     MEM ( n n -- )                   a value put through the entry's memory
\                                      scenario, the expected answer
\     PN-P NP-P PP-N PP-F ( n n n -- ) two inputs, the expected result
\     P-P ( n n -- )                   one input, the expected result
\   where a pointer column or result is a byte offset into the includer's
\   fixture (prim-parity.f, for example, measures `ptr-field` in a pointer table);
\ - `MAX-N` and `MIN-N`, the extreme cells;
\ - a `+!` scenario that adds 3 to the stored cell.

\ ---- stack shufflers: 1 2 3 4 in, the whole window out ----------------------
0 CASES dup     12344 SHUF ;CASES
0 CASES drop      123 SHUF ;CASES
0 CASES swap     1243 SHUF ;CASES
0 CASES over    12343 SHUF ;CASES
0 CASES nip       124 SHUF ;CASES
0 CASES tuck    12434 SHUF ;CASES
0 CASES rot      1342 SHUF ;CASES
0 CASES -rot     1423 SHUF ;CASES
0 CASES 2dup   123434 SHUF ;CASES
0 CASES 2drop      12 SHUF ;CASES
0 CASES 2swap    3412 SHUF ;CASES
0 CASES 2over  123412 SHUF ;CASES

\ ---- arithmetic --------------------------------------------------------------
0 CASES +
           3           4                   7  NN-N
          -7           4                  -3  NN-N
           0           0                   0  NN-N
       MAX-N           1               MIN-N  NN-N     \ wraps
       MIN-N       MIN-N                   0  NN-N
;CASES

1 CASES +                              \ (^a n -- ^a)
           4           3                   7  PN-P
           8          -3                   5  PN-P
           0           0                   0  PN-P
;CASES

2 CASES +                              \ (n ^a -- ^a)
           3           4                   7  NP-P
          -3           8                   5  NP-P
           0           0                   0  NP-P
;CASES

0 CASES -
           7           4                   3  NN-N
           4           7                  -3  NN-N
       MIN-N           1               MAX-N  NN-N     \ wraps
          -1          -1                   0  NN-N
;CASES

1 CASES -                              \ (^a n -- ^a)
           8           3                   5  PN-P
           4          -3                   7  PN-P
           0           0                   0  PN-P
;CASES

\ Entries 2-3 run this subtraction; test/compiler/base-pointer-arith-rejections.f types them.
4 CASES -                              \ (^a ^a -- n)
           8           3                   5  PP-N
           3           8                  -5  PP-N
           4           4                   0  PP-N
;CASES

0 CASES *
           6           7                  42  NN-N
          -6           7                 -42  NN-N
          -6          -7                  42  NN-N
           0       MAX-N                   0  NN-N
 $100000000 $100000000                   0  NN-N     \ wraps
;CASES

\ Truncated toward zero, so the remainder carries the dividend's sign. MIN-N -1
\ wraps, a contract every backend answers, stated in docs/forth.md.
0 CASES /
           7           2                   3  NN-N
          -7           2                  -3  NN-N
           7          -2                  -3  NN-N
          -7          -2                   3  NN-N
           6           3                   2  NN-N
           0           5                   0  NN-N
       MAX-N           2   $3FFFFFFFFFFFFFFF  NN-N
       MIN-N          -1               MIN-N  NN-N     \ wraps
;CASES
false [if] \ off until dot habu-add-the-checks-a49d054d
0 CASES /
           7           0          E-DIV-ZERO  NN-THROWS
       MIN-N           0          E-DIV-ZERO  NN-THROWS
;CASES
[then]

0 CASES mod
           7           2                   1  NN-N
          -7           2                  -1  NN-N
           7          -2                   1  NN-N
          -7          -2                  -1  NN-N
           6           3                   0  NN-N
       MIN-N          -1                   0  NN-N     \ the wrapped quotient's remainder
;CASES
false [if] \ off until dot habu-add-the-checks-a49d054d
0 CASES mod
           7           0          E-DIV-ZERO  NN-THROWS
;CASES
[then]

0 CASES /mod
           7           2               1     3  NN-NN
          -7           2              -1    -3  NN-NN
           7          -2               1    -3  NN-NN
          -7          -2              -1     3  NN-NN
       MIN-N          -1               0 MIN-N  NN-NN   \ wraps
;CASES
false [if] \ off until dot habu-add-the-checks-a49d054d
0 CASES /mod
           7           0          E-DIV-ZERO  NN-THROWS
;CASES
[then]

0 CASES and
         $F0         $3C                 $30  NN-N
          -1         $FF                 $FF  NN-N
           0          -1                   0  NN-N
;CASES
1 CASES and
           1           1                   1  FF-F
           1           0                   0  FF-F
           0           0                   0  FF-F
;CASES

0 CASES or
         $F0         $0C                 $FC  NN-N
           0           0                   0  NN-N
          -1           0                  -1  NN-N
;CASES
1 CASES or
           1           0                   1  FF-F
           0           0                   0  FF-F
           1           1                   1  FF-F
;CASES

0 CASES xor
         $F0         $3C                 $CC  NN-N
          -1          -1                   0  NN-N
         $FF           0                 $FF  NN-N
;CASES
1 CASES xor
           1           1                   0  FF-F
           1           0                   1  FF-F
           0           0                   0  FF-F
;CASES

0 CASES 1+
           3                               4  N-N
          -1                               0  N-N
       MAX-N                           MIN-N  N-N     \ wraps
;CASES

1 CASES 1+
           0                               1  P-P
           7                               8  P-P
;CASES

0 CASES 1-
           3                               2  N-N
           0                              -1  N-N
       MIN-N                           MAX-N  N-N     \ wraps
;CASES

1 CASES 1-
           1                               0  P-P
           8                               7  P-P
;CASES

0 CASES negate
           5                              -5  N-N
          -5                               5  N-N
           0                               0  N-N
       MIN-N                           MIN-N  N-N     \ the one fixed point
;CASES

0 CASES invert
           0                              -1  N-N
          -1                               0  N-N
         $F0            $FFFFFFFFFFFFFF0F  N-N
;CASES

0 CASES leading-zeros
           0                              64  N-N     \ 64 for 0
          -1                               0  N-N
         $F0                              56  N-N
       MAX-N                               1  N-N
$123456789ABCDEF                           7  N-N
$FEDCBA9876543210                          0  N-N
           1                              63  N-N     \ the powers of two, 2^0 to 2^63
           2                              62  N-N
           4                              61  N-N
           8                              60  N-N
          16                              59  N-N
          32                              58  N-N
          64                              57  N-N
         128                              56  N-N
         256                              55  N-N
         512                              54  N-N
        $400                              53  N-N
        $800                              52  N-N
       $1000                              51  N-N
       $2000                              50  N-N
       $4000                              49  N-N
       $8000                              48  N-N
      $10000                              47  N-N
      $20000                              46  N-N
      $40000                              45  N-N
      $80000                              44  N-N
     $100000                              43  N-N
     $200000                              42  N-N
     $400000                              41  N-N
     $800000                              40  N-N
    $1000000                              39  N-N
    $2000000                              38  N-N
    $4000000                              37  N-N
    $8000000                              36  N-N
   $10000000                              35  N-N
   $20000000                              34  N-N
   $40000000                              33  N-N
   $80000000                              32  N-N
  $100000000                              31  N-N
  $200000000                              30  N-N
  $400000000                              29  N-N
  $800000000                              28  N-N
 $1000000000                              27  N-N
 $2000000000                              26  N-N
 $4000000000                              25  N-N
 $8000000000                              24  N-N
$10000000000                              23  N-N
$20000000000                              22  N-N
$40000000000                              21  N-N
$80000000000                              20  N-N
$100000000000                             19  N-N
$200000000000                             18  N-N
$400000000000                             17  N-N
$800000000000                             16  N-N
$1000000000000                            15  N-N
$2000000000000                            14  N-N
$4000000000000                            13  N-N
$8000000000000                            12  N-N
$10000000000000                           11  N-N
$20000000000000                           10  N-N
$40000000000000                            9  N-N
$80000000000000                            8  N-N
$100000000000000                           7  N-N
$200000000000000                           6  N-N
$400000000000000                           5  N-N
$800000000000000                           4  N-N
$1000000000000000                          3  N-N
$2000000000000000                          2  N-N
$4000000000000000                          1  N-N
       MIN-N                               0  N-N
;CASES

0 CASES trailing-zeros
           0                              64  N-N     \ 64 for 0
          -1                               0  N-N
         $F0                               4  N-N
       MAX-N                               0  N-N
$123456789ABCDEF                           0  N-N
$FEDCBA9876543210                          4  N-N
           1                               0  N-N     \ the powers of two, 2^0 to 2^63
           2                               1  N-N
           4                               2  N-N
           8                               3  N-N
          16                               4  N-N
          32                               5  N-N
          64                               6  N-N
         128                               7  N-N
         256                               8  N-N
         512                               9  N-N
        $400                              10  N-N
        $800                              11  N-N
       $1000                              12  N-N
       $2000                              13  N-N
       $4000                              14  N-N
       $8000                              15  N-N
      $10000                              16  N-N
      $20000                              17  N-N
      $40000                              18  N-N
      $80000                              19  N-N
     $100000                              20  N-N
     $200000                              21  N-N
     $400000                              22  N-N
     $800000                              23  N-N
    $1000000                              24  N-N
    $2000000                              25  N-N
    $4000000                              26  N-N
    $8000000                              27  N-N
   $10000000                              28  N-N
   $20000000                              29  N-N
   $40000000                              30  N-N
   $80000000                              31  N-N
  $100000000                              32  N-N
  $200000000                              33  N-N
  $400000000                              34  N-N
  $800000000                              35  N-N
 $1000000000                              36  N-N
 $2000000000                              37  N-N
 $4000000000                              38  N-N
 $8000000000                              39  N-N
$10000000000                              40  N-N
$20000000000                              41  N-N
$40000000000                              42  N-N
$80000000000                              43  N-N
$100000000000                             44  N-N
$200000000000                             45  N-N
$400000000000                             46  N-N
$800000000000                             47  N-N
$1000000000000                            48  N-N
$2000000000000                            49  N-N
$4000000000000                            50  N-N
$8000000000000                            51  N-N
$10000000000000                           52  N-N
$20000000000000                           53  N-N
$40000000000000                           54  N-N
$80000000000000                           55  N-N
$100000000000000                          56  N-N
$200000000000000                          57  N-N
$400000000000000                          58  N-N
$800000000000000                          59  N-N
$1000000000000000                         60  N-N
$2000000000000000                         61  N-N
$4000000000000000                         62  N-N
       MIN-N                              63  N-N
;CASES

0 CASES 0=
           0                               1  N-F
           1                               0  N-F
          -1                               0  N-F
;CASES

0 CASES 0<
          -1                               1  N-F
           0                               0  N-F
           1                               0  N-F
       MIN-N                               1  N-F
       MAX-N                               0  N-F
;CASES

0 CASES 0<>
          -1                               1  N-F
           0                               0  N-F
           1                               1  N-F
       MIN-N                               1  N-F
       MAX-N                               1  N-F
;CASES

0 CASES =
           3           3                   1  NN-F
           3           4                   0  NN-F
          -1          -1                   1  NN-F
;CASES

1 CASES =
           3           3                   1  PP-F
           3           4                   0  PP-F
;CASES

0 CASES <
           3           4                   1  NN-F
           4           3                   0  NN-F
           3           3                   0  NN-F
          -1           1                   1  NN-F
       MIN-N       MAX-N                   1  NN-F
;CASES

1 CASES <
           3           4                   1  PP-F
           4           3                   0  PP-F
           3           3                   0  PP-F
;CASES

0 CASES >
           4           3                   1  NN-F
           3           4                   0  NN-F
       MAX-N       MIN-N                   1  NN-F
;CASES

1 CASES >
           4           3                   1  PP-F
           3           4                   0  PP-F
           3           3                   0  PP-F
;CASES

0 CASES <>
           3           3                   0  NN-F
           3           4                   1  NN-F
;CASES

1 CASES <>
           3           3                   0  PP-F
           3           4                   1  PP-F
;CASES

0 CASES <=
           3           3                   1  NN-F
           3           4                   1  NN-F
           4           3                   0  NN-F
       MIN-N       MAX-N                   1  NN-F
;CASES

1 CASES <=
           3           3                   1  PP-F
           3           4                   1  PP-F
           4           3                   0  PP-F
;CASES

0 CASES >=
           3           3                   1  NN-F
           4           3                   1  NN-F
           3           4                   0  NN-F
;CASES

1 CASES >=
           3           3                   1  PP-F
           4           3                   1  PP-F
           3           4                   0  PP-F
;CASES

0 CASES abs
          -5                               5  N-N
           5                               5  N-N
           0                               0  N-N
          -1                               1  N-N
           1                               1  N-N
       MAX-N                           MAX-N  N-N
       MIN-N                           MIN-N  N-N     \ negate's fixed point again
;CASES

0 CASES min
           3           4                   3  NN-N
          -3           4                  -3  NN-N
           5           5                   5  NN-N
       MIN-N       MAX-N               MIN-N  NN-N
;CASES

0 CASES max
           3           4                   4  NN-N
          -3          -4                  -3  NN-N
       MIN-N       MAX-N               MAX-N  NN-N
;CASES

\ The shift count is taken modulo the cell width: 64 shifts by none. Measured on
\ arm64 and pinned here so a backend that answers zero instead is red.
0 CASES lshift
           1           4                 $10  NN-N
           1          63               MIN-N  NN-N
           1          64                   1  NN-N
           1          65                   2  NN-N
          -1           1                  -2  NN-N
;CASES

0 CASES rshift
         $10           4                   1  NN-N
          -1           1               MAX-N  NN-N     \ logical, not arithmetic
          -1          63                   1  NN-N
           1          64                   1  NN-N
;CASES

0 CASES cells
           1                               8  N-N
           3                              24  N-N
           0                               0  N-N
;CASES

1 CASES cell+
           0                               8  N-N
           8                              16  N-N
;CASES

0 CASES cell+
           0                               8  P-P
           8                              16  P-P
;CASES

0 CASES chars
           1                               1  N-N
           7                               7  N-N
;CASES

1 CASES char+
           0                               1  N-N
           7                               8  N-N
;CASES

0 CASES char+
           0                               1  P-P
           7                               8  P-P
;CASES

\ ---- memory ------------------------------------------------------------------
0 CASES !
           0                               0  MEM
       $1234                           $1234  MEM
          -1                              -1  MEM
;CASES

0 CASES c!
           0                               0  MEM
         $7F                             $7F  MEM
         $FF                             $FF  MEM
;CASES

\ The 16- and 32-bit entries work at an odd offset. A fetch reads the field of a
\ whole cell stored there; a store answers the field and the byte after it.
0 CASES u16@
     $AB8123                           $8123  MEM
          -1                           $FFFF  MEM
;CASES

0 CASES u16!
     $AB8123                           $8123  MEM
          -1                           $FFFF  MEM
;CASES

0 CASES u32@
 $AB87654321                       $87654321  MEM
          -1                       $FFFFFFFF  MEM
;CASES

0 CASES u32!
 $AB87654321                       $87654321  MEM
          -1                       $FFFFFFFF  MEM
;CASES

0 CASES +!
           0                               3  MEM
          10                              13  MEM
          -3                               0  MEM
;CASES

0 CASES count
           0                               0  MEM
           5                               5  MEM
         $FF                             $FF  MEM
;CASES

0 CASES copy-forward
          -1            -2039031842715677467  MEM
           0            -2039031842715677467  MEM
           1            -4402791430104050724  MEM
           7            -1868508338133187075  MEM
           8            -1151259428748634339  MEM
           9              580801545231675300  MEM
          16            -5248083861775814011  MEM
          24             4291349218226951069  MEM
;CASES

0 CASES fill-bytes
          -1            -2039031842715677467  MEM
           0            -2039031842715677467  MEM
           1            -5769558268833593197  MEM
           7            -1124874695989090293  MEM
           8            -9034889061456067739  MEM
           9             8871119449706409611  MEM
          16            -6574339294131742043  MEM
          24             8484547279039853573  MEM
;CASES

0 CASES ptr-field                      \ (^a n -- ^^b), n counts cells
           0           0                   0  PN-P
           0           1                   8  PN-P
           8           2                  24  PN-P
;CASES

0 CASES byte-view
       $1234                             $34  MEM     \ little-endian, as both live targets are
          -1                             $FF  MEM
           0                               0  MEM
;CASES

0 CASES cell-view
       $1234                           $1234  MEM
          -1                              -1  MEM
;CASES

0 CASES PTR>N                          \ (^a -- n), the value a byte offset into the fixture
           0                               0  MEM
          24                              24  MEM
;CASES
