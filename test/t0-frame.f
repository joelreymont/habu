\ t0-frame.f - tier 0's arm64 frames around many locals, package T0-FRAME:
\ a calling word whose locals fill a frame of 496 bytes, which one `stp`
\ makes, one of 512 bytes and one whose reading quotation's record grows it
\ past 512, which take the frame's slots first (PAIR-MAX in
\ src/habu/t0-arm64.f). Every local is read after a call, so each keeps its
\ slot, and a frame sized wrong loses one, or its caller's record, to the call.

require src/lib/test/assert.f

package T0-FRAME
private

\ Answers 0 through n frames of its own.
: DOWN ( n -- n ) dup 0= if exit then 1- recurse ;

\ 60 cells: 496 bytes with the record.
: CELLS-60 ( n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n -- n ) {: a0:n a1:n a2:n a3:n a4:n a5:n a6:n a7:n a8:n a9:n a10:n a11:n a12:n a13:n a14:n a15:n a16:n a17:n a18:n a19:n a20:n a21:n a22:n a23:n a24:n a25:n a26:n a27:n a28:n a29:n a30:n a31:n a32:n a33:n a34:n a35:n a36:n a37:n a38:n a39:n a40:n a41:n a42:n a43:n a44:n a45:n a46:n a47:n a48:n a49:n a50:n a51:n a52:n a53:n a54:n a55:n a56:n a57:n a58:n a59:n :}
   3 DOWN
   a0 + a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 +
   a10 + a11 + a12 + a13 + a14 + a15 + a16 + a17 + a18 + a19 +
   a20 + a21 + a22 + a23 + a24 + a25 + a26 + a27 + a28 + a29 +
   a30 + a31 + a32 + a33 + a34 + a35 + a36 + a37 + a38 + a39 +
   a40 + a41 + a42 + a43 + a44 + a45 + a46 + a47 + a48 + a49 +
   a50 + a51 + a52 + a53 + a54 + a55 + a56 + a57 + a58 + a59 + ;

\ 62 cells: 512 bytes with the record.
: CELLS-62 ( n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n -- n ) {: a0:n a1:n a2:n a3:n a4:n a5:n a6:n a7:n a8:n a9:n a10:n a11:n a12:n a13:n a14:n a15:n a16:n a17:n a18:n a19:n a20:n a21:n a22:n a23:n a24:n a25:n a26:n a27:n a28:n a29:n a30:n a31:n a32:n a33:n a34:n a35:n a36:n a37:n a38:n a39:n a40:n a41:n a42:n a43:n a44:n a45:n a46:n a47:n a48:n a49:n a50:n a51:n a52:n a53:n a54:n a55:n a56:n a57:n a58:n a59:n a60:n a61:n :}
   3 DOWN
   a0 + a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 +
   a10 + a11 + a12 + a13 + a14 + a15 + a16 + a17 + a18 + a19 +
   a20 + a21 + a22 + a23 + a24 + a25 + a26 + a27 + a28 + a29 +
   a30 + a31 + a32 + a33 + a34 + a35 + a36 + a37 + a38 + a39 +
   a40 + a41 + a42 + a43 + a44 + a45 + a46 + a47 + a48 + a49 +
   a50 + a51 + a52 + a53 + a54 + a55 + a56 + a57 + a58 + a59 +
   a60 + a61 + ;

\ 62 cells and a record of 3: 544 bytes with the frame record.
: READ-62 ( n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n -- n ) {: a0:n a1:n a2:n a3:n a4:n a5:n a6:n a7:n a8:n a9:n a10:n a11:n a12:n a13:n a14:n a15:n a16:n a17:n a18:n a19:n a20:n a21:n a22:n a23:n a24:n a25:n a26:n a27:n a28:n a29:n a30:n a31:n a32:n a33:n a34:n a35:n a36:n a37:n a38:n a39:n a40:n a41:n a42:n a43:n a44:n a45:n a46:n a47:n a48:n a49:n a50:n a51:n a52:n a53:n a54:n a55:n a56:n a57:n a58:n a59:n a60:n a61:n :}
   [: a61 a0 - ;] execute
   a0 + a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 +
   a10 + a11 + a12 + a13 + a14 + a15 + a16 + a17 + a18 + a19 +
   a20 + a21 + a22 + a23 + a24 + a25 + a26 + a27 + a28 + a29 +
   a30 + a31 + a32 + a33 + a34 + a35 + a36 + a37 + a38 + a39 +
   a40 + a41 + a42 + a43 + a44 + a45 + a46 + a47 + a48 + a49 +
   a50 + a51 + a52 + a53 + a54 + a55 + a56 + a57 + a58 + a59 +
   a60 + a61 + ;

public

: FRAMES ( -- )
   s" tier 0's frame of 496 bytes keeps its locals across a call" T-LABEL
1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20
21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40
41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60
   CELLS-60 1830 T=
   s" tier 0's frame of 512 bytes keeps its locals across a call" T-LABEL
1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20
21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40
41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60
61 62
   CELLS-62 1953 T=
   s" tier 0's frame of 544 bytes keeps a reading quotation's record" T-LABEL
1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20
21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40
41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60
61 62
   READ-62 2014 T= ;

;package
