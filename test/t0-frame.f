\ t0-frame.f - tier 0's arm64 frames around many locals, package T0-FRAME:
\ a calling word whose locals fill a frame of 496 bytes, which one `stp`
\ makes, one of 512 bytes and one whose reading quotation's record grows it
\ past 512, which take the frame's slots first (PAIR-MAX in
\ src/habu/t0-arm64.f). Every local is a float, which takes no home (THE HOMES
\ in src/habu/t0.f), and is read after a call, so each keeps a slot, and a
\ frame sized wrong loses one, or its caller's record, to the call.

require src/lib/test/assert.f

package T0-FRAME
private

\ Answers 0 through n frames of its own.
: DOWN ( n -- n ) dup 0= if exit then 1- recurse ;

\ 60 cells: 496 bytes with the record.
: CELLS-60 ( r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r -- r ) {: a0:r a1:r a2:r a3:r a4:r a5:r a6:r a7:r a8:r a9:r a10:r a11:r a12:r a13:r a14:r a15:r a16:r a17:r a18:r a19:r a20:r a21:r a22:r a23:r a24:r a25:r a26:r a27:r a28:r a29:r a30:r a31:r a32:r a33:r a34:r a35:r a36:r a37:r a38:r a39:r a40:r a41:r a42:r a43:r a44:r a45:r a46:r a47:r a48:r a49:r a50:r a51:r a52:r a53:r a54:r a55:r a56:r a57:r a58:r a59:r :}
   3 DOWN s>f
   a0 f+ a1 f+ a2 f+ a3 f+ a4 f+ a5 f+ a6 f+ a7 f+ a8 f+ a9 f+
   a10 f+ a11 f+ a12 f+ a13 f+ a14 f+ a15 f+ a16 f+ a17 f+ a18 f+ a19 f+
   a20 f+ a21 f+ a22 f+ a23 f+ a24 f+ a25 f+ a26 f+ a27 f+ a28 f+ a29 f+
   a30 f+ a31 f+ a32 f+ a33 f+ a34 f+ a35 f+ a36 f+ a37 f+ a38 f+ a39 f+
   a40 f+ a41 f+ a42 f+ a43 f+ a44 f+ a45 f+ a46 f+ a47 f+ a48 f+ a49 f+
   a50 f+ a51 f+ a52 f+ a53 f+ a54 f+ a55 f+ a56 f+ a57 f+ a58 f+ a59 f+ ;

\ 62 cells: 512 bytes with the record.
: CELLS-62 ( r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r -- r ) {: a0:r a1:r a2:r a3:r a4:r a5:r a6:r a7:r a8:r a9:r a10:r a11:r a12:r a13:r a14:r a15:r a16:r a17:r a18:r a19:r a20:r a21:r a22:r a23:r a24:r a25:r a26:r a27:r a28:r a29:r a30:r a31:r a32:r a33:r a34:r a35:r a36:r a37:r a38:r a39:r a40:r a41:r a42:r a43:r a44:r a45:r a46:r a47:r a48:r a49:r a50:r a51:r a52:r a53:r a54:r a55:r a56:r a57:r a58:r a59:r a60:r a61:r :}
   3 DOWN s>f
   a0 f+ a1 f+ a2 f+ a3 f+ a4 f+ a5 f+ a6 f+ a7 f+ a8 f+ a9 f+
   a10 f+ a11 f+ a12 f+ a13 f+ a14 f+ a15 f+ a16 f+ a17 f+ a18 f+ a19 f+
   a20 f+ a21 f+ a22 f+ a23 f+ a24 f+ a25 f+ a26 f+ a27 f+ a28 f+ a29 f+
   a30 f+ a31 f+ a32 f+ a33 f+ a34 f+ a35 f+ a36 f+ a37 f+ a38 f+ a39 f+
   a40 f+ a41 f+ a42 f+ a43 f+ a44 f+ a45 f+ a46 f+ a47 f+ a48 f+ a49 f+
   a50 f+ a51 f+ a52 f+ a53 f+ a54 f+ a55 f+ a56 f+ a57 f+ a58 f+ a59 f+
   a60 f+ a61 f+ ;

\ 62 cells and a record of 3: 544 bytes with the frame record.
: READ-62 ( r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r r -- r ) {: a0:r a1:r a2:r a3:r a4:r a5:r a6:r a7:r a8:r a9:r a10:r a11:r a12:r a13:r a14:r a15:r a16:r a17:r a18:r a19:r a20:r a21:r a22:r a23:r a24:r a25:r a26:r a27:r a28:r a29:r a30:r a31:r a32:r a33:r a34:r a35:r a36:r a37:r a38:r a39:r a40:r a41:r a42:r a43:r a44:r a45:r a46:r a47:r a48:r a49:r a50:r a51:r a52:r a53:r a54:r a55:r a56:r a57:r a58:r a59:r a60:r a61:r :}
   [: a61 a0 f- ;] execute
   a0 f+ a1 f+ a2 f+ a3 f+ a4 f+ a5 f+ a6 f+ a7 f+ a8 f+ a9 f+
   a10 f+ a11 f+ a12 f+ a13 f+ a14 f+ a15 f+ a16 f+ a17 f+ a18 f+ a19 f+
   a20 f+ a21 f+ a22 f+ a23 f+ a24 f+ a25 f+ a26 f+ a27 f+ a28 f+ a29 f+
   a30 f+ a31 f+ a32 f+ a33 f+ a34 f+ a35 f+ a36 f+ a37 f+ a38 f+ a39 f+
   a40 f+ a41 f+ a42 f+ a43 f+ a44 f+ a45 f+ a46 f+ a47 f+ a48 f+ a49 f+
   a50 f+ a51 f+ a52 f+ a53 f+ a54 f+ a55 f+ a56 f+ a57 f+ a58 f+ a59 f+
   a60 f+ a61 f+ ;

public

: FRAMES ( -- )
   s" tier 0's frame of 496 bytes keeps its locals across a call" T-LABEL
1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0 9.0 10.0 11.0 12.0 13.0 14.0 15.0
16.0 17.0 18.0 19.0 20.0 21.0 22.0 23.0 24.0 25.0 26.0 27.0 28.0 29.0 30.0
31.0 32.0 33.0 34.0 35.0 36.0 37.0 38.0 39.0 40.0 41.0 42.0 43.0 44.0 45.0
46.0 47.0 48.0 49.0 50.0 51.0 52.0 53.0 54.0 55.0 56.0 57.0 58.0 59.0 60.0
   CELLS-60 f>s 1830 T=
   s" tier 0's frame of 512 bytes keeps its locals across a call" T-LABEL
1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0 9.0 10.0 11.0 12.0 13.0 14.0 15.0
16.0 17.0 18.0 19.0 20.0 21.0 22.0 23.0 24.0 25.0 26.0 27.0 28.0 29.0 30.0
31.0 32.0 33.0 34.0 35.0 36.0 37.0 38.0 39.0 40.0 41.0 42.0 43.0 44.0 45.0
46.0 47.0 48.0 49.0 50.0 51.0 52.0 53.0 54.0 55.0 56.0 57.0 58.0 59.0 60.0
61.0 62.0
   CELLS-62 f>s 1953 T=
   s" tier 0's frame of 544 bytes keeps a reading quotation's record" T-LABEL
1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0 9.0 10.0 11.0 12.0 13.0 14.0 15.0
16.0 17.0 18.0 19.0 20.0 21.0 22.0 23.0 24.0 25.0 26.0 27.0 28.0 29.0 30.0
31.0 32.0 33.0 34.0 35.0 36.0 37.0 38.0 39.0 40.0 41.0 42.0 43.0 44.0 45.0
46.0 47.0 48.0 49.0 50.0 51.0 52.0 53.0 54.0 55.0 56.0 57.0 58.0 59.0 60.0
61.0 62.0
   READ-62 f>s 2014 T= ;

;package
