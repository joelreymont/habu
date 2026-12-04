\ float.f - X64FLOAT, the x86-64 instruction sequences for Habu's float words
\ that no single instruction carries.

require src/lib/vector.f
require src/arch/x86-64/asm.f

package X64FLOAT
using X64ASM

$43DFFFFFFFFFFFFF constant REALINT-TOP  \ every double above it is 2^63 or more

public

\ d = x truncated, saturated at MIN-N and MAX-N, 0 for a NaN; t and y clobbered.
\ A NaN's cvttsd2si MIN-N takes t's 0, and one above REALINT-TOP flips to MAX-N.
: ENC-FLOAT>INT ( r64 xmm r64 xmm ^VEC:vector<u8> -- )
   {: d:r64 x:xmm t:r64 y:xmm s:^ :}
   d R64>N t R64>N =  x XMM>N y XMM>N =  or if E-OPERAND throw then
   t R64>N >R32 {: t4:r32 :}
   d x s ENC-CVTTSD2SI-RR
   t REALINT-TOP >IMM64 s ENC-MOV-RI64  y t s ENC-MOVQ-XR
   t4 t4 s ENC-XOR32-RR
   x y s ENC-UCOMISD-RR  C-A t R64>N >R8 s ENC-SETCC
   C-P d t s ENC-CMOVCC
   t s ENC-NEG  d t s ENC-XOR-RR ;

;using
;package
