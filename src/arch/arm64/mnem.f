\ mnem.f - one word per mnemonic: encode with asm.f, emit with icode.f EMITW.
\ The encoders are imported and called bare: a qualifier on every one-line
\ mnemonic would be the whole file. Condition-code names live in asm.f beside
\ ?COND.
require src/arch/arm64/asm.f
require src/arch/arm64/icode.f
using A64ASM
using A64ICODE

package A64ICODE
public
9 constant T0   10 constant T1   11 constant T2
ENGINE-GPR:A64-DSTACK constant XDS  31 constant SP

: MOVZ, ( n n -- )  0 MOVZHW EMITW ;

: MOVN, ( n n -- )  0 MOVNHW EMITW ;

\ The shift is in bits; a shift that is not a whole half is rejected, not rounded.
: MOVK, ( n n n -- )  $10 SCALE/ MOVKHW EMITW ;

: ADD, ( n n n -- )  ENC-ADD EMITW ;

: ADDI, ( n n n -- )  ENC-ADDI EMITW ;

: SUB, ( n n n -- )  ENC-SUB EMITW ;

: SUBI, ( n n n -- )  ENC-SUBI EMITW ;

: MUL, ( n n n -- )  ENC-MUL EMITW ;

: SDIV, ( n n n -- )  ENC-SDIV EMITW ;

: UDIV, ( n n n -- )  ENC-UDIV EMITW ;

: CLZ, ( n n -- )  ENC-CLZ EMITW ;

: RBIT, ( n n -- )  ENC-RBIT EMITW ;

: AND, ( n n n -- )  ENC-AND EMITW ;

: ORR, ( n n n -- )  ENC-ORR EMITW ;

: EOR, ( n n n -- )  ENC-EOR EMITW ;

: ANDI, ( n n n -- )  >LIMM ENC-ANDI EMITW ;

: ORRI, ( n n n -- )  >LIMM ENC-ORRI EMITW ;

: EORI, ( n n n -- )  >LIMM ENC-EORI EMITW ;

: LSLI, ( n n n -- )  ENC-LSLI EMITW ;

: LSRI, ( n n n -- )  ENC-LSRI EMITW ;

: ASRI, ( n n n -- )  ENC-ASRI EMITW ;

: LSLV, ( n n n -- )  ENC-LSLV EMITW ;

: LSRV, ( n n n -- )  ENC-LSRV EMITW ;

: CMP, ( n n -- )  ENC-CMP EMITW ;

: CMPI, ( n n -- )  ENC-CMPI EMITW ;

: CSET, ( n n -- )  ENC-CSET EMITW ;

: CSETM, ( n n -- )  ENC-CSETM EMITW ;

: CSEL, ( n n n n -- )  ENC-CSEL EMITW ;

: LDR, ( n n n -- )  ENC-LDR EMITW ;

: STP, ( n n n n -- )  ENC-STP EMITW ;

: LDP, ( n n n n -- )  ENC-LDP EMITW ;

: STPPRE, ( n n n n -- )  ENC-STPPRE EMITW ;

: LDPPOST, ( n n n n -- )  ENC-LDPPOST EMITW ;

: STR, ( n n n -- )  ENC-STR EMITW ;

: LDRB, ( n n n -- )  ENC-LDRB EMITW ;

: STRB, ( n n n -- )  ENC-STRB EMITW ;

: LDRH, ( n n n -- )  ENC-LDRH EMITW ;

: STRH, ( n n n -- )  ENC-STRH EMITW ;

: LDRW, ( n n n -- )  ENC-LDRW EMITW ;

: STRW, ( n n n -- )  ENC-STRW EMITW ;

\ The data-stack pair: push is STRPOST, +8; pop is LDRPRE, -8. The offset is the
\ distance the base register travels.
: STRPOST, ( n n n -- )  ENC-STRPOST EMITW ;

: LDRPRE, ( n n n -- )  ENC-LDRPRE EMITW ;

: LDAR, ( n n -- )  ENC-LDAR EMITW ;

: STLR, ( n n -- )  ENC-STLR EMITW ;

: LDARW, ( n n -- )  ENC-LDARW EMITW ;

: STLRW, ( n n -- )  ENC-STLRW EMITW ;

: SVC, ( n -- )  ENC-SVC EMITW ;

: RET, ( -- ) ENC-RET EMITW ;

: BLR, ( n -- )  ENC-BLR EMITW ;

: BR, ( n -- )  ENC-BR EMITW ;

: BRK, ( -- ) ENC-BRK EMITW ;

: NOP, ( -- ) ENC-NOP EMITW ;

: ICIVAU, ( n -- )  ENC-ICIVAU EMITW ;

: DCCVAU, ( n -- )  ENC-DCCVAU EMITW ;

: DSB-ISH, ( -- ) ENC-DSB-ISH EMITW ;

: DMB-ISH, ( -- ) ENC-DMB-ISH EMITW ;

: ISB, ( -- ) ENC-ISB EMITW ;

: YIELD, ( -- ) ENC-YIELD EMITW ;

: CASAL, ( n n n -- )  ENC-CASAL EMITW ;

: LDADDAL, ( n n n -- )  ENC-LDADDAL EMITW ;

: FMOVXD, ( n n -- )  ENC-FMOVXD EMITW ;

: FMOVDX, ( n n -- )  ENC-FMOVDX EMITW ;

: FADD, ( n n n -- )  ENC-FADD EMITW ;

: FSUB, ( n n n -- )  ENC-FSUB EMITW ;

: FMUL, ( n n n -- )  ENC-FMUL EMITW ;

: FDIV, ( n n n -- )  ENC-FDIV EMITW ;

: FNEG, ( n n -- )  ENC-FNEG EMITW ;

: FABS, ( n n -- )  ENC-FABS EMITW ;

: FSQRT, ( n n -- )  ENC-FSQRT EMITW ;

: FMADD, ( n n n n -- )  ENC-FMADD EMITW ;

: FCMP, ( n n -- )  ENC-FCMP EMITW ;

: FCMP0, ( n -- )  ENC-FCMP0 EMITW ;

: SCVTF, ( n n -- )  ENC-SCVTF EMITW ;

: FCVTZS, ( n n -- )  ENC-FCVTZS EMITW ;

: FCVTSD, ( n n -- )  ENC-FCVTSD EMITW ;

: FCVTDS, ( n n -- )  ENC-FCVTDS EMITW ;

: LD1V-POST, ( n n -- )  ENC-LD1V-POST EMITW ;

: LD1V4-POST, ( n n -- )  ENC-LD1V4-POST EMITW ;

: LD2V, ( n n -- )  ENC-LD2V EMITW ;

: ST2V, ( n n -- )  ENC-ST2V EMITW ;

: REV32V, ( n n -- )  ENC-REV32V EMITW ;

: ADD4S, ( n n n -- )  ENC-ADD4S EMITW ;

: MOVV, ( n n -- )  ENC-MOVV EMITW ;

: SHA256H, ( n n n -- )  ENC-SHA256H EMITW ;

: SHA256H2, ( n n n -- )  ENC-SHA256H2 EMITW ;

: SHA256SU0, ( n n -- )  ENC-SHA256SU0 EMITW ;

: SHA256SU1, ( n n n -- )  ENC-SHA256SU1 EMITW ;
;package

;using
;using
