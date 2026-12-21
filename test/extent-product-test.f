\ extent-product-test.f - the checker half of extent-role product/factorization
\ (docs/design.md "Type substrate"): a folded row index is the ordered product
\ type, and a contraction may sum an inner extent. The surface half is
\ maki/extent-test.f's.

require src/lib/test/assert.f

REJECTION:CAPTURE

T-RESET

\ Stand-ins for maki's families: xidx the index family, xpb #B, xpt inner #T,
\ xpk an inner head dim, xpflat a flat extent.
NEWTYPE xidx<a>
NEWTYPE xpb
NEWTYPE xpt
NEWTYPE xpk
NEWTYPE xpflat

\ CHECK-QUIET-CANDIDATE! answers -1 to accept, 0 to reject.
\ A folded row index is the ordered product type.
s" XA  ( xidx<extprod<xpb,xpt>> -- xidx<extprod<xpb,xpt>> )" CHECK-QUIET-CANDIDATE! -1 T=

\ Mismatched factors: <#B,#T> is distinct from <#B,#K>.
s" XF  ( xidx<extprod<xpb,xpt>> -- xidx<extprod<xpb,xpk>> )"  CHECK-QUIET-CANDIDATE!  0 T=
\ ordered factors: <free,inner> distinct from <inner,free> — the free vs in-block
\ position is representable (what the split/contraction rule reads).
s" XO  ( xidx<extprod<xpb,xpt>> -- xidx<extprod<xpt,xpb>> )"  CHECK-QUIET-CANDIDATE!  0 T=
\ split is a REAL re-typing: a folded product index does not silently equal a bare
\ factor index.
s" XS  ( xidx<extprod<xpb,xpt>> -- xidx<xpb> )"               CHECK-QUIET-CANDIDATE!  0 T=

\ redx<E> is ill-formed at signature parse when E is a whole extprod<..>
\ (checker.f EXT-REDX-BAD-ARG?), so an identity over redx<E> isolates the rule.
\ A flat folded-rows extent is freely contractable.
s" XCFLAT ( redx<xpflat> -- redx<xpflat> )"                   CHECK-QUIET-CANDIDATE! -1 T=
\ Summing a folded row's free factor is the cross-sequence leak.
s" XCP ( redx<extprod<xpb,xpt>> -- redx<extprod<xpb,xpt>> )"  CHECK-QUIET-CANDIDATE!  0 T=

T-REPORT
