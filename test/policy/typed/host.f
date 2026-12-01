\ host.f - names the types of the package the host admitted, which it does not
\ require, in stack effects and in a typed local.
: TYPE-SIG ( PTYPE:kind -- ) PTYPE:USE ;
: TYPE-LOCAL ( -- ) PTYPE:GET {: k:PTYPE:kind :} k PTYPE:USE ;
: TYPE-LINEAR ( PTYPE:handle -- PTYPE:handle ) ;
