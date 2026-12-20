\ com-bind.f - writes typed Habu bindings to the members a manifest names in a
\ COM type library (tools/com-bind-lib.f). Run on Windows:
\   hb --load tools/com-bind.f -- (--typelib PATH | --libid GUID MAJOR MINOR)
\     --manifest FILE --package NAME --strip PREFIX -o OUT.f
\     [--cast WORD FILE] [--bstr-option]
require tools/com-bind-lib.f

COM-BIND:MAIN
