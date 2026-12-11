\ user.f - calls a word later.f defined after its failed text, requiring
\ later.f alone.

require test/fixtures/caught-text-keeps/later.f
: CTK-USE ( -- n ) CTK-LATER 1 + ;
