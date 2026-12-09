\ parses-word.f - parses-main.f's reader: every call of FO-READS reads two tokens.

: FO-READS ( -- ) parse-name drop parse-name drop ;
