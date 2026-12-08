-- runtime.sql - schema sparql: the RDF term functions compiled SPARQL statements
-- call. A term is a SPARQL Results JSON object; SQL NULL is an expression error.
-- Query cancellation, resource failures and database faults are never turned
-- into an unbound term. A computed number is spelled as XPath 3.1 casts it to
-- xs:string, through format_double and format_decimal, the form STR() answers;
-- a selected RDF term keeps its original lexical form.
-- A reinstall drops these aggregates, functions, composite types and table by
-- name, never by CASCADE: a host object that still uses one makes the install
-- fail instead of vanishing with it.
-- The IMMUTABLE SQL functions inline into the statement that calls them. So
-- their bodies call only immutable functions and are not STRICT: PostgreSQL
-- inlines a STRICT function only when its body is strict, and CASE, AND and OR
-- are not.
-- The functions that raise are IMMUTABLE, so PostgreSQL raises while planning
-- for constant arguments, wherever the call stands, and otherwise at a row it
-- evaluates the call on. Only VOLATILE would wait for a row, and it bars
-- subquery merges, semi and anti joins and pushdown.
DROP TABLE IF EXISTS sparql.cases;
DO $$
DECLARE names text;
BEGIN
    SELECT string_agg(format('sparql.%I(%s)', p.proname, pg_get_function_identity_arguments(p.oid)), ', ') INTO names
      FROM pg_proc p JOIN pg_namespace n ON n.oid = p.pronamespace
     WHERE n.nspname = 'sparql' AND p.prokind = 'a';
    IF names IS NOT NULL THEN EXECUTE 'DROP AGGREGATE ' || names; END IF;
    SELECT string_agg(format('sparql.%I(%s)', p.proname, pg_get_function_identity_arguments(p.oid)), ', ') INTO names
      FROM pg_proc p JOIN pg_namespace n ON n.oid = p.pronamespace
     WHERE n.nspname = 'sparql';
    IF names IS NOT NULL THEN EXECUTE 'DROP FUNCTION ' || names; END IF;
    SELECT string_agg(format('sparql.%I', t.typname), ', ') INTO names
      FROM pg_type t JOIN pg_namespace n ON n.oid = t.typnamespace
     WHERE n.nspname = 'sparql' AND t.typtype = 'c';
    IF names IS NOT NULL THEN EXECUTE 'DROP TYPE ' || names; END IF;
END $$;
DROP SCHEMA IF EXISTS sparql;
CREATE SCHEMA sparql;

-- jsonb_object is IMMUTABLE where jsonb_build_object is STABLE, so this inlines.
CREATE FUNCTION sparql.term(value text, kind text DEFAULT 'literal', datatype text DEFAULT NULL)
RETURNS jsonb LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN value IS NULL THEN NULL
                WHEN datatype IS NULL OR datatype='http://www.w3.org/2001/XMLSchema#string'
                THEN jsonb_object(ARRAY['type',kind,'value',value])
                ELSE jsonb_object(ARRAY['type',kind,'value',value,'datatype',datatype]) END
$$;

CREATE FUNCTION sparql.normalize(term jsonb) RETURNS jsonb
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN term->>'type' = 'literal' AND term ? 'xml:lang'
                THEN term - 'datatype' || jsonb_object(ARRAY['xml:lang',lower((term->>'xml:lang') COLLATE "C")])
                WHEN term->>'type' = 'literal'
                     AND term->>'datatype' = 'http://www.w3.org/2001/XMLSchema#string'
                THEN term - 'datatype' ELSE term END
$$;

-- A value without a zone is UTC's, the implicit timezone. Both XSD 1.1 and
-- PostgreSQL use the proleptic Gregorian calendar, XSD's year 0000 being
-- PostgreSQL's 1 BC and -Y its (Y+1) BC. Fractions past a microsecond are cut.
-- A value whose instant or zone-less reading is outside PostgreSQL's range,
-- 4714-11-24 BC (XSD -4713-11-24) to 294276, is no instant, so every instant
-- has a clock; pg_input_is_valid tells without a subtransaction, and reads a
-- timestamp without its zone. Only a year -4713, 294276 or 294277 can have one
-- reading in range and not the other: 294276-12-31T24:00:00 reads as 294277.
-- A form longer than 16,383 bytes is no instant, as it is no number: so the
-- year's cast cannot raise.
CREATE FUNCTION sparql.instant(value text,datatype text) RETURNS timestamptz
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE year numeric;
BEGIN
    IF (strpos(value,'T')>0)<>(datatype='http://www.w3.org/2001/XMLSchema#dateTime')
       OR octet_length(value)>16383 THEN RETURN NULL; END IF;
    IF value !~ '^-?([1-9][0-9]*)?[0-9]{4}-[0-9]{2}-[0-9]{2}(T[0-9]{2}:[0-9]{2}:[0-5][0-9](\.[0-9]+)?)?(Z|[+-](0[0-9]|1[0-3]):[0-5][0-9]|[+-]14:00)?$' THEN RETURN NULL; END IF;
    IF substr(split_part(value,'.',2),7,1) NOT IN ('','Z','+','-') THEN
        -- XSD 1.1: the end of a day, 24:00:00, has no fraction but zeros.
        IF value ~ 'T24:00:00\.0*[1-9]' THEN RETURN NULL; END IF;
        value := regexp_replace(value,'(\.[0-9]{6})[0-9]+','\1');
    END IF;
    -- PostgreSQL reads no date with a zone west of UTC.
    IF value LIKE '%-__-__-__:__' THEN value := left(value,-6) || 'T00:00:00' || right(value,6); END IF;
    value := value || CASE WHEN value LIKE '%Z' OR value LIKE '%+__:__' OR value LIKE '%-__:__' THEN '' ELSE 'Z' END;
    year := substring(value FROM '^-?[0-9]+')::numeric;
    IF year<=0 THEN value := '000' || (1-year)::text || substring(value FROM '^-?[0-9]+(.*)$') || ' BC'; END IF;
    RETURN CASE WHEN pg_input_is_valid(value,'timestamptz')
                     AND (year BETWEEN -4712 AND 294275 OR pg_input_is_valid(value,'timestamp'))
                THEN value::timestamptz END;
END $$;

-- An xsd:time compares as its instant on XSD 1.1's reference date 1972-12-31.
CREATE FUNCTION sparql.time_instant(v text) RETURNS timestamptz
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT sparql.instant('1972-12-31T' || v,'http://www.w3.org/2001/XMLSchema#dateTime')
$$;

-- The UTC time of day of an xsd:time's instant on 1972-12-31: 24:00:00 for
-- the day's end, NULL for one a zone moves off that day. 24:00:00 follows
-- PostgreSQL's time: it is after 23:59:59 and unequal to 00:00:00, where XSD
-- 1.1 equates the two.
CREATE FUNCTION sparql.time_of_day(value text,datatype text) RETURNS time
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE at timestamptz;
BEGIN
    IF datatype<>'http://www.w3.org/2001/XMLSchema#time' THEN RETURN NULL; END IF;
    at := sparql.time_instant(value);
    RETURN CASE WHEN at='1973-01-01 00:00:00Z' THEN '24:00:00'::time
                WHEN at>='1972-12-31 00:00:00Z' AND at<'1973-01-01 00:00:00Z'
                THEN (at AT TIME ZONE 'UTC')::time END;
END $$;

CREATE FUNCTION sparql.boolean(value boolean) RETURNS jsonb
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE value
        WHEN true THEN '{"type":"literal","value":"true","datatype":"http://www.w3.org/2001/XMLSchema#boolean"}'::jsonb
        WHEN false THEN '{"type":"literal","value":"false","datatype":"http://www.w3.org/2001/XMLSchema#boolean"}'::jsonb END
$$;

-- XPath 3.1 section 19.1.2.2, casting xs:double to xs:string: 0, -0, INF, -INF,
-- NaN; a magnitude in [1e-6, 1e6) as the decimal of the shortest text that
-- reads back exactly; otherwise XSD 1.1's canonical form: one nonzero digit
-- before the point, at least one after and no trailing zero beyond it, then E
-- and an exponent without + or leading zeros. An xs:float is passed as the
-- double its own shortest text reads as, so it keeps a float's digits and
-- falls on the same side of each bound as the float. A positive
-- extra_float_digits makes the text the shortest that reads back exactly.
CREATE FUNCTION sparql.format_double(value double precision) RETURNS text
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE SET extra_float_digits=1 AS $$
DECLARE lexical text := lower(value::text); sign text := ''; digits text; exponent integer;
BEGIN
    IF value='Infinity' THEN RETURN 'INF'; END IF;
    IF value='-Infinity' THEN RETURN '-INF'; END IF;
    IF value='NaN' THEN RETURN 'NaN'; END IF;
    IF value=0 THEN RETURN CASE WHEN left(lexical,1)='-' THEN '-0' ELSE '0' END; END IF;
    IF abs(value)>=0.000001 AND abs(value)<1000000 THEN RETURN sparql.format_decimal(lexical::numeric); END IF;
    IF left(lexical,1)='-' THEN sign := '-'; lexical := substr(lexical,2); END IF;
    exponent := coalesce(nullif(split_part(lexical,'e',2),''),'0')::integer;
    lexical := split_part(lexical,'e',1);
    exponent := exponent + length(split_part(lexical,'.',1)) - 1;
    digits := replace(lexical,'.','');
    exponent := exponent - length(digits) + length(ltrim(digits,'0'));
    digits := btrim(digits,'0');
    RETURN sign || left(digits,1) || '.' || coalesce(nullif(substr(digits,2),''),'0') || 'E' || exponent::text;
END $$;

-- XPath 3.1 section 19.1.2.2, casting xs:decimal to xs:string: an integral
-- value without a decimal point, otherwise no trailing zero. A nonfinite value
-- has none: NULL.
CREATE FUNCTION sparql.format_decimal(value numeric) RETURNS text
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN min_scale(value) IS NOT NULL THEN trim_scale(value)::text END
$$;

-- A result's byte count, or SQLSTATE 54000 once it is past the byte limit.
CREATE FUNCTION sparql.within(total bigint, bytes bigint) RETURNS bigint
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
BEGIN
    IF total>bytes THEN
        RAISE EXCEPTION 'SPARQL result exceeds % bytes; select fewer variables or rows, or page through it with ORDER BY, LIMIT and OFFSET',
            bytes USING ERRCODE='54000';
    END IF;
    RETURN total;
END $$;

-- A built value's byte count, or SQLSTATE 54000 once it is past bytes, its
-- building call's share of the byte limit.
CREATE FUNCTION sparql.built(total bigint, bytes bigint) RETURNS bigint
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
BEGIN
    IF total>bytes THEN
        RAISE EXCEPTION 'SPARQL value exceeds % bytes, its share of the byte limit; build a shorter value, or, in a query of more than 16 calls of CONCAT, REPLACE, UCASE, LCASE, ENCODE_FOR_URI, IRI, URI and GROUP_CONCAT, make fewer of them',
            bytes USING ERRCODE='54000';
    END IF;
    RETURN total;
END $$;

-- The value of an xsd:float or xsd:double lexical form. One past its datatype's
-- range is INF, -INF or a zero of its sign (XSD 1.1 part 2, floatingPointRound):
-- the form is too large when its first nonzero digit, moved by the exponent,
-- stands before the point. pg_input_is_valid tells a form the cast cannot read
-- without a subtransaction. The length bound is numeric's, and keeps the
-- exponent within one.
CREATE FUNCTION sparql.float_value(value text, kind text) RETURNS double precision
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE mantissa text; whole text;
BEGIN
    IF value IN ('INF','+INF','-INF','NaN') THEN RETURN replace(value,'INF','Infinity')::double precision; END IF;
    IF octet_length(value)>16383 THEN RETURN NULL; END IF;
    -- Of these characters the cast reads only the decimal form, and all of it.
    IF value !~ '[^0-9.eE+-]' AND (CASE kind WHEN 'float' THEN pg_input_is_valid(value,'real')
                                             ELSE pg_input_is_valid(value,'double precision') END) THEN
        RETURN CASE kind WHEN 'float' THEN value::real ELSE value::double precision END;
    END IF;
    IF value !~ '^[+-]?([0-9]+(\.[0-9]*)?|\.[0-9]+)([eE][+-]?[0-9]+)?$' THEN RETURN NULL; END IF;
    mantissa := ltrim(split_part(lower(value),'e',1),'+-');
    whole := ltrim(split_part(mantissa,'.',1),'0');
    RETURN (CASE WHEN starts_with(value,'-') THEN '-' ELSE '' END
            || CASE WHEN coalesce(nullif(split_part(lower(value),'e',2),''),'0')::numeric
                         + CASE WHEN whole<>'' THEN length(whole)
                                ELSE length(ltrim(split_part(mantissa,'.',2),'0'))-length(split_part(mantissa,'.',2)) END>0
                    THEN 'Infinity' ELSE '0' END)::double precision;
END $$;

CREATE FUNCTION sparql.float_numeric(value text, kind text) RETURNS numeric
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE SET extra_float_digits=3 AS $$
BEGIN
    RETURN sparql.float_value(value,kind)::text::numeric;
END $$;

-- A lexical form longer than 16,383 bytes, the most digits a numeric holds
-- after its point, is no number: so neither a cast below nor SUM can raise.
-- One CASE on the datatype, which PostgreSQL inlines into its caller.
CREATE FUNCTION sparql.numeric(term jsonb) RETURNS numeric
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE term->>'datatype'
        WHEN 'http://www.w3.org/2001/XMLSchema#integer' THEN
            CASE WHEN octet_length(term->>'value')<=16383 AND term->>'value' ~ '^[+-]?[0-9]+$'
                      AND term->>'type'='literal' THEN (term->>'value')::numeric END
        WHEN 'http://www.w3.org/2001/XMLSchema#decimal' THEN
            CASE WHEN octet_length(term->>'value')<=16383 AND term->>'value' ~ '^[+-]?([0-9]+(\.[0-9]*)?|\.[0-9]+)$'
                      AND term->>'type'='literal' THEN (term->>'value')::numeric END
        WHEN 'http://www.w3.org/2001/XMLSchema#double' THEN
            CASE WHEN (term->>'type'<>'literal') IS NOT TRUE THEN sparql.float_numeric(term->>'value','double') END
        WHEN 'http://www.w3.org/2001/XMLSchema#float' THEN
            CASE WHEN (term->>'type'<>'literal') IS NOT TRUE THEN sparql.float_numeric(term->>'value','float') END
        WHEN 'http://www.w3.org/2001/XMLSchema#nonPositiveInteger' THEN
            CASE WHEN (term->>'type'<>'literal') IS NOT TRUE AND octet_length(term->>'value')<=16383 AND term->>'value' ~ '^[+-]?[0-9]+$'
                      AND (term->>'value')::numeric<=0 THEN (term->>'value')::numeric END
        WHEN 'http://www.w3.org/2001/XMLSchema#negativeInteger' THEN
            CASE WHEN (term->>'type'<>'literal') IS NOT TRUE AND octet_length(term->>'value')<=16383 AND term->>'value' ~ '^[+-]?[0-9]+$'
                      AND (term->>'value')::numeric<0 THEN (term->>'value')::numeric END
        WHEN 'http://www.w3.org/2001/XMLSchema#nonNegativeInteger' THEN
            CASE WHEN (term->>'type'<>'literal') IS NOT TRUE AND octet_length(term->>'value')<=16383 AND term->>'value' ~ '^[+-]?[0-9]+$'
                      AND (term->>'value')::numeric>=0 THEN (term->>'value')::numeric END
        WHEN 'http://www.w3.org/2001/XMLSchema#positiveInteger' THEN
            CASE WHEN (term->>'type'<>'literal') IS NOT TRUE AND octet_length(term->>'value')<=16383 AND term->>'value' ~ '^[+-]?[0-9]+$'
                      AND (term->>'value')::numeric>0 THEN (term->>'value')::numeric END
        WHEN 'http://www.w3.org/2001/XMLSchema#long' THEN
            CASE WHEN (term->>'type'<>'literal') IS NOT TRUE AND octet_length(term->>'value')<=16383 AND term->>'value' ~ '^[+-]?[0-9]+$'
                      AND (term->>'value')::numeric BETWEEN -9223372036854775808 AND 9223372036854775807 THEN (term->>'value')::numeric END
        WHEN 'http://www.w3.org/2001/XMLSchema#int' THEN
            CASE WHEN (term->>'type'<>'literal') IS NOT TRUE AND octet_length(term->>'value')<=16383 AND term->>'value' ~ '^[+-]?[0-9]+$'
                      AND (term->>'value')::numeric BETWEEN -2147483648 AND 2147483647 THEN (term->>'value')::numeric END
        WHEN 'http://www.w3.org/2001/XMLSchema#short' THEN
            CASE WHEN (term->>'type'<>'literal') IS NOT TRUE AND octet_length(term->>'value')<=16383 AND term->>'value' ~ '^[+-]?[0-9]+$'
                      AND (term->>'value')::numeric BETWEEN -32768 AND 32767 THEN (term->>'value')::numeric END
        WHEN 'http://www.w3.org/2001/XMLSchema#byte' THEN
            CASE WHEN (term->>'type'<>'literal') IS NOT TRUE AND octet_length(term->>'value')<=16383 AND term->>'value' ~ '^[+-]?[0-9]+$'
                      AND (term->>'value')::numeric BETWEEN -128 AND 127 THEN (term->>'value')::numeric END
        WHEN 'http://www.w3.org/2001/XMLSchema#unsignedLong' THEN
            CASE WHEN (term->>'type'<>'literal') IS NOT TRUE AND octet_length(term->>'value')<=16383 AND term->>'value' ~ '^[+-]?[0-9]+$'
                      AND (term->>'value')::numeric BETWEEN 0 AND 18446744073709551615 THEN (term->>'value')::numeric END
        WHEN 'http://www.w3.org/2001/XMLSchema#unsignedInt' THEN
            CASE WHEN (term->>'type'<>'literal') IS NOT TRUE AND octet_length(term->>'value')<=16383 AND term->>'value' ~ '^[+-]?[0-9]+$'
                      AND (term->>'value')::numeric BETWEEN 0 AND 4294967295 THEN (term->>'value')::numeric END
        WHEN 'http://www.w3.org/2001/XMLSchema#unsignedShort' THEN
            CASE WHEN (term->>'type'<>'literal') IS NOT TRUE AND octet_length(term->>'value')<=16383 AND term->>'value' ~ '^[+-]?[0-9]+$'
                      AND (term->>'value')::numeric BETWEEN 0 AND 65535 THEN (term->>'value')::numeric END
        WHEN 'http://www.w3.org/2001/XMLSchema#unsignedByte' THEN
            CASE WHEN (term->>'type'<>'literal') IS NOT TRUE AND octet_length(term->>'value')<=16383 AND term->>'value' ~ '^[+-]?[0-9]+$'
                      AND (term->>'value')::numeric BETWEEN 0 AND 255 THEN (term->>'value')::numeric END
    END
$$;

CREATE FUNCTION sparql.numeric_kind(datatype text) RETURNS text
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN datatype IS NULL THEN NULL
                WHEN datatype='http://www.w3.org/2001/XMLSchema#decimal' THEN 'decimal'
                WHEN datatype='http://www.w3.org/2001/XMLSchema#double' THEN 'double'
                WHEN datatype='http://www.w3.org/2001/XMLSchema#float' THEN 'float'
                WHEN datatype IN (
                    'http://www.w3.org/2001/XMLSchema#integer', 'http://www.w3.org/2001/XMLSchema#nonPositiveInteger',
                    'http://www.w3.org/2001/XMLSchema#negativeInteger', 'http://www.w3.org/2001/XMLSchema#long',
                    'http://www.w3.org/2001/XMLSchema#int', 'http://www.w3.org/2001/XMLSchema#short',
                    'http://www.w3.org/2001/XMLSchema#byte', 'http://www.w3.org/2001/XMLSchema#nonNegativeInteger',
                    'http://www.w3.org/2001/XMLSchema#unsignedLong', 'http://www.w3.org/2001/XMLSchema#unsignedInt',
                    'http://www.w3.org/2001/XMLSchema#unsignedShort', 'http://www.w3.org/2001/XMLSchema#unsignedByte',
                    'http://www.w3.org/2001/XMLSchema#positiveInteger')
                THEN 'integer' END
$$;

CREATE FUNCTION sparql.nan(term jsonb) RETURNS boolean
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT term->>'value'='NaN' AND term->>'type'='literal'
       AND term->>'datatype' IN ('http://www.w3.org/2001/XMLSchema#float','http://www.w3.org/2001/XMLSchema#double')
$$;

-- A float goes through its own shortest text, so it is not spelled with a
-- double's digits.
CREATE FUNCTION sparql.float_number(value numeric, datatype text) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE SET extra_float_digits=1 AS $$
DECLARE lexical text := sparql.format_double(CASE WHEN datatype='http://www.w3.org/2001/XMLSchema#float'
                            THEN (value::real)::text::double precision ELSE value::double precision END);
BEGIN
    RETURN sparql.term(lexical,'literal',datatype);
END $$;

-- A computed number of a datatype, by its local name or its IRI.
CREATE FUNCTION sparql.number(value numeric, datatype text) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE lexical text; iri text := CASE WHEN starts_with(datatype,'http:') THEN datatype
                                       ELSE 'http://www.w3.org/2001/XMLSchema#' || datatype END;
BEGIN
    IF iri IN ('http://www.w3.org/2001/XMLSchema#float','http://www.w3.org/2001/XMLSchema#double') THEN
        RETURN sparql.float_number(value,iri);
    END IF;
    lexical := sparql.format_decimal(value);
    RETURN sparql.term(lexical,'literal',iri);
END $$;

-- 2^128-2^103 rounds up to infinity, 2^-150 down to zero; DBL_MAX leaves out
-- the infinities and NaN, sorted above them.
CREATE FUNCTION sparql.real_raises(d double precision) RETURNS boolean
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT abs(d) BETWEEN 3.4028235677973366e38 AND 1.7976931348623157e308
           OR d<>0 AND abs(d)<=power(2::double precision,-150)
$$;

-- Below 2^970 one operand cannot carry the other past DBL_MAX; above it the
-- halves are exact and their sum, which cannot overflow, rounds alike.
CREATE FUNCTION sparql.double_sum_raises(a double precision,b double precision) RETURNS boolean
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN abs(a) BETWEEN power(2::double precision,970) AND 1.7976931348623157e308
                 AND abs(b) BETWEEN power(2::double precision,970) AND 1.7976931348623157e308
                THEN abs(a*0.5+b*0.5)>=power(2::double precision,1023) ELSE false END
$$;

-- Promote native floating inputs without losing signed zero or float precision.
-- A number past the width's range is an infinity or a zero of its sign; a
-- numeric casts through its text, which pg_input_is_valid tests.
CREATE FUNCTION sparql.floating(term jsonb,kind text) RETURNS double precision
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE source text := sparql.numeric_kind(term->>'datatype'); result double precision; value numeric;
BEGIN
    IF source IS NULL OR term->>'type'<>'literal' THEN RETURN NULL; END IF;
    IF source IN ('float','double') THEN
        result := sparql.float_value(term->>'value',source);
        IF source='float' OR kind<>'float' THEN RETURN CASE kind WHEN 'float' THEN result::real WHEN 'double' THEN result END; END IF;
        IF sparql.real_raises(result) THEN
            RETURN sign(result)*CASE WHEN abs(result)<1 THEN 0::double precision ELSE 'Infinity' END;
        END IF;
        RETURN result::real;
    END IF;
    value := sparql.numeric(term);
    IF (CASE kind WHEN 'float' THEN pg_input_is_valid(value::text,'real')
                  WHEN 'double' THEN pg_input_is_valid(value::text,'double precision') END) IS FALSE THEN
        RETURN sign(value)::double precision * CASE WHEN abs(value)<1 THEN 0::double precision ELSE 'Infinity' END;
    END IF;
    RETURN CASE kind WHEN 'float' THEN value::real WHEN 'double' THEN value::double precision END;
END $$;

-- The decimals that a float or double literal's value v is the promotion of
-- (SPARQL 1.1 section 17.3), {low, high, closed}: closed is 1 where low and
-- high promote to v, as round-half-even takes a midpoint to the even
-- significand. low and high are the exact midpoints between v and its
-- neighbours, an infinity's far one numeric's infinity: the casts that
-- sparql.floating makes round a numeric's text through strtof and strtod, to
-- nearest. {NaN,NaN,0} for NaN; NULL where the term has no value.
CREATE FUNCTION sparql.rounding(term jsonb) RETURNS numeric[]
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE
    single boolean := term->>'datatype'='http://www.w3.org/2001/XMLSchema#float';
    value double precision := CASE WHEN (term->>'type'<>'literal') IS NOT TRUE
        THEN sparql.float_value(term->>'value',CASE WHEN single THEN 'float' ELSE 'double' END) END;
    width integer := CASE WHEN single THEN 23 ELSE 52 END;
    top integer := CASE WHEN single THEN 255 ELSE 2047 END;
    bias integer := CASE WHEN single THEN 150 ELSE 1075 END;
    bits bigint; field integer; significand numeric; scale integer; quarter numeric;
    low numeric; high numeric; closed integer;
BEGIN
    IF value IS NULL THEN RETURN NULL; END IF;
    IF value='NaN' THEN RETURN ARRAY['NaN','NaN',0]::numeric[]; END IF;
    bits := CASE WHEN single THEN ('x'||encode(float4send(abs(value)::real),'hex'))::bit(32)::integer
                 ELSE ('x'||encode(float8send(abs(value)),'hex'))::bit(64)::bigint END;
    field := bits>>width;
    -- An infinity's low edge is the largest finite value's high one.
    significand := CASE WHEN field=top THEN 2::numeric^(width+1)-1
                        ELSE (bits&((1::bigint<<width)-1)) + CASE WHEN field>0 THEN 2::numeric^width ELSE 0 END END;
    -- A quarter of the last significand bit, exact: 2^-k is 5^k/10^k.
    scale := greatest(least(field,top-1),1)-bias-2;
    quarter := CASE WHEN scale>=0 THEN 2::numeric^scale ELSE 5::numeric^(-scale)*('1e'||scale)::numeric END;
    high := (4*significand+2)*quarter;
    -- Below a power of two but the least normal the neighbour is half as far.
    low := (4*significand-CASE WHEN significand=2::numeric^width AND field>1 THEN 1 ELSE 2 END)*quarter;
    closed := 1-(significand%2)::integer;
    IF field=top THEN low := high; high := 'Infinity'; closed := 1; END IF;
    RETURN CASE WHEN value<0 THEN ARRAY[-high,-low,closed] ELSE ARRAY[low,high,closed] END;
END $$;

-- Of `x op d`, x a number SPARQL promotes to float or double literal d's type
-- and op '<', '<=', '>' or '>=': the edge e with x op d exactly when x <= e
-- (op '<' or '<='), or x >= e (op '>' or '>='), and x <> sparql.promoted_open.
-- NaN is no decimal's promotion: its e is -Infinity or NaN, past every x.
CREATE FUNCTION sparql.promoted_edge(term jsonb,op text) RETURNS numeric
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE bounds numeric[] := sparql.rounding(term);
BEGIN
    IF bounds[1]='NaN' THEN RETURN CASE WHEN op IN ('<','<=') THEN '-Infinity' ELSE 'NaN' END; END IF;
    RETURN CASE WHEN op IN ('<','>=') THEN bounds[1] ELSE bounds[2] END;
END $$;

-- sparql.promoted_edge where it fails `x op d` itself, else NaN, which no
-- decimal x is.
CREATE FUNCTION sparql.promoted_open(term jsonb,op text) RETURNS numeric
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE bounds numeric[] := sparql.rounding(term);
BEGIN
    IF bounds IS NULL THEN RETURN NULL; END IF;
    RETURN CASE WHEN (op IN ('<','>'))=(bounds[3]=1) THEN sparql.promoted_edge(term,op) ELSE 'NaN' END;
END $$;

CREATE FUNCTION sparql.ebv(term jsonb) RETURNS boolean
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE kind text := term->>'datatype'; value numeric;
BEGIN
    IF term->>'type'<>'literal' THEN RETURN NULL; END IF;
    IF kind='http://www.w3.org/2001/XMLSchema#boolean' THEN
        RETURN term->>'value' IN ('true','1');
    END IF;
    IF kind IS NULL OR kind IN ('http://www.w3.org/2001/XMLSchema#string',
                               'http://www.w3.org/1999/02/22-rdf-syntax-ns#langString') THEN
        RETURN length(term->>'value')>0;
    END IF;
    IF sparql.numeric_kind(kind) IS NULL THEN RETURN NULL; END IF;
    value := sparql.numeric(term);
    RETURN coalesce(value<>0 AND value<>'NaN'::numeric,false);
END $$;

-- One CASE, which PostgreSQL inlines into its caller. A float or double literal
-- is its own value at either width, and NaN only as the lexical form NaN.
CREATE FUNCTION sparql.compare(a jsonb,b jsonb) RETURNS integer
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE
        WHEN a IS NULL OR b IS NULL THEN NULL
        WHEN sparql.numeric_kind(a->>'datatype') IS NULL OR sparql.numeric_kind(b->>'datatype') IS NULL THEN
            CASE WHEN a->>'type'<>'literal' OR b->>'type'<>'literal' THEN NULL
                 WHEN coalesce(a->>'datatype','http://www.w3.org/2001/XMLSchema#string')='http://www.w3.org/2001/XMLSchema#string'
                      AND coalesce(b->>'datatype','http://www.w3.org/2001/XMLSchema#string')='http://www.w3.org/2001/XMLSchema#string' THEN
                     CASE WHEN lower(coalesce(a->>'xml:lang','') COLLATE "C")<>lower(coalesce(b->>'xml:lang','') COLLATE "C") THEN NULL
                          WHEN (a->>'value') COLLATE "C"<(b->>'value') COLLATE "C" THEN -1
                          WHEN (a->>'value') COLLATE "C">(b->>'value') COLLATE "C" THEN 1 ELSE 0 END
                 WHEN a->>'datatype' IS DISTINCT FROM b->>'datatype' THEN NULL
                 WHEN a->>'datatype'='http://www.w3.org/2001/XMLSchema#boolean'
                      AND a->>'value' IN ('true','false','1','0') AND b->>'value' IN ('true','false','1','0') THEN
                     (a->>'value' IN ('true','1'))::integer-(b->>'value' IN ('true','1'))::integer
                 WHEN a->>'datatype' IN ('http://www.w3.org/2001/XMLSchema#dateTime','http://www.w3.org/2001/XMLSchema#date') THEN
                     timestamptz_cmp(sparql.instant(a->>'value',a->>'datatype'),sparql.instant(b->>'value',b->>'datatype'))
                 WHEN a->>'datatype'='http://www.w3.org/2001/XMLSchema#time' THEN
                     timestamptz_cmp(sparql.time_instant(a->>'value'),sparql.time_instant(b->>'value'))
            END
        WHEN a->>'datatype' IN ('http://www.w3.org/2001/XMLSchema#float','http://www.w3.org/2001/XMLSchema#double')
             OR b->>'datatype' IN ('http://www.w3.org/2001/XMLSchema#float','http://www.w3.org/2001/XMLSchema#double') THEN
            CASE WHEN a->>'value'='NaN' AND a->>'datatype' IN ('http://www.w3.org/2001/XMLSchema#float','http://www.w3.org/2001/XMLSchema#double')
                      OR b->>'value'='NaN' AND b->>'datatype' IN ('http://www.w3.org/2001/XMLSchema#float','http://www.w3.org/2001/XMLSchema#double')
                 THEN NULL
                 ELSE btfloat8cmp(
                     CASE WHEN a->>'datatype' IN ('http://www.w3.org/2001/XMLSchema#float','http://www.w3.org/2001/XMLSchema#double')
                               AND (a->>'type'<>'literal') IS NOT TRUE
                          THEN sparql.float_value(a->>'value',CASE a->>'datatype' WHEN 'http://www.w3.org/2001/XMLSchema#float' THEN 'float' ELSE 'double' END)
                          ELSE sparql.floating(a,CASE b->>'datatype' WHEN 'http://www.w3.org/2001/XMLSchema#double' THEN 'double' ELSE 'float' END) END,
                     CASE WHEN b->>'datatype' IN ('http://www.w3.org/2001/XMLSchema#float','http://www.w3.org/2001/XMLSchema#double')
                               AND (b->>'type'<>'literal') IS NOT TRUE
                          THEN sparql.float_value(b->>'value',CASE b->>'datatype' WHEN 'http://www.w3.org/2001/XMLSchema#float' THEN 'float' ELSE 'double' END)
                          ELSE sparql.floating(b,CASE a->>'datatype' WHEN 'http://www.w3.org/2001/XMLSchema#double' THEN 'double' ELSE 'float' END) END) END
        ELSE numeric_cmp(sparql.numeric(a),sparql.numeric(b))
    END
$$;

CREATE FUNCTION sparql.equal(a jsonb,b jsonb) RETURNS boolean
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
BEGIN
    RETURN CASE
        WHEN a=b THEN sparql.nan(a) IS NOT TRUE
        WHEN a->>'type'<>'literal' OR b->>'type'<>'literal' THEN false
        WHEN NOT a ? 'datatype' AND NOT b ? 'datatype' THEN
            a->>'value'=b->>'value' AND lower(coalesce(a->>'xml:lang','') COLLATE "C")=lower(coalesce(b->>'xml:lang','') COLLATE "C")
        WHEN a->>'datatype' IN ('http://www.w3.org/2001/XMLSchema#integer','http://www.w3.org/2001/XMLSchema#decimal')
             AND b->>'datatype' IN ('http://www.w3.org/2001/XMLSchema#integer','http://www.w3.org/2001/XMLSchema#decimal') THEN
            sparql.numeric(a)=sparql.numeric(b)
        -- RDF term identity still holds for an ill-typed literal, but never for NaN.
        ELSE coalesce(sparql.compare(a,b)=0,
                      CASE WHEN sparql.nan(a) OR sparql.nan(b) THEN false
                           WHEN sparql.normalize(a)=sparql.normalize(b) THEN true
                           WHEN a ? 'xml:lang' OR b ? 'xml:lang' THEN false END)
    END;
END $$;

CREATE FUNCTION sparql.relation(op text,a jsonb,b jsonb) RETURNS boolean
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE ordering integer;
BEGIN
    ordering := sparql.compare(a,b);
    IF ordering IS NULL AND (sparql.nan(a) OR sparql.nan(b)) THEN RETURN false; END IF;
    RETURN CASE op WHEN '<' THEN ordering<0 WHEN '<=' THEN ordering<=0
                   WHEN '>' THEN ordering>0 WHEN '>=' THEN ordering>=0 END;
END $$;

CREATE FUNCTION sparql.float_arithmetic(op text,a jsonb,b jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE PARALLEL SAFE SET extra_float_digits=3 AS $$
DECLARE kind text; af double precision; bf double precision; result double precision;
    bits bigint; am numeric; bm numeric; top numeric; bottom numeric; shift integer;
BEGIN
    IF op IN ('u+','u-') THEN
        kind := sparql.numeric_kind(b->>'datatype');
        bf := sparql.floating(b,kind);
        IF op='u-' THEN bf := -bf; END IF;
        IF kind='float' THEN bf := (bf::real)::text::double precision; END IF;
        RETURN sparql.term(sparql.format_double(bf),'literal',b->>'datatype');
    END IF;
    kind := CASE WHEN a->>'datatype' LIKE '%#double' OR b->>'datatype' LIKE '%#double' THEN 'double' ELSE 'float' END;
    af:=sparql.floating(a,kind); bf:=sparql.floating(b,kind);
    IF af IS NULL OR bf IS NULL THEN RETURN NULL; END IF;
    IF op='/' AND bf=0 THEN
        result := CASE WHEN af=0 OR af='NaN'::double precision THEN 'NaN'
            WHEN (get_byte(float8send(af),0)&128)<>(get_byte(float8send(bf),0)&128) THEN '-Infinity'
            ELSE 'Infinity' END::double precision;
    ELSIF kind='float' THEN
        -- Two reals' result rounded once to double and again to real is the
        -- real op's own (53 >= 2*24+2), and raises where the real op does.
        result := CASE op WHEN '+' THEN af+bf WHEN '-' THEN af-bf WHEN '*' THEN af*bf WHEN '/' THEN af/bf END;
        IF sparql.real_raises(result) THEN RETURN NULL; END IF;
        result := (result::real)::text::double precision;
    ELSIF op IN ('+','-') THEN
        IF sparql.double_sum_raises(af,CASE op WHEN '+' THEN bf ELSE -bf END) THEN RETURN NULL; END IF;
        result := CASE op WHEN '+' THEN af+bf ELSE af-bf END;
    ELSE
        IF NOT (abs(af) BETWEEN power(2::double precision,-500) AND power(2::double precision,500)
                AND abs(bf) BETWEEN power(2::double precision,-500) AND power(2::double precision,500))
           AND abs(af) BETWEEN 5e-324 AND 1.7976931348623157e308 AND abs(bf) BETWEEN 5e-324 AND 1.7976931348623157e308 THEN
            -- The exact result is top/bottom*2^shift, from the IEEE fields of |af| and
            -- |bf|; it rounds past DBL_MAX from (2^54-1)*2^970 up, to zero from 2^-1075 down.
            bits := ('x' || encode(float8send(abs(af)),'hex'))::bit(64)::bigint;
            am := (bits&4503599627370495) + CASE WHEN bits>>52>0 THEN 4503599627370496 ELSE 0 END;
            shift := greatest(bits>>52,1)-1075;
            bits := ('x' || encode(float8send(abs(bf)),'hex'))::bit(64)::bigint;
            bm := (bits&4503599627370495) + CASE WHEN bits>>52>0 THEN 4503599627370496 ELSE 0 END;
            IF op='*' THEN
                top := am*bm; bottom := 1; shift := shift+greatest(bits>>52,1)-1075;
            ELSE
                top := am; bottom := bm; shift := shift-greatest(bits>>52,1)+1075;
            END IF;
            IF top*power(2::numeric,greatest(shift-970,0)) >= (power(2::numeric,54)-1)*bottom*power(2::numeric,greatest(970-shift,0))
               OR top*power(2::numeric,greatest(shift+1075,0)) <= bottom*power(2::numeric,greatest(-1075-shift,0)) THEN
                RETURN NULL;
            END IF;
        END IF;
        result := CASE op WHEN '*' THEN af*bf ELSE af/bf END;
    END IF;
    RETURN sparql.term(sparql.format_double(result),'literal','http://www.w3.org/2001/XMLSchema#' || kind);
END $$;

-- No result of two exact operands is past a numeric's range: sparql.numeric
-- reads at most 16,383 digits.
CREATE FUNCTION sparql.arithmetic(op text,a jsonb,b jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE PARALLEL SAFE AS $$
DECLARE akind text := a->>'datatype'; bkind text := b->>'datatype'; av numeric; bv numeric;
BEGIN
    IF akind IN ('http://www.w3.org/2001/XMLSchema#float','http://www.w3.org/2001/XMLSchema#double')
       OR bkind IN ('http://www.w3.org/2001/XMLSchema#float','http://www.w3.org/2001/XMLSchema#double') THEN
        RETURN sparql.float_arithmetic(op,a,b);
    END IF;
    av := sparql.numeric(a); bv := sparql.numeric(b);
    av := CASE op WHEN '+' THEN av+bv WHEN '-' THEN av-bv WHEN '*' THEN av*bv
                  WHEN '/' THEN av/nullif(bv,0) WHEN 'u-' THEN -bv WHEN 'u+' THEN bv END;
    RETURN sparql.number(av,CASE WHEN op='/' OR akind='http://www.w3.org/2001/XMLSchema#decimal'
                                   OR bkind='http://www.w3.org/2001/XMLSchema#decimal' THEN 'decimal' ELSE 'integer' END);
END $$;

-- A term's ORDER BY key (SPARQL 1.1 section 15.1), separate from expression
-- comparison: blank, IRI, then literals: numbers by value, booleans, dates by
-- instant, times by their instant on 1972-12-31, then the rest by lexical
-- form, language and datatype. An unbound term's key is NULL, made without a
-- call; the caller sorts it lowest. The caller keeps the selected original
-- RDF term. A record compares its fields in order, so text compares by code
-- point whatever the database's collation.
CREATE TYPE sparql.order_key AS (kind integer, value numeric, lexical text COLLATE "C",
                                 language text COLLATE "C", datatype text COLLATE "C");

CREATE FUNCTION sparql.order(term jsonb) RETURNS sparql.order_key
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE value numeric := sparql.numeric(term);
BEGIN
    RETURN CASE
        WHEN term->>'type'='bnode' THEN ROW(1,NULL,term->>'value',NULL,NULL)::sparql.order_key
        WHEN term->>'type'='uri' THEN ROW(2,NULL,term->>'value',NULL,NULL)::sparql.order_key
        WHEN term->>'datatype' IS NULL THEN ROW(7,NULL,term->>'value',lower((term->>'xml:lang') COLLATE "C"),NULL)::sparql.order_key
        WHEN term->>'datatype'='http://www.w3.org/2001/XMLSchema#boolean' THEN
            ROW(4,sparql.ebv(term)::integer,term->>'value',NULL,term->>'datatype')::sparql.order_key
        WHEN term->>'datatype' IN ('http://www.w3.org/2001/XMLSchema#dateTime','http://www.w3.org/2001/XMLSchema#date') THEN
            ROW(5,extract(epoch FROM sparql.instant(term->>'value',term->>'datatype')),term->>'value',NULL,term->>'datatype')::sparql.order_key
        WHEN term->>'datatype'='http://www.w3.org/2001/XMLSchema#time' THEN
            ROW(6,extract(epoch FROM sparql.time_instant(term->>'value')),term->>'value',NULL,term->>'datatype')::sparql.order_key
        WHEN value IS NOT NULL THEN ROW(3,value,term->>'value',NULL,term->>'datatype')::sparql.order_key
        ELSE ROW(7,NULL,term->>'value',lower((term->>'xml:lang') COLLATE "C"),term->>'datatype')::sparql.order_key
    END;
END $$;

-- XML whitespace is ignored; the trimmed lexical form must fit the
-- 16,383-byte limit also used by sparql.numeric.
CREATE FUNCTION sparql.text_integer(value text) RETURNS numeric
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN octet_length(btrim(value,E' \t\r\n'))<=16383
                THEN substring(value FROM E'^[ \t\r\n]*([+-]?[0-9]+)[ \t\r\n]*$')::numeric END
$$;

-- The seven SPARQL constructor datatypes and numeric derived types. A bad
-- cast is an expression error; it must not cancel the surrounding query.
CREATE FUNCTION sparql.cast(datatype text,term jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE SET extra_float_digits=3 AS $$
DECLARE x constant text := 'http://www.w3.org/2001/XMLSchema#';
    a jsonb := sparql.normalize(term); value text := a->>'value';
    source text := coalesce(a->>'datatype',x || 'string');
    target text := substring(datatype FROM length(x)+1); kind text := sparql.numeric_kind(datatype);
    n numeric; flag boolean; result jsonb; floating double precision;
BEGIN
    IF NOT starts_with(datatype,x) OR a ? 'xml:lang' THEN RETURN NULL; END IF;
    IF target='string' AND a->>'type'='uri' THEN RETURN sparql.term(value); END IF;
    IF a->>'type'<>'literal' THEN RETURN NULL; END IF;
    IF source=x || 'boolean' THEN
        flag := CASE value WHEN 'true' THEN true WHEN '1' THEN true WHEN 'false' THEN false WHEN '0' THEN false END;
        IF flag IS NULL THEN RETURN NULL; END IF;
        n := CASE WHEN flag THEN 1 ELSE 0 END;
    ELSIF sparql.numeric_kind(source) IS NOT NULL THEN
        n := sparql.numeric(a); IF n IS NULL THEN RETURN NULL; END IF;
    ELSIF source IN (x || 'dateTime',x || 'date') THEN
        IF sparql.instant(value,source) IS NULL THEN RETURN NULL; END IF;
    ELSIF source<>x || 'string' THEN RETURN NULL;
    END IF;
    IF target='string' THEN
        IF flag IS NOT NULL THEN RETURN sparql.term(flag::text); END IF;
        IF n IS NULL THEN RETURN sparql.term(value); END IF;
        RETURN sparql.term(CASE sparql.numeric_kind(source)
            WHEN 'double' THEN sparql.format_double(sparql.floating(a,'double'))
            WHEN 'float' THEN sparql.format_double((sparql.floating(a,'float')::real)::text::double precision)
            ELSE sparql.format_decimal(n) END);
    END IF;
    IF source=x || 'string' THEN value:=btrim(value,E' \t\r\n'); END IF;
    IF target='boolean' THEN
        RETURN sparql.boolean(CASE WHEN source=x || 'string' THEN
            CASE value WHEN 'true' THEN true WHEN '1' THEN true WHEN 'false' THEN false WHEN '0' THEN false END
            WHEN n IS NOT NULL THEN n<>0 AND n<>'NaN'::numeric END);
    END IF;
    IF target IN ('dateTime','date') THEN
        IF source NOT IN (x || 'string',datatype) OR sparql.instant(value,datatype) IS NULL THEN RETURN NULL; END IF;
        RETURN sparql.term(value,'literal',datatype);
    END IF;
    IF kind IS NULL THEN RETURN NULL; END IF;
    IF source=x || 'string' THEN
        n:=CASE WHEN target='integer' THEN sparql.text_integer(value)
                ELSE sparql.numeric(sparql.term(value,'literal',datatype)) END;
    END IF;
    IF n IS NULL OR kind IN ('integer','decimal') AND n IN ('Infinity'::numeric,'-Infinity'::numeric,'NaN'::numeric) THEN RETURN NULL; END IF;
    IF kind IN ('float','double') THEN
        floating:=sparql.floating(CASE WHEN source=x || 'string' THEN sparql.term(value,'literal',datatype)
            WHEN flag IS NOT NULL THEN sparql.number(n,'integer') ELSE a END,kind);
        IF kind='float' THEN floating:=(floating::real)::text::double precision; END IF;
        RETURN sparql.term(sparql.format_double(floating),'literal',datatype);
    END IF;
    IF kind='integer' THEN n:=trunc(n); END IF;
    result:=sparql.number(n,datatype);
    n:=sparql.numeric(result);
    RETURN CASE WHEN n IS NOT NULL THEN sparql.number(n,datatype) END;
END $$;

-- RFC 3986 section 5.2, including dot segments, query and fragment merging.
-- An existing IRI is unchanged; string arguments use the query's base. A
-- resolved IRI has at most the reference's and the base's bytes and one; it is
-- built, then raises SQLSTATE 54000 once it passes its share of the byte limit.
CREATE FUNCTION sparql.iri(bytes bigint,term jsonb,base text) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE PARALLEL SAFE AS $$
DECLARE a jsonb:=sparql.normalize(term); value text:=a->>'value'; r text[]; b text[];
    pattern constant text:='^(([^:/?#]+):)?(//([^/?#]*))?([^?#]*)(\?([^#]*))?(#(.*))?$';
    scheme text; authority text; path text; query text; parts text[]; part text; first integer:=1; depth integer:=0;
    result text;
BEGIN
    IF a->>'type'='uri' THEN RETURN a; END IF;
    IF a->>'type' IS DISTINCT FROM 'literal' OR a ? 'datatype' OR a ? 'xml:lang'
       OR value ~ '[[:cntrl:] <>"{}|^`\\]' OR value ~ '%($|[^0-9A-Fa-f]|[0-9A-Fa-f]($|[^0-9A-Fa-f]))' THEN RETURN NULL; END IF;
    r:=regexp_match(value,pattern); b:=regexp_match(base,pattern);
    scheme:=coalesce(r[1],b[1]);
    IF scheme IS NULL OR scheme !~ '^[A-Za-z][A-Za-z0-9+.-]*:$' THEN RETURN NULL; END IF;
    IF r[1] IS NOT NULL THEN RETURN sparql.term(value,'uri'); END IF;
    authority:=r[3]; path:=r[5]; query:=r[6];
    IF r[1] IS NULL AND r[3] IS NULL THEN
        authority:=b[3];
        IF path='' THEN
            result:=scheme || coalesce(authority,'') || b[5] || coalesce(query,b[6],'') || coalesce(r[8],'');
            PERFORM sparql.built(octet_length(result),bytes);
            RETURN sparql.term(result,'uri');
        END IF;
        IF left(path,1)<>'/' THEN path:=CASE WHEN authority IS NOT NULL AND b[5]='' THEN '/'
            ELSE regexp_replace(b[5],'[^/]*$','') END || path; END IF;
    END IF;
    parts:=string_to_array(path,'/');
    WHILE parts[first] IN ('.','..') LOOP first:=first+1; END LOOP;
    -- The output's segments are parts[1:depth], each with the slash before it.
    FOR pos IN first..cardinality(parts) LOOP
        part:=parts[pos];
        IF pos>first THEN
            IF part='..' THEN depth:=greatest(0,depth-1); END IF;
            IF part IN ('.','..') THEN
                IF pos<cardinality(parts) THEN CONTINUE; END IF;
                part:='';
            END IF;
            part:='/' || part;
        END IF;
        depth:=depth+1; parts[depth]:=part;
    END LOOP;
    path:=array_to_string(parts[1:depth],'');
    result:=scheme || coalesce(authority,'') || path || coalesce(query,'') || coalesce(r[8],'');
    PERFORM sparql.built(octet_length(result),bytes);
    RETURN sparql.term(result,'uri');
END $$;

-- The code points with another case under pg_c_utf8, so that counting a range's
-- case images costs its cased points, not its width.
CREATE TABLE sparql.cases(point int PRIMARY KEY,lower int NOT NULL,upper int NOT NULL);
INSERT INTO sparql.cases
    SELECT x,lo,up FROM generate_series(1,1114111) x,
        LATERAL (SELECT ascii(lower(chr(x) COLLATE "pg_c_utf8")) lo,ascii(upper(chr(x) COLLATE "pg_c_utf8")) up) c
     WHERE x NOT BETWEEN 55296 AND 57343 AND (lo<>x OR up<>x);
GRANT SELECT ON sparql.cases TO PUBLIC;

-- The operand of `~`, or of REPLACE when extent, for an XPath pattern and flags:
-- the flags embedded, the pattern translated, NULL for a flag XPath lacks, a
-- pattern PostgreSQL rejects or one of REPLACE that matches '', SQLSTATE 0A000
-- past its limits. The trial compile is regexp_like's, without captures
-- (REG_NOSUB), which PostgreSQL's cache then serves.
-- XPath's flags, and its syntax and escapes that PostgreSQL has; \w, \s and \d
-- are PostgreSQL's classes. REPLACE takes the longest match, or the shortest where
-- its quantifiers are reluctant; XPath takes the first its alternatives and
-- quantifiers give. What PostgreSQL does not share raises 0A000. A dot skips the
-- newline where a negated class does not, and 'x' starts no # comment.
-- Each matcher PostgreSQL runs reserves 112s + 4(2s+1)⌈s/32⌉ + 48sc bytes for s
-- states and c colors (newdfa, rege_dfa.c:606-690), and past 1 GiB a request
-- fails with an internal error. So a pattern raises 0A000 where bounds on s and c
-- counted from its text make that pass 4 MiB, for the whole pattern or, with a
-- back-reference or a capture REPLACE keeps, for its subexpressions' matchers
-- together, which cdissect keeps until the execution ends (getsubdfa,
-- regexec.c:377-391). ^ and $ in groups that follow one another multiply the
-- states, and in a loop past any bound.
-- Its compile is bounded too, by the bytes its NFAs' states and arcs take at
-- their most, counted from its text. fixempties gives each state a copy of
-- every other in-arc of each state that reaches it by no character
-- (regc_nfa.c:2076, :2222, :2242): N optional items of k colors in a row leave
-- kN(N+1)/2 arcs, which every later pass walks. So a pattern raises 0A000
-- where those bytes pass 4 MiB, and where the states its start reaches by no
-- character times its arcs pass 2,000,000: makesearch moves each in-arc of each such state
-- (regcomp.c:622-716), scanning a chain of arcs for each (newarc,
-- regc_nfa.c:298-310). They bound what REPLACE's compile with captures takes
-- at once too: each node's NFA is part of the counted text, freed before the
-- next (nfanode, regcomp.c:2352-2384; regc_nfa.c:117, :124). Its time is the
-- nodes' together, which a statement timeout ends.
CREATE FUNCTION sparql.regex_operand(pattern text,flags text,extent boolean DEFAULT false) RETURNS text
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE translated text; operand text; empty boolean;
        class text:='(?!\^\])\^?(?:\\.|\[:[a-z]*:\]|[^][\\])+\]';
        tokens text[]:='{}'; firsts int[]; token text; greedy text; reluctant text;
        quoted boolean:=flags LIKE '%q%'; icase boolean:=flags LIKE '%i%';
        t float8:=0; z float8:=0; nul boolean:=true; items int:=0; bt float8:=0; bz float8:=0; bnul boolean:=false;
        messy boolean:=false; cap int:=0; ncap int:=0; caps float8[]:='{}'; capw float8[]:='{}'; gpos int:=0;
        stack float8[]:='{}'; sd int:=0; fr float8[]; anchors int:=0; pt float8; pz float8; pnul boolean;
        lt float8; lz float8; lnul boolean; lkind int; lpos int;
        it float8; iz float8; inul boolean; kind int; rmin int; rmax int; k int;
        zero constant float8[]:='{0,0,0,0,0,0,0,0,0}'; wv float8[]:='{0,0,0,0,0,0,0,1,0}'; wb float8[]:=zero; wp float8[]; wl float8[]; wi float8[];
        ep float8; eq float8; rq float8; backref boolean:=false;
        ch text; lc text; uc text; cv int[]; els int[]; xb int; yb int; fi int; tn int; dp int:=0; hb int[];
        name text; img int[]; neg boolean; pcl text[]; ncl text[]; rec boolean; cn text[]:='{}';
        cols float8:=1; live float8:=1; peak float8:=1; oh float8; lw float8:=0; hc float8:=0; ku float8; ph float8;
        lows int[]; bl int[]:='[0:0]={2048}'; br int[]:='[0:0]={1}'; nblk int:=0;
        ho int[]:='{}'; hn int[]:='{}'; hp int[]:='{}'; hl int[]:='{}'; hh int[]:='{}'; hr int; rb int[]:='[0:0]={0}'; nrow int:=0;
        ga int[]; gb int[]; gs int[]; gc int[]; gt int[]; jn int; jm int; xi int[];
        subs int[]:='{}'; mk int[]:='{}'; cb float8[]:='{}'; bnd float8[]:='{}'; dirty int[]; opened int[]; kept int[]; hw int[]:='{}';
        par int[]:='{}'; fk int[]:='{}'; kid int[]:='{}'; sib int[]:='{}'; rx int[]:='{}'; rl int[]:='{}'; nr int:=0;
        ats int[]:='{}'; rs int[]:='{}'; rz int[]:='{}'; ng boolean[]:='{}'; cl boolean[]:='{}'; fo float8[]:='{}';
        ka float8[]:='{}'; kc float8[]:='{}'; own float8[]:='{}'; fa float8[]:='{}'; fh float8[]:='{}'; sa float8[]:='{}'; sh float8[]:='{}';
        na int:=0; gen int:=0; seen int[]:='{}'; lb float8; op float8; bump boolean; newcls int;
        p int; q int; mm text[]; s float8; c float8; need float8; walks float8;
        ko int; kq int; odd boolean; sub float8; sn float8; base float8[]; wa float8[]; repeated boolean:=false;
        spans float8[]:='{}'; ns int:=0; opens float8[]:='{}'; ot int:=0; ob int:=0; sb int:=0; alts boolean:=false;
        le float8:=0; lm int:=-1; again boolean:=false; lazy int[]:='{}';
        lead boolean; glead boolean; blank boolean:=false; ilead boolean; llead boolean; pl boolean; capl boolean[]:='{}';
        av float8[]:='{0,0,0,0,0,1,0,0,0,0}'; ab float8[]:='{0,0,0,0,0,0,0,0,0,0}'; ap float8[]; al float8[]; ai float8[]; ar float8[];
        rn int:=0; ra float8:=0; rc float8:=0; rf int; rt int;
        ac float8[]:='{}'; arcs float8; kl int; reps float8; parted boolean; hws float8[]; bytes float8; bat float8; room float8; nbat float8;
        cells int[]; prs int[]:='{}';
BEGIN
    IF translate(flags,'ismxq','')<>'' THEN RETURN NULL; END IF;
    -- Bounds never below PostgreSQL 18.6's, whose source lines are cited, counted
    -- as the tokens are read.
    -- States: the current group's branch has t states between its ends, z of
    -- them reached from its start by no character, and is empty-able when nul;
    -- b... sums its closed branches, p... is the branch before its last item and
    -- l... that item, of kind 0 an atom, 1 a group, 2 one that captures or holds a
    -- capture or back-reference, 3 an anchor. An atom has none, a join adds one,
    -- and a repetition of an item of T makes: x{m,n} n·T+2n-m-1, x{m,} m·T+m+1, x+
    -- T+2 and x* T+1 (repeat, regcomp.c:1587), a kind 2 x+ 2T+2 and a kind 2 x*
    -- or x{0,n} one more (parseqatom, :1300-1376); a capture adds 2 and a
    -- back-reference its group's states and 2 (:1272); ^ and $ 2 each. The matcher
    -- adds pre, post, init and final, splits init and each state reached by no
    -- character (makesearch, regcomp.c:622), one more when the pattern can match
    -- empty, under m (A²+3)/4 for A anchors, and twice the anchor walks.
    -- Anchor walks: pull swaps a ^ with each $ before it that no character
    -- separates, one new state per predecessor and target (regc_nfa.c:1770-1797);
    -- its clones and push's lose their arcs (:1744, :1915), and push meets no ^
    -- (:1684). So the new states are at most the walks of anchors from a $ to a ^,
    -- the ^ once per state fixempties copies it to (:2076), and makesearch may
    -- split each. w holds, for the branch read so far, the walks open at both ends,
    -- those from a $ open at the end, those to a ^ open at the start and the end,
    -- those to a ^ open at the start, those from a $ to a ^ open at the end, those
    -- from a $ to a ^ (the last three counting the states after the ^), the states
    -- reached from its start by no character, 1 when a path with no character and
    -- no anchor crosses it, and the walks of one anchor open at both ends. Only
    -- such a path joins two anchors in a walk; {m,n} counts as its group written
    -- out with the copies that may be skipped first (repeat, regcomp.c:1587), * or
    -- + as three copies more, and a back-reference as its group without anchors
    -- (removeconstraints, regcomp.c:1282). A loop whose group holds two walks open
    -- at both ends, or one of two anchors, makes a cycle fixconstraintloops clones
    -- past any bound (:2370, :2704).
    -- Subexpressions: with a back-reference, or where REPLACE keeps captures, each
    -- tree node but the root and a capture's lone content gets a matcher of its
    -- own part of the pattern (nfanode, regcomp.c:2352; cdissect, regexec.c:758),
    -- counted as at least a 16,928-byte smalldfa (regexec.c:92). Nodes are a group
    -- that captures or holds a capture or back-reference, and a back-reference,
    -- two more with a quantifier (parseqatom :1312-1369); in its branch the rest
    -- after it, and where items precede it, those since the last such item and the
    -- rest from it (:1240-1262, :1376-1424); and each branch of a group that holds
    -- a capture or back-reference (parse :729-773). No clash of preferences splits
    -- a branch (parseqatom :1167): REGEX asks only whether a match exists, which no
    -- preference changes, so it writes every quantifier greedy; REPLACE takes one kind.
    -- spans holds the nodes' states, opens the states before each rest of the
    -- branches being read, and le and lm the states and items up to the last
    -- such item of the branch, lm -1 before one.
    -- Colors, as regc_color.c makes them: an atom's characters and ranges, with
    -- their cases under i (allcases and range, regc_locale.c:717, :412), touch
    -- each character below U+0800 and the rows above, a row a range of characters
    -- with a color per column, new rows cloning their source (subcoloronechr :623,
    -- subcoloronerange :745, newhicolorrow :421). A block holds the characters
    -- and rows every atom so far treats alike; each block an atom touches that
    -- holds more than one cell opens a subcolor taking the touched ones (newsub
    -- :390, :399), and an emptied one goes but the first, WHITE (okcolors :913,
    -- freecolor :266). A class's members below U+0800 are not read, so a class
    -- may split every block; above, each class doubles the columns
    -- (newhicolorcols :469, subcolorcvec :575): a block of rows is cols colors,
    -- a block of n characters at most min(n,cols); [:ascii:], [:blank:],
    -- [:cntrl:] and [:xdigit:] are ranges (cclasscvec, regc_locale.c:569). The
    -- live colors and the subcolors an atom opens, one per color it touches, are
    -- the peak; each complemented class comes on its own after the rest (bracket,
    -- regcomp.c:1700). Four pseudocolors follow (specialcolors, regc_nfa.c:1555).
    -- lows and rb hold each character's and row's block, bl and br each block's
    -- characters and rows, and hl and hh each row's first and last character.
    -- hp holds the row of each character met alone where no row was, hn those
    -- of them met since the last range, and ho the other rows in order: such a
    -- character copies no array, and a range sorts hn into ho and copies ho
    -- once where it adds rows. A character's atom, once applied, holds whole
    -- blocks, which later atoms only split, and changes no block again; another
    -- that changed nothing changes nothing again while gen, which counts the
    -- changes to the blocks and columns, stays. par, fk, kid and sib hold each
    -- block's parent, first and last child and next sibling, and rx and rl, from
    -- rs to rz for an atom, the blocks it took and the last child each had then.
    -- An atom's k is the colors its set holds once every atom is applied: those
    -- of the blocks it took and of the blocks split off them since and, with a
    -- class, every color of the other blocks of characters and, of the other
    -- blocks of rows, those of the columns its classes put in the set; fo holds
    -- the share of columns left out, and a complement takes what is left out.
    -- Arcs: a piece has A arcs after fixempties, E of them whose ends reach its
    -- end by no character, Z states its start so reaches (its end too when it
    -- can match empty) and nul; an atom of k colors is (k,k,0,f). P then Q is
    -- (A_P+A_Q+E_P·Z_Q, E_Q, Z_P, nul_P and nul_Q), E_P added where Q can match
    -- empty and Z_Q where P can; branches sum. x? adds a state to Z unless x can
    -- match empty, x* is (A+E(Z+1),E,Z+1,t) and x+ (A+E(Z+1),E,Z,nul); x{0,n} is
    -- x{1,n}?, x{1,n} x{1,n-1}? x and x{m,n} x{m-1,n-1} x (repeat, regcomp.c:1587),
    -- so x{1,c} is (cA+E·Z·c(c-1)/2,cE,cZ,t) where x can match empty and
    -- (cA+(c-1)E·Z,E,cZ+c-1,f) where not, and the copies after it join it as
    -- P then Q; a back-reference is its group (:1277). k is 1 for a character
    -- below U+0800, and cols for one above (an arc per color of its row,
    -- subcoloronerow, regc_color.c:894); under i, cases that map to
    -- each other share their colors and count once, cols if either is above,
    -- until an atom parts their blocks, as ſ's cases ſ and S part S from s, and
    -- the color's arcs gain the subcolor's (okcolors, regc_color.c:962-971);
    -- other cases count each, as each may share another's color; an
    -- anchor, whose compile peaks at about 1.6 times an arc's, is 2, and 4
    -- under m, its newline arc beside it, and can match empty: a newline arc
    -- meeting that arc moves past it (combine, regc_nfa.c:1987), and a
    -- back-reference's copy makes it an empty arc (removeconstraints,
    -- regcomp.c:1282); a bracket, range, class, complement or . is its k from
    -- the color pass. F counts the arcs out of the states its start reaches by no
    -- character, which makesearch copies, and X the arcs before fixempties among
    -- them whose ends reach its end so: P then Q adds X_P·Z_Q, and F_Q where P can
    -- match empty, and X is X_P where Q can match empty and X_Q where P can; x*
    -- and x+ add X(Z+1). The parse's states and arcs count each one made, freed or
    -- not: a branch's two ends and their empty arcs, one more for an empty branch,
    -- a join's state, and every copy repeat makes. So av, ab, ap, al and ai, as wv
    -- and its kin, hold A and E each as arcs and as times cols, then Z, nul, F, X,
    -- and the parse's states and arcs; ac holds each capture's.
    -- The pattern's ends add 6 arcs, pre to init and final to post each one
    -- RAINBOW and two BOS or EOS (newnfa, regc_nfa.c:88-93; rainbow,
    -- regc_color.c:1041), and fixempties copies pre's three into each state
    -- the start reaches by no character (regc_nfa.c:2220-2242).
    IF quoted THEN
        -- A literal of L characters has L+3 states, and its colors are those its
        -- characters leave live.
        s:=length(pattern)+3; need:=112*s+4*(2*s+1)*ceil(s/32);
        IF need<=4194304 THEN
            WITH cased AS (SELECT v,lo,up,lo<>up AND NOT (v IN (lo,up) AND upper(lo COLLATE "pg_c_utf8")=up
                                  AND lower(up COLLATE "pg_c_utf8")=lo) apart
                             FROM (SELECT v,CASE WHEN icase THEN lower(v COLLATE "pg_c_utf8") ELSE v END lo,
                                          CASE WHEN icase THEN upper(v COLLATE "pg_c_utf8") ELSE v END up
                                     FROM (SELECT DISTINCT v FROM regexp_split_to_table(pattern,'') v) d) a),
                 colored AS (SELECT DISTINCT CASE WHEN apart THEN v ELSE lo END id,lo,up,apart FROM cased)
            SELECT 5+(SELECT coalesce(sum(CASE WHEN apart THEN 2 ELSE 0 END
                                          +CASE WHEN ascii(lo)<2048 OR ascii(up)<2048 THEN 1 ELSE 0 END),0) FROM colored)
                    +(SELECT count(DISTINCT y) FROM colored,LATERAL (VALUES (lo),(up)) u(y) WHERE ascii(y)>=2048) INTO c;
            need:=need+48*s*c;
        END IF;
    ELSE
        IF flags LIKE '%x%' THEN
            -- From a [ that begins no class the rest stays, or a space less could make it one.
            pattern:=regexp_replace(pattern,'(\[(?:' || class || '|(?!' || class ||
                ').*))|(\\)[\t\n\r ]*([^\t\n\r ]?)|[\t\n\r ]','\1\2\3','g');
        END IF;
        SELECT m[1] INTO token FROM regexp_matches(pattern,'\\(?:[1-9][0-9]+|.)','g') m
            WHERE m[1] LIKE '___%' OR strpos('nrt\|.?*+(){}-[]^$sSdDwW123456789',right(m[1],1))=0 LIMIT 1;
        IF token LIKE '___%' THEN
            RAISE EXCEPTION 'expected a back-reference \1 to \9, found `%`; write a digit that follows one as a class, such as \1[0]',
                left(token,20) USING ERRCODE='0A000';
        ELSIF token IS NOT NULL THEN
            RAISE EXCEPTION 'expected an XPath escape PostgreSQL has, found `%`; write a category as a POSIX class such as [[:alpha:]], [[:upper:]], [[:lower:]], [[:digit:]], [[:punct:]] or [[:space:]], and a word''s edge as (^|\W) or (\W|$)',
                token USING ERRCODE='0A000';
        END IF;
        tokens:=ARRAY(SELECT m[1] FROM
            regexp_matches(pattern,'\\.|\[' || class || '|\(\?.?|(?:[*+?]|\{[0-9]+(?:,[0-9]*)?\})\??|.','g') m);
        -- For each token, the position of the first equal to it.
        firsts:=ARRAY(SELECT min(n) OVER (PARTITION BY v) FROM unnest(tokens) WITH ORDINALITY u(v,n) ORDER BY n);
        lows:=array_fill(0,ARRAY[2048],ARRAY[0]);
        IF flags LIKE '%m%' THEN
            -- The newline's own color (regcomp.c:458).
            lows[10]:=1; bl:='[0:1]={2047,1}'; br:='[0:1]={1,0}'; nblk:=1; par[1]:=0; fk[0]:=1; kid[0]:=1; live:=2; peak:=2;
        END IF;
    END IF;
    tn:=cardinality(tokens);
    -- The color pass: each atom's colors, kept for the arc pass in ka and kc.
    FOR pos IN 1..cardinality(tokens) LOOP
        -- The colors only grow, and the states are 5 at least.
        IF 240*greatest(peak,live+4)>4194304 THEN tn:=pos-1; EXIT; END IF;
        token:=tokens[pos]; fi:=firsts[pos]; ch:=NULL; cv:=NULL; pcl:='{}'; ncl:='{}'; neg:=false;
        IF length(token)=1 AND strpos('[]{}*+?|()^$.\',token)=0 THEN ch:=token;
        ELSIF token IN ('(','(?:') THEN dp:=dp+1;
        ELSIF token=')' AND dp>0 THEN dp:=dp-1;
        ELSIF token IN ('[',']','{','}','|','^','$') OR token LIKE '(?_' OR left(token,1) IN ('*','+','?','{')
            OR token ~ '^\\[1-9]' THEN NULL;
        ELSIF token ~ '^\\[dswDSW]' THEN
            name:=CASE lower(right(token,1)) WHEN 'd' THEN 'digit' WHEN 's' THEN 'space' ELSE 'word' END;
            cv:='{}'; IF token ~ '[DSW]' THEN ncl:=ARRAY[name]; ELSE pcl:=ARRAY[name]; END IF;
        ELSIF token LIKE '[_%' THEN
            neg:=token LIKE '[^%';
            IF seen[fi] IS DISTINCT FROM gen THEN
                cv:='{}';
                FOR mm IN SELECT r FROM regexp_matches(substr(token,CASE WHEN neg THEN 3 ELSE 2 END,
                        length(token)-CASE WHEN neg THEN 3 ELSE 2 END),
                        '\[:([a-z]*):\]|\\([dswDSW])|(\\.|[^\\])(?:-(\\.|[^\\]))?','g') r LOOP
                    IF mm[1] IS NOT NULL OR mm[2] IS NOT NULL THEN
                        name:=coalesce(mm[1],CASE lower(mm[2]) WHEN 'd' THEN 'digit' WHEN 's' THEN 'space' ELSE 'word' END);
                        IF icase AND name IN ('upper','lower') THEN name:='alpha'; END IF;
                        CASE name
                        WHEN 'ascii' THEN cv:=cv||'{0,127}'::int[];
                        WHEN 'blank' THEN cv:=cv||'{9,9,32,32}'::int[];
                        WHEN 'cntrl' THEN cv:=cv||'{0,31,127,159}'::int[];
                        WHEN 'xdigit' THEN cv:=cv||'{48,57,97,102,65,70}'::int[];
                        ELSE
                            -- A complemented class comes after the rest (bracket, regcomp.c:1700).
                            IF mm[2] ~ '[DSW]' THEN IF name<>ALL(ncl) THEN ncl:=ncl||name; END IF;
                            ELSIF name<>ALL(pcl) THEN pcl:=pcl||name;
                            END IF;
                        END CASE;
                        CONTINUE;
                    END IF;
                    p:=ascii(CASE mm[3] WHEN '\n' THEN E'\n' WHEN '\r' THEN E'\r' WHEN '\t' THEN E'\t' ELSE right(mm[3],1) END);
                    q:=coalesce(ascii(CASE mm[4] WHEN '\n' THEN E'\n' WHEN '\r' THEN E'\r' WHEN '\t' THEN E'\t' ELSE right(mm[4],1) END),p);
                    IF p>q THEN CONTINUE; END IF;
                    IF p=q THEN
                        FOREACH ch IN ARRAY CASE WHEN icase THEN ARRAY[lower(chr(p) COLLATE "pg_c_utf8"),upper(chr(p) COLLATE "pg_c_utf8")] ELSE ARRAY[chr(p)] END LOOP
                            k:=ascii(ch); cv:=cv||k||k;
                        END LOOP;
                        ch:=NULL;
                        CONTINUE;
                    END IF;
                    IF icase THEN
                        -- Its case counterparts outside it, as characters (range, regc_locale.c:412).
                        SELECT coalesce(array_agg(y ORDER BY y),'{}') INTO img
                            FROM (SELECT DISTINCT y FROM sparql.cases,LATERAL (VALUES (lower),(upper)) i(y)
                                   WHERE point BETWEEN p AND q AND y NOT BETWEEN p AND q) d;
                        FOREACH k IN ARRAY img LOOP cv:=cv||k||k; END LOOP;
                    END IF;
                    cv:=cv||p||q;
                END LOOP;
            END IF;
        ELSIF token='.' THEN
            IF flags LIKE '%s%' THEN ka[fi]:=1; kc[fi]:=0; ELSE cv:='{10,10}'; neg:=true; END IF;
        ELSIF token LIKE '\\_' THEN
            ch:=CASE right(token,1) WHEN 'n' THEN E'\n' WHEN 'r' THEN E'\r' WHEN 't' THEN E'\t' ELSE right(token,1) END;
        ELSE ch:=token;
        END IF;
        IF ch IS NOT NULL AND seen[fi] IS NULL THEN
            IF icase THEN
                lc:=lower(ch COLLATE "pg_c_utf8"); uc:=upper(ch COLLATE "pg_c_utf8");
                parted:=lc<>uc AND NOT (ch IN (lc,uc) AND upper(lc COLLATE "pg_c_utf8")=uc AND lower(uc COLLATE "pg_c_utf8")=lc);
            ELSE lc:=ch; uc:=ch; parted:=false;
            END IF;
            IF parted THEN
                kl:=CASE WHEN ascii(lc)<2048 THEN 1 ELSE 0 END+CASE WHEN ascii(uc)<2048 THEN 1 ELSE 0 END;
                ka[fi]:=kl; kc[fi]:=2-kl;
            ELSIF ascii(lc)<2048 AND ascii(uc)<2048 THEN ka[fi]:=1; kc[fi]:=0;
            ELSE ka[fi]:=0; kc[fi]:=1;
            END IF;
            -- Its cases (allcases, regc_locale.c:717).
            cv:=CASE WHEN lc=uc THEN ARRAY[ascii(lc),ascii(lc)] ELSE ARRAY[ascii(lc),ascii(lc),ascii(uc),ascii(uc)] END;
            cells:='{}';
        END IF;
        IF cv IS NOT NULL AND (seen[fi] IS NULL OR ch IS NULL AND seen[fi]<>gen) THEN
            rec:=ch IS NULL AND rs[fi] IS NULL;
            IF rec THEN
                ats:=ats||fi; rs[fi]:=nr+1; ng[fi]:=neg; cl[fi]:=pcl||ncl<>'{}';
                fo[fi]:=CASE WHEN pcl&&ncl THEN 0 ELSE 0.5^(cardinality(pcl)+cardinality(ncl)) END;
            END IF;
            bump:=false;
            -- The atom's ranges, low part then rows, as subcolorcvec takes them, and
            -- its classes; then each complemented class on its own.
            FOR app IN 0..cardinality(ncl) LOOP
                IF app>0 THEN cv:='{}'; pcl:=ARRAY[ncl[app]]; END IF;
                na:=na+1; lb:=live; op:=0; oh:=0; newcls:=0; dirty:='{}'; opened:='{}'; kept:='{}';
                FOREACH name IN ARRAY pcl LOOP
                    IF name<>ALL(cn) THEN cn:=cn||name; newcls:=newcls+1; END IF;
                END LOOP;
                IF pcl<>'{}' THEN
                    -- Each color in a block of rows may open one (subcolorhi, regc_color.c:592).
                    hb:=ARRAY(SELECT DISTINCT r FROM unnest(rb) r); oh:=cols*cardinality(hb);
                    FOREACH xb IN ARRAY hb LOOP hw[xb]:=na; END LOOP;
                END IF;
                FOR i IN 1..cardinality(cv)/2 LOOP
                    p:=cv[2*i-1]; q:=cv[2*i];
                    els:=CASE WHEN p>=2048 THEN '{}' WHEN p=q THEN ARRAY[p] ELSE ARRAY(SELECT generate_series(p,least(q,2047))) END;
                    IF p=q AND hp[q] IS NOT NULL THEN els:=els||2048+hp[q];
                    ELSIF q>=2048 THEN
                        -- The rows it meets, ho[jm:jn-1], hn's sorted in first for a
                        -- range; split where it ends inside one and new where it meets
                        -- none, each new one a clone of its source.
                        p:=greatest(p,2048);
                        IF p<q AND hn<>'{}' THEN ho:=ARRAY(SELECT r FROM unnest(ho||hn) r ORDER BY hl[r]); hn:='{}'; END IF;
                        jn:=1; jm:=cardinality(ho)+1;
                        WHILE jn<jm LOOP IF hh[ho[(jn+jm)/2]]<p THEN jn:=(jn+jm)/2+1; ELSE jm:=(jn+jm)/2; END IF; END LOOP;
                        jm:=jn;
                        WHILE jn<=cardinality(ho) AND hl[ho[jn]]<=q LOOP jn:=jn+1; END LOOP;
                        ga:='{}'; gb:='{}'; gs:='{}'; gc:='{}'; gt:='{}';
                        FOR i2 IN jm..jn-1 LOOP
                            hr:=ho[i2];
                            IF p<hl[hr] THEN ga:=ga||p; gb:=gb||hl[hr]-1; gs:=gs||0; gc:=gc||1; gt:=gt||1; p:=hl[hr]; END IF;
                            IF p=hl[hr] AND q>=hh[hr] THEN
                                ga:=ga||p; gb:=gb||hh[hr]; gs:=gs||hr; gc:=gc||0; gt:=gt||1;
                            ELSE
                                IF p>hl[hr] THEN ga:=ga||hl[hr]; gb:=gb||p-1; gs:=gs||hr; gc:=gc||0; gt:=gt||0; END IF;
                                ga:=ga||p; gb:=gb||least(q,hh[hr]); gs:=gs||hr; gc:=gc||1; gt:=gt||1;
                                IF q<hh[hr] THEN
                                    ga:=ga||q+1; gb:=gb||hh[hr]; gs:=gs||hr; gc:=gc||CASE WHEN p>hl[hr] THEN 1 ELSE 0 END; gt:=gt||0;
                                END IF;
                            END IF;
                            p:=hh[hr]+1;
                        END LOOP;
                        IF p<=q THEN ga:=ga||p; gb:=gb||q; gs:=gs||0; gc:=gc||1; gt:=gt||1; END IF;
                        xi:='{}';
                        FOR i2 IN 1..cardinality(ga) LOOP
                            IF gc[i2]=1 THEN
                                xb:=rb[gs[i2]];
                                -- A kept one-cell color that a copied row makes two cells opens a subcolor
                                -- (newhicolorrow, regc_color.c:829, :838, :458; subcolorhi :896, :367; newsub :400-405).
                                IF gt[i2]=1 AND subs[xb]=xb AND xb=ANY(kept) THEN subs[xb]:=NULL; END IF;
                                IF mk[xb] IS DISTINCT FROM na THEN
                                    mk[xb]:=na; dirty:=dirty||xb; cb[xb]:=least(bl[xb]+br[xb]*cols,cols);
                                END IF;
                                nrow:=nrow+1; rb[nrow]:=xb; br[xb]:=br[xb]+1; gs[i2]:=nrow; bump:=true;
                            END IF;
                            IF gt[i2]=1 THEN els:=els||2048+gs[i2]; END IF;
                            hl[gs[i2]]:=ga[i2]; hh[gs[i2]]:=gb[i2]; xi:=xi||gs[i2];
                        END LOOP;
                        IF jn=jm AND ga[1]=q THEN hn:=hn||xi[1]; hp[q]:=xi[1];
                        ELSIF cardinality(xi)>jn-jm THEN ho:=ho[1:jm-1]||xi||ho[jn:];
                        END IF;
                    END IF;
                    FOREACH k IN ARRAY els LOOP
                        xb:=CASE WHEN k<2048 THEN lows[k] ELSE rb[k-2048] END; yb:=subs[xb];
                        IF yb IS NULL THEN
                            -- A block of one cell is a color no subcolor splits (newsub, regc_color.c:390).
                            IF bl[xb]+br[xb]*cols<=1 THEN subs[xb]:=xb; kept:=kept||xb; CONTINUE; END IF;
                            IF mk[xb] IS DISTINCT FROM na THEN
                                mk[xb]:=na; dirty:=dirty||xb; cb[xb]:=least(bl[xb]+br[xb]*cols,cols);
                            END IF;
                            bnd[xb]:=least(bl[xb]+br[xb]*cols,cols);
                            nblk:=nblk+1; yb:=nblk; subs[xb]:=yb; subs[yb]:=yb; opened:=opened||xb;
                            bl[yb]:=0; br[yb]:=0; mk[yb]:=na; dirty:=dirty||yb; cb[yb]:=0;
                            par[yb]:=xb; IF kid[xb] IS NULL THEN fk[xb]:=yb; ELSE sib[kid[xb]]:=yb; END IF; kid[xb]:=yb;
                        END IF;
                        IF yb<>xb THEN
                            IF k<2048 THEN bl[xb]:=bl[xb]-1; bl[yb]:=bl[yb]+1; lows[k]:=yb;
                            ELSE br[xb]:=br[xb]-1; br[yb]:=br[yb]+1; rb[k-2048]:=yb;
                            END IF;
                        END IF;
                    END LOOP;
                    IF ch IS NOT NULL THEN cells:=cells||els; END IF;
                END LOOP;
                IF pcl<>'{}' THEN
                    -- A color of a block of n characters may open a subcolor where it
                    -- has two: min(n,2·cols) at most, colors and subcolors together.
                    SELECT op+coalesce(sum(least(bl[b],2*cols)-least(bl[b],cols)),0) INTO op
                        FROM generate_series(0,nblk) b WHERE br[b]=0 AND bl[b]>cols AND subs[b] IS DISTINCT FROM b;
                END IF;
                FOREACH k IN ARRAY dirty LOOP
                    live:=live-cb[k]+least(bl[k]+br[k]*cols,cols);
                END LOOP;
                FOREACH k IN ARRAY opened LOOP
                    IF hw[k] IS DISTINCT FROM na THEN op:=op+least(bl[subs[k]]+br[subs[k]]*cols,bnd[k]); END IF;
                    IF bl[k]+br[k]>0 THEN bump:=true; END IF;
                    IF rec AND app=0 THEN nr:=nr+1; rx[nr]:=subs[k]; rl[nr]:=0; END IF;
                    subs[subs[k]]:=NULL; subs[k]:=NULL;
                END LOOP;
                FOREACH k IN ARRAY kept LOOP
                    IF rec AND app=0 THEN nr:=nr+1; rx[nr]:=k; rl[nr]:=coalesce(kid[k],0); END IF;
                    subs[k]:=NULL;
                END LOOP;
                peak:=greatest(peak,lb+op+oh);
                IF newcls>0 THEN
                    -- Each class doubles the columns (newhicolorcols, regc_color.c:469).
                    bump:=true; cols:=cols*2^newcls;
                    SELECT sum(least(bl[b]+br[b]*cols,cols)) INTO live FROM generate_series(0,nblk) b;
                END IF;
            END LOOP;
            IF rec THEN rz[fi]:=nr; END IF;
            IF ch IS NOT NULL AND lc<>uc AND NOT parted THEN prs:=prs||fi||cells; END IF;
            IF bump THEN gen:=gen+1; END IF;
            IF NOT bump OR ch IS NOT NULL THEN seen[fi]:=gen; END IF;
        END IF;
    END LOOP;
    -- prs holds each character whose cases count once, then its cases' cells: a
    -- character or 2048 plus a row. One whose cases ended in two blocks counts each.
    FOR i IN 1..cardinality(prs)/3 LOOP
        IF (CASE WHEN prs[3*i-1]<2048 THEN lows[prs[3*i-1]] ELSE rb[prs[3*i-1]-2048] END
            <>CASE WHEN prs[3*i]<2048 THEN lows[prs[3*i]] ELSE rb[prs[3*i]-2048] END) THEN
            kl:=CASE WHEN prs[3*i-1]<2048 THEN 1 ELSE 0 END+CASE WHEN prs[3*i]<2048 THEN 1 ELSE 0 END;
            ka[prs[3*i-2]]:=kl; kc[prs[3*i-2]]:=2-kl;
        END IF;
    END LOOP;
    -- Each recorded atom's colors, from each block's and those of the blocks
    -- split off it since each record.
    IF ats<>'{}' THEN
        FOR b IN REVERSE nblk..0 LOOP
            own[b]:=least(bl[b]+br[b]*cols,cols);
            IF br[b]>0 THEN hc:=hc+own[b]; ELSE lw:=lw+own[b]; END IF;
            fa[b]:=coalesce(fa[b],0)+own[b]; fh[b]:=coalesce(fh[b],0)+CASE WHEN br[b]>0 THEN own[b] ELSE 0 END;
            sa[b]:=fa[b]+coalesce(sa[sib[b]],0); sh[b]:=fh[b]+coalesce(sh[sib[b]],0);
            IF b>0 THEN fa[par[b]]:=coalesce(fa[par[b]],0)+fa[b]; fh[par[b]]:=coalesce(fh[par[b]],0)+fh[b]; END IF;
        END LOOP;
        FOREACH fi IN ARRAY ats LOOP
            ku:=0; ph:=0;
            FOR i IN rs[fi]..rz[fi] LOOP
                xb:=rx[i]; yb:=CASE WHEN rl[i]=0 THEN fk[xb] ELSE sib[rl[i]] END;
                ku:=ku+own[xb]+coalesce(sa[yb],0);
                ph:=ph+CASE WHEN br[xb]>0 THEN own[xb] ELSE 0 END+coalesce(sh[yb],0);
            END LOOP;
            ka[fi]:=CASE WHEN ng[fi] THEN lw-ku+ph+(hc-ph)*fo[fi]
                ELSE least(live,ku+CASE WHEN cl[fi] THEN lw-ku+ph ELSE 0 END+(hc-ph)*(1-fo[fi])) END;
            kc[fi]:=0;
        END LOOP;
    END IF;
    FOR pos IN 1..tn LOOP
        token:=tokens[pos]; it:=NULL; ilead:=false;
        IF length(token)=1 AND strpos('[]{}*+?|()^$.\',token)=0 THEN
            -- A character that another follows is no quantifier's operand: such a
            -- run joins at once, as P then Q joins each, before the character after it.
            IF pos<tn AND length(tokens[pos+1])=1 AND strpos('[]{}*+?|()^$.\',tokens[pos+1])=0 THEN
                rt:=firsts[pos]; IF rn=0 THEN rf:=rt; END IF;
                rn:=rn+1; ra:=ra+ka[rt]; rc:=rc+kc[rt]; CONTINUE;
            END IF;
            IF rn>0 THEN
                av:=ARRAY[least(1e100,av[1]+ra),least(1e100,av[2]+rc),ka[rt],kc[rt],av[5],0,
                    least(1e100,av[7]+av[6]*(ka[rf]+kc[rf]*cols)),CASE WHEN rn=1 THEN av[6]*(ka[rf]+kc[rf]*cols) ELSE 0 END,
                    least(1e100,av[9]+rn-CASE WHEN items>0 THEN 0 ELSE 1 END),least(1e100,av[10]+ra+rc*cols)];
                IF items>0 THEN t:=t+rn; IF nul THEN z:=z+1; END IF; ELSE t:=t+rn-1; END IF;
                nul:=false; wv:=ARRAY[0,0,0,wv[4],0,wv[6],wv[7],0,0]; lead:=coalesce(lead,false);
                items:=items+rn; rn:=0; ra:=0; rc:=0;
            END IF;
            it:=-1;
        ELSE
        IF token='|' OR token=')' AND sd>0 THEN
            IF lm>=0 AND items>lm THEN ot:=ot+1; opens[ot]:=le; END IF;
            FOR i IN ob+1..ot LOOP spans[ns+i-ob]:=t-opens[i]+2; END LOOP; ns:=ns+ot-ob; ot:=ob;
            IF token='|' OR alts THEN ns:=ns+1; spans[ns]:=t+2; END IF;
        END IF;
        CASE
        WHEN token='[' THEN
            RAISE EXCEPTION 'expected a class of characters, ranges, escapes and POSIX classes such as [:alpha:], found `%`; write a bracket in it as \[ or \]',
                left(array_to_string(tokens[pos:pos+19],''),20) USING ERRCODE='0A000';
        WHEN token IN (']','{','}') THEN
            RAISE EXCEPTION 'expected no unescaped `%` here, found `%`; write it as %',
                token,left(array_to_string(tokens[pos:pos+19],''),20),
                CASE token WHEN '{' THEN '\{, or a count such as {0,3}' ELSE '\' || token END USING ERRCODE='0A000';
        WHEN token LIKE '(?_' AND token<>'(?:' THEN
            RAISE EXCEPTION 'expected a group ( or (?:, found `%`; write a flag in the flags argument and a group that captures nothing as (?:',
                token USING ERRCODE='0A000';
        WHEN left(token,1) IN ('*','+','?','{') THEN
            IF pos=1 THEN
                RAISE EXCEPTION 'expected a pattern that starts with no quantifier, found `%`; write an asterisk as \*',
                    left(token,20) USING ERRCODE='0A000';
            ELSIF left(tokens[pos-1],1) IN ('*','+','?','{') THEN
                RAISE EXCEPTION 'expected one quantifier on an item, found `%`: quantifier operand invalid; group a repeated item to repeat it again, such as (?:a{3}){8}',
                    left(array_to_string(tokens[pos-1:pos+18],''),20) USING ERRCODE='0A000';
            ELSIF tokens[pos-1] IN ('^','$','(','(?:','|') THEN
                RAISE EXCEPTION 'expected an item before the quantifier, found `%`: quantifier operand invalid; escape a literal character, such as \* or \^, or quantify a group, such as (?:^|a)*',
                    left(array_to_string(tokens[pos-1:pos+18],''),20) USING ERRCODE='0A000';
            ELSIF token ~ '[1-9][0-9]{3}|[3-9][0-9]{2}|2(?:[6-9][0-9]|5[6-9])' THEN
                RAISE EXCEPTION 'expected a repetition of at most 255, found `%`; write a longer one as several, such as a{255}a{45}',
                    left(token,20) USING ERRCODE='0A000';
            ELSIF token LIKE '{%' AND token NOT LIKE '%,%' THEN NULL;
            ELSIF token LIKE '_%?' THEN reluctant:=token; lazy:=lazy||pos;
            ELSE greedy:=token;
            END IF;
            IF lkind IS NOT NULL THEN
                IF lkind=0 THEN lt:=0; lz:=0; lnul:=false; wl:=zero; END IF;
                IF left(token,1)='{' THEN
                    token:=substr(token,2,strpos(token,'}')-2);
                    rmin:=split_part(token,',',1)::int;
                    rmax:=CASE WHEN token NOT LIKE '%,%' THEN rmin WHEN token LIKE '%,' THEN -1 ELSE split_part(token,',',2)::int END;
                ELSE
                    rmin:=CASE left(token,1) WHEN '+' THEN 1 ELSE 0 END; rmax:=CASE left(token,1) WHEN '?' THEN 1 ELSE -1 END;
                END IF;
                it:=least(1e100,CASE WHEN rmax=0 THEN 0 WHEN rmax>0 THEN rmax*lt+2*rmax-rmin-1 WHEN rmin=0 THEN lt+1
                    WHEN rmin>1 THEN rmin*lt+rmin+1 WHEN lkind=2 THEN 2*lt+2 ELSE lt+2 END
                    +CASE WHEN lkind=2 AND rmin=0 AND rmax<>0 THEN 1 ELSE 0 END);
                iz:=least(1e100,CASE WHEN rmax=0 THEN 0 WHEN rmax=1 THEN lz+1-rmin WHEN rmax<0 AND rmin=0 THEN lz+1
                    WHEN rmax<0 AND rmin=1 THEN CASE WHEN lkind=2 THEN lt+lz+2 ELSE lz+1 END
                    WHEN rmin<=1 OR lnul THEN it ELSE lz END
                    +CASE WHEN lkind=2 AND rmin=0 AND rmax<>0 THEN 1 ELSE 0 END);
                IF rmax=0 THEN ai:=ARRAY[0,0,0,0,0,1,0,0,al[9],al[10]+1];
                ELSE
                    IF rmax<0 THEN
                        ar:=ARRAY[least(1e100,al[1]+al[3]*(al[5]+1)),least(1e100,al[2]+al[4]*(al[5]+1)),al[3],al[4],
                            least(1e100,al[5]+CASE WHEN rmin=0 THEN 1 ELSE 0 END),CASE WHEN rmin=0 THEN 1 ELSE al[6] END,
                            least(1e100,al[7]+al[8]*(al[5]+1)),al[8]];
                        IF lkind=2 AND rmin=1 THEN
                            -- A capture's x+ is x* then x (parseqatom, regcomp.c:1325-1346).
                            ar:=ARRAY[least(1e100,ar[1]+al[1]+al[3]*al[5]),least(1e100,ar[2]+al[2]+al[4]*al[5]),
                                least(1e100,al[3]+al[6]*al[3]),least(1e100,al[4]+al[6]*al[4]),least(1e100,2*al[5]+1),al[6],
                                least(1e100,ar[7]+ar[8]*al[5]+al[7]),least(1e100,al[6]*ar[8]+al[8])];
                        END IF;
                    ELSE
                        reps:=greatest(1,rmax-greatest(rmin,1)+1);
                        IF al[6]=1 THEN
                            ar:=ARRAY[least(1e100,reps*al[1]+al[3]*al[5]*reps*(reps-1)/2),
                                least(1e100,reps*al[2]+al[4]*al[5]*reps*(reps-1)/2),
                                least(1e100,reps*al[3]),least(1e100,reps*al[4]),least(1e100,reps*al[5]),1,
                                least(1e100,reps*al[7]+al[8]*al[5]*reps*(reps-1)/2),least(1e100,reps*al[8])];
                        ELSE
                            ar:=ARRAY[least(1e100,reps*al[1]+(reps-1)*al[3]*al[5]),
                                least(1e100,reps*al[2]+(reps-1)*al[4]*al[5]),al[3],al[4],
                                least(1e100,reps*al[5]+reps-1),0,least(1e100,reps*al[7]+(reps-1)*al[8]*al[5]),al[8]];
                        END IF;
                        IF rmin=0 THEN ar[5]:=least(1e100,ar[5]+1-ar[6]); ar[6]:=1; END IF;
                    END IF;
                    reps:=rmin-1;
                    IF reps>0 AND al[6]=1 THEN
                        ar:=ARRAY[least(1e100,ar[1]+reps*al[1]+reps*ar[3]*al[5]+al[3]*al[5]*reps*(reps-1)/2),
                            least(1e100,ar[2]+reps*al[2]+reps*ar[4]*al[5]+al[4]*al[5]*reps*(reps-1)/2),
                            least(1e100,ar[3]+reps*al[3]),least(1e100,ar[4]+reps*al[4]),
                            least(1e100,ar[5]+reps*ar[6]*al[5]),ar[6],
                            least(1e100,ar[7]+reps*al[7]+reps*ar[8]*al[5]+al[8]*al[5]*reps*(reps-1)/2),least(1e100,ar[8]+reps*al[8])];
                    ELSIF reps>0 THEN
                        ar:=ARRAY[least(1e100,ar[1]+reps*al[1]+ar[3]*al[5]+(reps-1)*al[3]*al[5]),
                            least(1e100,ar[2]+reps*al[2]+ar[4]*al[5]+(reps-1)*al[4]*al[5]),al[3],al[4],
                            least(1e100,ar[5]+ar[6]*al[5]),0,least(1e100,ar[7]+ar[8]*al[5]),0];
                    END IF;
                    -- The states and arcs repeat makes (regcomp.c:1587-1666), with a capture's
                    -- or back-reference's own copy (:1339, :1359).
                    ai:=ar||ARRAY[least(1e100,CASE WHEN rmax>0 THEN rmax*al[9]+rmax-1 WHEN rmin=0 THEN al[9]+1
                            ELSE rmin*al[9]+rmin+1 END+CASE WHEN lkind=2 THEN al[9] ELSE 0 END),
                        least(1e100,CASE WHEN rmax>0 THEN rmax*al[10]+rmax-greatest(rmin,1)+CASE WHEN rmin=0 THEN 1 ELSE 0 END
                            WHEN rmin=0 THEN al[10]+2 ELSE rmin*al[10]+3 END+CASE WHEN lkind=2 THEN al[10] ELSE 0 END)];
                END IF;
                inul:=lnul OR rmin=0; kind:=lkind; ilead:=CASE WHEN rmax<0 THEN true WHEN rmax>0 THEN llead END;
                IF kind=2 THEN spans[ns+1]:=it+2; spans[ns+2]:=it+2; ns:=ns+2; again:=true; END IF;
                IF wl[1:6]=zero[1:6] AND wl[9]=0 THEN
                    wi:=zero; wi[7]:=least(1e100,(rmin+CASE WHEN rmax<0 THEN 3 ELSE rmax-rmin END)*(wl[7]+1)+2);
                    wi[8]:=CASE WHEN rmin=0 THEN 1 ELSE wl[8] END;
                ELSE
                    IF rmax<0 AND (wl[1]>=2 OR wl[1]=1 AND wl[9]=0) THEN
                        RAISE EXCEPTION 'expected no ^ or $ inside a repeated group, found `%`; move the anchor out of the repetition, such as ^(?:a|b)+ for (?:^a|b)+',
                            left(array_to_string(tokens[lpos:pos-1],''),20) USING ERRCODE='0A000';
                    END IF;
                    repeated:=true;
                    -- The copies that may be skipped, crossed with no character, then the
                    -- others, joined by squaring: joining is associative.
                    wi:=zero; wi[8]:=1; kq:=rmin; ko:=CASE WHEN rmax<0 THEN 3 ELSE rmax-rmin END;
                    base:=wl; base[7]:=wl[7]+1-wl[8]; base[8]:=1;
                    LOOP
                        IF ko=0 THEN EXIT WHEN kq=0; ko:=kq; kq:=0; base:=wl; END IF;
                        odd:=ko%2=1;
                        IF odd THEN wa:=wi; ko:=ko-1; ELSE wa:=base; ko:=ko/2; END IF;
                        wa:=ARRAY[least(1e100,wa[1]*base[8]+wa[8]*base[1]+wa[1]*base[1]),least(1e100,wa[2]*base[8]+base[2]+wa[2]*base[1]),
                            least(1e100,wa[3]*base[8]+wa[8]*base[3]+wa[1]*base[3]),least(1e100,wa[4]+wa[3]*base[7]+wa[8]*base[4]+wa[1]*base[4]),
                            least(1e100,wa[5]*base[8]+base[5]+wa[2]*base[3]),least(1e100,wa[6]+wa[5]*base[7]+base[6]+wa[2]*base[4]),
                            least(1e100,wa[7]+wa[8]*base[7]),wa[8]*base[8],least(1e100,wa[9]*base[8]+wa[8]*base[9])];
                        IF odd THEN wi:=wa; ELSE base:=wa; END IF;
                    END LOOP;
                    wi[7]:=wi[7]+2; wi[4]:=wi[4]+2*wi[3]; wi[6]:=wi[6]+2*wi[5];
                END IF;
                t:=pt; z:=pz; nul:=pnul; wv:=wp; av:=ap; lead:=pl; items:=items-1;
            END IF;
        WHEN token='|' THEN
            greedy:=token; alts:=true; le:=0; lm:=-1;
            -- A branch that starts with a loop leaves the loop's entry, and an empty one the group's
            -- end, reached by no character (fixempties, regc_nfa.c:2092-2125; parsebranch, regcomp.c:822-828).
            -- lead is NULL while the branch holds no item but x{0}.
            IF lead THEN av[5]:=least(1e100,av[5]+1); END IF;
            blank:=blank OR lead IS NULL; glead:=coalesce(glead OR lead,glead,lead); lead:=NULL;
            bt:=bt+t; bz:=bz+z; bnul:=bnul OR nul; t:=0; z:=0; nul:=true; lkind:=NULL;
            wb:=ARRAY[wb[1]+wv[1],wb[2]+wv[2],wb[3]+wv[3],wb[4]+wv[4],wb[5]+wv[5],wb[6]+wv[6],wb[7]+wv[7]+2,greatest(wb[8],wv[8]),wb[9]+wv[9]];
            wv:='{0,0,0,0,0,0,0,1,0}';
            ab:=ARRAY[least(1e100,ab[1]+av[1]),least(1e100,ab[2]+av[2]),least(1e100,ab[3]+av[3]),least(1e100,ab[4]+av[4]),
                least(1e100,ab[5]+av[5]),greatest(ab[6],av[6]),least(1e100,ab[7]+av[7]),least(1e100,ab[8]+av[8]),
                least(1e100,ab[9]+av[9]+2),least(1e100,ab[10]+av[10]+CASE WHEN items=0 THEN 3 ELSE 2 END)];
            av:='{0,0,0,0,0,1,0,0,0,0}'; items:=0;
        WHEN token IN ('(','(?:') THEN
            fr:=ARRAY[t,z,nul::int,items,bt,bz,bnul::int,messy::int,cap,gpos,ob,sb,alts::int,le,lm,lead::int,glead::int,blank::int]::float8[]
                ||wv||wb||av||ab;
            -- Assigned and read an element at a time, which PL/pgSQL does in place.
            FOR n IN 1..56 LOOP stack[sd+n]:=fr[n]; END LOOP; sd:=sd+56;
            IF token='(' THEN ncap:=ncap+1; cap:=ncap; ELSE cap:=0; END IF;
            gpos:=pos; t:=0; z:=0; nul:=true; items:=0; bt:=0; bz:=0; bnul:=false; messy:=false; lkind:=NULL;
            ob:=ot; sb:=ns; alts:=false; le:=0; lm:=-1; lead:=NULL; glead:=NULL; blank:=false;
            wv:='{0,0,0,0,0,0,0,1,0}'; wb:=zero; av:='{0,0,0,0,0,1,0,0,0,0}'; ab:='{0,0,0,0,0,0,0,0,0,0}';
        WHEN token=')' AND sd>0 THEN
            it:=bt+t; iz:=bz+z; inul:=bnul OR nul;
            -- Each branch's two ends and the group's own two (regcomp.c:738-742, :1034).
            wi:=ARRAY[wb[1]+wv[1],wb[2]+wv[2],wb[3]+wv[3],wb[4]+wv[4]+2*(wb[3]+wv[3]),wb[5]+wv[5],
                wb[6]+wv[6]+2*(wb[5]+wv[5]),wb[7]+wv[7]+4,greatest(wb[8],wv[8]),wb[9]+wv[9]];
            IF alts AND lead THEN av[5]:=least(1e100,av[5]+1); END IF;
            -- The group's states and arcs, its two ends and their empty arcs among them (parseqatom,
            -- regcomp.c:1028-1035).
            ai:=ARRAY[least(1e100,ab[1]+av[1]),least(1e100,ab[2]+av[2]),least(1e100,ab[3]+av[3]),least(1e100,ab[4]+av[4]),
                least(1e100,ab[5]+av[5]+CASE WHEN blank OR lead IS NULL THEN 1 ELSE 0 END),greatest(ab[6],av[6]),
                least(1e100,ab[7]+av[7]),least(1e100,ab[8]+av[8]),least(1e100,ab[9]+av[9]+4),
                least(1e100,ab[10]+av[10]+CASE WHEN items=0 THEN 5 ELSE 4 END)];
            ilead:=coalesce(glead OR lead,glead,lead);
            IF cap>0 THEN
                it:=it+2; iz:=iz+2; caps[cap]:=it; capl[cap]:=ilead;
                FOR n IN 1..9 LOOP capw[cap*9-9+n]:=wi[n]; END LOOP; FOR n IN 1..10 LOOP ac[cap*10-10+n]:=ai[n]; END LOOP;
            END IF;
            kind:=CASE WHEN messy OR cap>0 THEN 2 ELSE 1 END; lpos:=gpos;
            -- A capture's or one that holds one adds its start, new ends and their arcs (:1263-1291).
            IF kind=2 THEN ai[9]:=least(1e100,ai[9]+4); ai[10]:=least(1e100,ai[10]+3); END IF;
            IF NOT messy THEN ns:=sb; END IF;
            IF kind=2 THEN ns:=ns+1; spans[ns]:=it+2; END IF;
            sd:=sd-56;
            t:=stack[sd+1]; z:=stack[sd+2]; nul:=stack[sd+3]=1; items:=stack[sd+4]; bt:=stack[sd+5]; bz:=stack[sd+6];
            bnul:=stack[sd+7]=1; messy:=stack[sd+8]=1 OR kind=2; cap:=stack[sd+9]; gpos:=stack[sd+10];
            ob:=stack[sd+11]; sb:=stack[sd+12]; alts:=stack[sd+13]=1; le:=stack[sd+14]; lm:=stack[sd+15];
            lead:=stack[sd+16]=1; glead:=stack[sd+17]=1; blank:=stack[sd+18]=1;
            FOR n IN 1..9 LOOP wv[n]:=stack[sd+18+n]; wb[n]:=stack[sd+27+n]; END LOOP;
            FOR n IN 1..10 LOOP av[n]:=stack[sd+36+n]; ab[n]:=stack[sd+46+n]; END LOOP;
        WHEN token IN ('^','$') THEN
            it:=2; iz:=2; inul:=true; kind:=3; lpos:=pos; anchors:=anchors+1;
            ai:=CASE WHEN flags LIKE '%m%' THEN '{4,0,4,0,1,1,4,4,0,4}' ELSE '{2,0,2,0,1,1,2,2,0,2}' END;
            wi:=CASE token WHEN '^' THEN '{1,0,1,1,0,0,0,0,1}'::float8[] ELSE '{1,1,0,0,0,0,0,0,1}' END;
        WHEN token ~ '^\\[1-9]' THEN
            it:=coalesce(caps[right(token,1)::int],0)+2; iz:=it; inul:=true; kind:=2; lpos:=pos; messy:=true;
            k:=right(token,1)::int; wi:=zero; wi[7]:=it; backref:=true; ns:=ns+1; spans[ns]:=it+2; ilead:=capl[k];
            ai:='{0,0,0,0,0,1,0,0,0,0}'; FOR n IN 1..10 LOOP ai[n]:=coalesce(ac[k*10-10+n],ai[n]); END LOOP;
            -- Its ends, start, empty arcs and the group's copy (parseqatom, regcomp.c:1263-1283).
            ai[9]:=least(1e100,ai[9]+4); ai[10]:=least(1e100,ai[10]+4);
            wi[8]:=CASE WHEN capw[k*9-8]>0 OR capw[k*9-1]=1 THEN 1 ELSE 0 END;
        ELSE it:=-1;
        END CASE;
        END IF;
        IF it=-1 THEN
            fi:=firsts[pos]; ai:=ARRAY[ka[fi],kc[fi],ka[fi],kc[fi],0,0,ka[fi]+kc[fi]*cols,ka[fi]+kc[fi]*cols,0,ka[fi]+kc[fi]*cols];
        END IF;
        IF it IS NOT NULL THEN
            pt:=t; pz:=z; pnul:=nul; wp:=wv; ap:=av; pl:=lead;
            av:=ARRAY[least(1e100,av[1]+ai[1]+av[3]*ai[5]),least(1e100,av[2]+ai[2]+av[4]*ai[5]),
                least(1e100,ai[3]+ai[6]*av[3]),least(1e100,ai[4]+ai[6]*av[4]),least(1e100,av[5]+av[6]*ai[5]),av[6]*ai[6],
                least(1e100,av[7]+av[8]*ai[5]+av[6]*ai[7]),least(1e100,ai[6]*av[8]+av[6]*ai[8]),
                least(1e100,av[9]+ai[9]+CASE WHEN items>0 THEN 1 ELSE 0 END),least(1e100,av[10]+ai[10])]; al:=ai;
            IF it<0 THEN
                IF items>0 THEN t:=t+1; IF nul THEN z:=z+1; END IF; END IF;
                nul:=false; lkind:=0; wv:=ARRAY[0,0,0,wv[4],0,wv[6],wv[7],0,0];
            ELSE
                ep:=wv[8]; eq:=wi[8]; rq:=wi[7];
                wv:=ARRAY[least(1e100,wv[1]*eq+ep*wi[1]+wv[1]*wi[1]),least(1e100,wv[2]*eq+wi[2]+wv[2]*wi[1]),
                    least(1e100,wv[3]*eq+ep*wi[3]+wv[1]*wi[3]),least(1e100,wv[4]+wv[3]*rq+ep*wi[4]+wv[1]*wi[4]),
                    least(1e100,wv[5]*eq+wi[5]+wv[2]*wi[3]),least(1e100,wv[6]+wv[5]*rq+wi[6]+wv[2]*wi[4]),
                    least(1e100,wv[7]+ep*rq),ep*eq,wv[9]*eq+ep*wi[9]];
                IF items=0 THEN t:=it; z:=iz; nul:=inul;
                ELSE t:=t+1+it; z:=z+CASE WHEN nul THEN 1+iz ELSE 0 END; nul:=nul AND inul;
                END IF;
                lt:=it; lz:=iz; lnul:=inul; lkind:=kind; wl:=wi;
                IF kind=2 THEN
                    IF NOT again AND lm>=0 THEN ot:=ot+1; opens[ot]:=le; END IF;
                    IF NOT again AND items>lm AND items>0 THEN
                        ns:=ns+1; spans[ns]:=pt-le+2; ot:=ot+1; opens[ot]:=pt;
                    END IF;
                    le:=t; lm:=items+1; again:=false;
                END IF;
            END IF;
            lead:=coalesce(lead,ilead); llead:=ilead; items:=items+1;
        END IF;
    END LOOP;
    -- Translated once read, so that every rejection quotes the tokens as written.
    IF flags NOT LIKE '%s%' THEN tokens:=array_replace(tokens,'.',E'[^\n]'); END IF;
    IF NOT extent THEN FOREACH k IN ARRAY lazy LOOP tokens[k]:=left(tokens[k],-1); END LOOP; END IF;
    IF extent AND greedy IS NOT NULL AND reluctant IS NOT NULL THEN
        RAISE EXCEPTION 'expected quantifiers of one kind in REPLACE, found `%` and `%`; make every quantifier greedy, such as `[^'']*`, or every one reluctant and write no `|`',
            greedy,reluctant USING ERRCODE='0A000';
    END IF;
    IF NOT quoted THEN
        s:=5+bt+t+bz+z+CASE WHEN bnul OR nul THEN 1 ELSE 0 END+CASE WHEN flags LIKE '%m%' THEN floor((anchors*anchors+3)/4) ELSE 0 END;
        c:=greatest(peak,live+4);
        walks:=2*(wb[6]+wv[6]+2*(wb[5]+wv[5]));
        need:=112*(s+walks)+4*(2*(s+walks)+1)*ceil((s+walks)/32)+48*(s+walks)*c;
        IF need>4194304 AND 112*s+4*(2*s+1)*ceil(s/32)+48*s*c<=4194304 THEN
            IF repeated THEN
                RAISE EXCEPTION 'expected no ^ or $ inside a repeated group, found `%`; move the anchor out of the repetition, such as ^(?:a|b)+ for (?:^a|b)+',
                    left(pattern,20) USING ERRCODE='0A000';
            END IF;
            RAISE EXCEPTION 'expected ^ or $ in fewer groups that follow one another, found `%`; move the anchor out of the groups, such as ^(?:a|b)(?:c|d) for (?:^a|b)(?:^c|d)',
                left(pattern,20) USING ERRCODE='0A000';
        END IF;
        IF extent OR backref THEN
            IF lm>=0 AND items>lm THEN ot:=ot+1; opens[ot]:=le; END IF;
            FOR i IN ob+1..ot LOOP spans[ns+i-ob]:=t-opens[i]+2; END LOOP; ns:=ns+ot-ob;
            IF alts THEN ns:=ns+1; spans[ns]:=t+2; END IF;
            IF NOT messy THEN ns:=0; END IF;
            -- Each part has pre and post, one more when it can match empty, and at
            -- most the whole's anchor states; the vector of matchers takes 8 bytes a node.
            sub:=8*(ns+2);
            FOR i IN 1..ns LOOP
                sn:=spans[i]+3+walks+CASE WHEN flags LIKE '%m%' THEN floor((anchors*anchors+3)/4) ELSE 0 END;
                sub:=sub+greatest(16928,120+112*sn+4*(2*sn+1)*ceil(sn/32)+48*sn*c);
            END LOOP;
            need:=greatest(need,sub);
        END IF;
    END IF;
    IF need>4194304 THEN
        RAISE EXCEPTION 'expected a pattern whose matcher fits in 4 MiB, found one that can take % KiB: `%`; write fewer or smaller repetitions, or fewer distinct characters or classes',
            CASE WHEN need>1073741824 THEN 'more than 1,048,576' ELSE ceil(need/1024)::text END,left(pattern,20) USING ERRCODE='0A000';
    END IF;
    IF NOT quoted THEN
        IF alts AND lead THEN av[5]:=least(1e100,av[5]+1); END IF;
        IF blank OR lead IS NULL THEN av[5]:=least(1e100,av[5]+1); END IF;
        arcs:=least(1e100,ab[1]+av[1]+(ab[2]+av[2])*cols+3*(ab[5]+av[5]+2));
        -- States and arcs at their most: the parse NFA's, with its last branch's ends,
        -- newnfa's four states and six arcs, a complement's two scratch states and its set's
        -- arcs (cbracket, regcomp.c:1715-1738) and the arc a move adds before it frees one
        -- (moveins, regc_nfa.c:791); the root's copy, with every arc fixempties adds; and the
        -- parse NFA once searchable, a state for each state the start reaches by no character,
        -- a copy of each one's out-arcs and pre's three loops (makesearch, regcomp.c:622-716).
        hws:=ARRAY[least(1e100,ab[9]+av[9]+8),least(1e100,ab[10]+av[10]+CASE WHEN items=0 THEN 11 ELSE 10 END+c)];
        hws:=hws||ARRAY[least(1e100,hws[1]+walks),least(1e100,hws[2]+arcs),least(1e100,hws[1]+walks+ab[5]+av[5]+1),
            least(1e100,arcs+greatest(hws[2],ab[7]+av[7]+3*greatest(ab[6],av[6])+4))];
        -- Each in batches of 32 states or 64 arcs, doubling to 1,024, of 56 bytes a state or
        -- 72 an arc and 16 a batch (newstate, regc_nfa.c:170-179; allocarc :394-403).
        FOR i IN 1..6 LOOP
            bat:=CASE WHEN i%2=1 THEN 32 ELSE 64 END; room:=0; nbat:=0;
            WHILE room<hws[i] AND bat<1024 LOOP room:=room+bat; nbat:=nbat+1; bat:=2*bat; END LOOP;
            IF room<hws[i] THEN bat:=ceil((hws[i]-room)/1024); room:=room+1024*bat; nbat:=nbat+bat; END IF;
            hws[i]:=CASE WHEN i%2=1 THEN 56 ELSE 72 END*room+16*nbat;
        END LOOP;
        -- The root's copy is freed before the parse NFA is made searchable (nfanode, regcomp.c:2384).
        bytes:=greatest(hws[1]+hws[2]+hws[3]+hws[4],hws[5]+hws[6]);
        IF bytes>4194304 THEN
            RAISE EXCEPTION 'expected a pattern PostgreSQL compiles in 4 MiB, found one whose compile can take % KiB: `%`; write a count in place of optional items in a row, such as x{0,255} for (?:x?){255}',
                CASE WHEN bytes>1073741824 THEN 'more than 1,048,576' ELSE ceil(bytes/1024)::text END,left(pattern,20) USING ERRCODE='0A000';
        END IF;
        IF (ab[5]+av[5])*arcs>2000000 THEN
            RAISE EXCEPTION 'expected a pattern whose start skips fewer items, found `%`; start it with an item it must match, such as x(?:a?){255}',
                left(pattern,20) USING ERRCODE='0A000';
        END IF;
    END IF;
    translated:=CASE WHEN quoted THEN pattern ELSE array_to_string(tokens,'') END;
    operand:='(?'||CASE WHEN quoted THEN 'q' WHEN flags LIKE '%m%' THEN 'w' ELSE 's' END
        ||CASE WHEN icase THEN 'i' ELSE '' END||')'||translated;
    BEGIN
        empty:=regexp_like('',operand COLLATE "pg_unicode_fast");
    EXCEPTION WHEN invalid_regular_expression THEN
        PERFORM sparql.regex_limit(pattern,SQLERRM);
        RETURN NULL;
    END;
    RETURN CASE WHEN NOT (extent AND empty) THEN operand END;
END $$;

-- The SPARQL functions, each under its name in lower case. A SQL body that
-- reads its argument once is inlined whatever the argument. PostgreSQL inlines
-- one that reads it twice only for a cheap argument, which a host's `out` is
-- not, and runs it slower than PL/pgSQL: those are PL/pgSQL, and so are those
-- that answer a term built from a computed value, which sparql.term reads twice.

-- The value of a string, simple or language-tagged, else NULL.
CREATE FUNCTION sparql.string(term jsonb) RETURNS text
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN term->>'type'='literal' AND (NOT term ? 'datatype' OR term ? 'xml:lang'
                     OR term->>'datatype'='http://www.w3.org/2001/XMLSchema#string')
                THEN term->>'value' END
$$;

-- The value of a simple literal, else NULL.
CREATE FUNCTION sparql.simple(term jsonb) RETURNS text
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN term->>'type'='literal' AND NOT term ? 'xml:lang'
                     AND (NOT term ? 'datatype' OR term->>'datatype'='http://www.w3.org/2001/XMLSchema#string')
                THEN term->>'value' END
$$;

-- The second string of a pair that is compatible (section 17.4.3.1.2), else NULL.
CREATE FUNCTION sparql.argument(term jsonb,other jsonb) RETURNS text
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN NOT other ? 'xml:lang' OR lower((term->>'xml:lang') COLLATE "C")=lower((other->>'xml:lang') COLLATE "C")
                THEN sparql.string(other) END
$$;

-- The string value with the term's language tag.
CREATE FUNCTION sparql.tagged(value text,term jsonb) RETURNS jsonb
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN value IS NULL THEN NULL
                WHEN NOT term ? 'xml:lang' THEN jsonb_object(ARRAY['type','literal','value',value])
                ELSE jsonb_object(ARRAY['type','literal','value',value,'xml:lang',lower((term->>'xml:lang') COLLATE "C")]) END
$$;

CREATE FUNCTION sparql.str(term jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
BEGIN
    RETURN CASE WHEN term->>'type' IN ('uri','literal') THEN sparql.term(term->>'value') END;
END $$;

CREATE FUNCTION sparql.lang(term jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
BEGIN
    RETURN CASE WHEN term->>'type'='literal' THEN sparql.term(coalesce(lower((term->>'xml:lang') COLLATE "C"),'')) END;
END $$;

CREATE FUNCTION sparql.datatype(term jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
BEGIN
    RETURN CASE WHEN term->>'type'='literal' THEN sparql.term(
        CASE WHEN term ? 'xml:lang' THEN 'http://www.w3.org/1999/02/22-rdf-syntax-ns#langString'
             ELSE coalesce(term->>'datatype','http://www.w3.org/2001/XMLSchema#string') END,'uri') END;
END $$;

CREATE FUNCTION sparql.isiri(term jsonb) RETURNS boolean
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$ SELECT term->>'type'='uri' $$;

CREATE FUNCTION sparql.isuri(term jsonb) RETURNS boolean
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$ SELECT term->>'type'='uri' $$;

CREATE FUNCTION sparql.isblank(term jsonb) RETURNS boolean
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$ SELECT term->>'type'='bnode' $$;

CREATE FUNCTION sparql.isliteral(term jsonb) RETURNS boolean
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$ SELECT term->>'type'='literal' $$;

CREATE FUNCTION sparql.isnumeric(term jsonb) RETURNS boolean
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
BEGIN
    RETURN sparql.numeric(term) IS NOT NULL;
END $$;

CREATE FUNCTION sparql.sameterm(a jsonb,b jsonb) RETURNS boolean
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
BEGIN
    RETURN a=b OR sparql.normalize(a)=sparql.normalize(b);
END $$;

CREATE FUNCTION sparql.strdt(term jsonb,datatype jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
BEGIN
    RETURN CASE WHEN datatype->>'type'='uri' AND datatype->>'value'<>'http://www.w3.org/1999/02/22-rdf-syntax-ns#langString'
                THEN sparql.term(sparql.simple(term),'literal',datatype->>'value') END;
END $$;

CREATE FUNCTION sparql.strlang(term jsonb,lang jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE value text := sparql.simple(term); tag text := sparql.simple(lang);
BEGIN
    RETURN CASE WHEN value IS NOT NULL AND tag ~ '^[A-Za-z]+(-[A-Za-z0-9]+)*$'
                THEN jsonb_object(ARRAY['type','literal','value',value,'xml:lang',lower(tag COLLATE "C")]) END;
END $$;

-- The number in the term's numeric kind. Decimal arithmetic forgets the sign
-- of zero; XPath keeps it, observable in floating division.
CREATE FUNCTION sparql.rounded(value numeric,term jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE kind text := sparql.numeric_kind(term->>'datatype');
BEGIN
    IF value=0 AND left(term->>'value',1)='-' AND kind IN ('float','double') THEN
        RETURN sparql.term('-0','literal',term->>'datatype');
    END IF;
    RETURN sparql.number(value,kind);
END $$;

CREATE FUNCTION sparql.abs(term jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
BEGIN
    RETURN sparql.number(abs(sparql.numeric(term)),sparql.numeric_kind(term->>'datatype'));
END $$;

CREATE FUNCTION sparql.ceil(term jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
BEGIN
    RETURN sparql.rounded(ceil(sparql.numeric(term)),term);
END $$;

CREATE FUNCTION sparql.floor(term jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
BEGIN
    RETURN sparql.rounded(floor(sparql.numeric(term)),term);
END $$;

CREATE FUNCTION sparql.round(term jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
BEGIN
    RETURN sparql.rounded(floor(sparql.numeric(term)+0.5),term);
END $$;

CREATE FUNCTION sparql.rand() RETURNS jsonb
LANGUAGE plpgsql VOLATILE PARALLEL RESTRICTED AS $$
DECLARE value text := sparql.format_double(random());
BEGIN
    RETURN sparql.term(value,'literal','http://www.w3.org/2001/XMLSchema#double');
END $$;

CREATE FUNCTION sparql.uuid() RETURNS jsonb
LANGUAGE sql VOLATILE PARALLEL SAFE AS $$
    SELECT jsonb_object(ARRAY['type','uri','value','urn:uuid:' || gen_random_uuid()::text])
$$;

CREATE FUNCTION sparql.struuid() RETURNS jsonb
LANGUAGE sql VOLATILE PARALLEL SAFE AS $$
    SELECT jsonb_object(ARRAY['type','literal','value',gen_random_uuid()::text])
$$;

CREATE FUNCTION sparql.now() RETURNS jsonb
LANGUAGE sql STABLE PARALLEL SAFE AS $$
    SELECT jsonb_object(ARRAY['type','literal','value',
        to_char(transaction_timestamp() AT TIME ZONE 'UTC','YYYY-MM-DD"T"HH24:MI:SS.US"Z"'),
        'datatype','http://www.w3.org/2001/XMLSchema#dateTime'])
$$;

-- The lexical form of a valid xsd:dateTime, else NULL.
CREATE FUNCTION sparql.date_time(term jsonb) RETURNS text
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN term->>'type'='literal' AND NOT term ? 'xml:lang'
                     AND term->>'datatype'='http://www.w3.org/2001/XMLSchema#dateTime'
                     AND sparql.instant(term->>'value',term->>'datatype') IS NOT NULL
                THEN term->>'value' END
$$;

CREATE FUNCTION sparql.zone(lexical text) RETURNS text
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT substring(lexical FROM '(Z|[+-][0-9]{2}:[0-9]{2})$')
$$;

-- The dateTime's clock reading, which no timezone moves: the parts belong to
-- the lexical form.
CREATE FUNCTION sparql.clock(term jsonb) RETURNS timestamp
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE lexical text := sparql.date_time(term); zone text := coalesce(sparql.zone(lexical),'');
BEGIN
    RETURN sparql.instant(left(lexical,length(lexical)-length(zone)) || 'Z',term->>'datatype') AT TIME ZONE 'UTC';
END $$;

CREATE FUNCTION sparql.integer(value integer) RETURNS jsonb
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT sparql.term(value::text,'literal','http://www.w3.org/2001/XMLSchema#integer')
$$;

-- A dateTime's, date's, gYearMonth's or gYear's year, month and day as
-- xsd:integer lexical forms, NULL for a part its type lacks; NULL for any
-- other or invalid term. A dateTime's are its clock's, so 24:00:00 starts
-- the next day; the rest are read from the lexical form, which XSD 1.1
-- reads with any signed year, a year 0 and the proleptic Gregorian leap
-- years. A form longer than 16,383 bytes is no date, as it is no number: so
-- the cast cannot raise.
CREATE FUNCTION sparql.calendar(term jsonb) RETURNS text[]
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE x constant text := 'http://www.w3.org/2001/XMLSchema#'; at timestamp := sparql.clock(term);
        parts text[]; year numeric := extract(year FROM at); month integer; day integer;
BEGIN
    -- extract gives the year of (Y+1) BC as -(Y+1).
    IF at IS NOT NULL THEN RETURN ARRAY[year+(year<0)::integer,extract(month FROM at),extract(day FROM at)]::text[]; END IF;
    IF term->>'type'<>'literal' OR term ? 'xml:lang' OR octet_length(term->>'value')>16383 THEN RETURN NULL; END IF;
    parts := regexp_match(term->>'value','^(-?(?:[1-9][0-9]*)?[0-9]{4})' ||
        CASE term->>'datatype' WHEN x || 'date' THEN '-([0-9]{2})-([0-9]{2})'
            WHEN x || 'gYearMonth' THEN '-([0-9]{2})()' WHEN x || 'gYear' THEN '()()' END ||
        '(?:Z|[+-](?:0[0-9]|1[0-3]):[0-5][0-9]|[+-]14:00)?$');
    IF parts IS NULL THEN RETURN NULL; END IF;
    year := parts[1]::numeric; month := nullif(parts[2],'')::integer; day := nullif(parts[3],'')::integer;
    IF month NOT BETWEEN 1 AND 12 OR day NOT BETWEEN 1 AND (CASE
        WHEN month=2 THEN CASE WHEN year%4=0 AND (year%100<>0 OR year%400=0) THEN 29 ELSE 28 END
        WHEN month IN (4,6,9,11) THEN 30 ELSE 31 END) THEN RETURN NULL; END IF;
    RETURN ARRAY[year::text,month::text,day::text];
END $$;

CREATE FUNCTION sparql.year(term jsonb) RETURNS jsonb
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT sparql.term((sparql.calendar(term))[1],'literal','http://www.w3.org/2001/XMLSchema#integer')
$$;

CREATE FUNCTION sparql.month(term jsonb) RETURNS jsonb
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT sparql.term((sparql.calendar(term))[2],'literal','http://www.w3.org/2001/XMLSchema#integer')
$$;

CREATE FUNCTION sparql.day(term jsonb) RETURNS jsonb
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT sparql.term((sparql.calendar(term))[3],'literal','http://www.w3.org/2001/XMLSchema#integer')
$$;

CREATE FUNCTION sparql.hours(term jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE part integer := extract(hour FROM sparql.clock(term));
BEGIN
    RETURN sparql.integer(part);
END $$;

CREATE FUNCTION sparql.minutes(term jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE part integer := extract(minute FROM sparql.clock(term));
BEGIN
    RETURN sparql.integer(part);
END $$;

CREATE FUNCTION sparql.seconds(term jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE part text := sparql.format_decimal(extract(second FROM sparql.clock(term)));
BEGIN
    RETURN sparql.term(part,'literal','http://www.w3.org/2001/XMLSchema#decimal');
END $$;

CREATE FUNCTION sparql.timezone(term jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE zone text := sparql.zone(sparql.date_time(term)); minutes integer; result text := 'PT0S';
BEGIN
    IF zone IS NULL THEN RETURN NULL; END IF;
    IF zone<>'Z' THEN
        minutes := substring(zone FROM 2 FOR 2)::integer*60 + substring(zone FROM 5 FOR 2)::integer;
        IF minutes>0 THEN
            result := CASE WHEN left(zone,1)='-' THEN '-' ELSE '' END || 'PT' ||
                CASE WHEN minutes/60>0 THEN (minutes/60)::text || 'H' ELSE '' END ||
                CASE WHEN minutes%60>0 THEN (minutes%60)::text || 'M' ELSE '' END;
        END IF;
    END IF;
    RETURN sparql.term(result,'literal','http://www.w3.org/2001/XMLSchema#dayTimeDuration');
END $$;

CREATE FUNCTION sparql.tz(term jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE lexical text := sparql.date_time(term); zone text := coalesce(sparql.zone(lexical),'');
BEGIN
    RETURN CASE WHEN lexical IS NOT NULL THEN sparql.term(zone) END;
END $$;

CREATE FUNCTION sparql.strlen(term jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
BEGIN
    RETURN sparql.integer(length(sparql.string(term)));
END $$;

-- LCASE and UCASE: full case mapping makes at most three times a string's
-- bytes (U+0390 to U+0399 U+0308 U+0301), so the value is built, then raises
-- SQLSTATE 54000 once it passes its share of the byte limit.
CREATE FUNCTION sparql.lcase(bytes bigint,term jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE value text := lower(sparql.string(term) COLLATE "pg_unicode_fast");
BEGIN
    PERFORM sparql.built(octet_length(value),bytes);
    RETURN sparql.tagged(value,term);
END $$;

CREATE FUNCTION sparql.ucase(bytes bigint,term jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE value text := upper(sparql.string(term) COLLATE "pg_unicode_fast");
BEGIN
    PERFORM sparql.built(octet_length(value),bytes);
    RETURN sparql.tagged(value,term);
END $$;

-- LCASE and UCASE of native text, mapped under "pg_unicode_fast", the result
-- in its argument's collation: inline, `lower(x COLLATE "pg_unicode_fast")`
-- keeps that explicit collation, which then decides its `=` with a column
-- of another collation, and the column's index cannot serve it.
CREATE FUNCTION sparql.lcase(value text) RETURNS text
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT lower(value COLLATE "pg_unicode_fast")
$$;

CREATE FUNCTION sparql.ucase(value text) RETURNS text
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT upper(value COLLATE "pg_unicode_fast")
$$;

-- CONCAT's arguments are terms[places[1]], terms[places[2]] and so on, each
-- term once however many places name it: SQLSTATE 54000 once its parts' bytes,
-- each times its places, pass its share of the byte limit, before any is joined.
CREATE FUNCTION sparql.concat(bytes bigint,terms jsonb[],places int[]) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE parts text[] := '{}'; counts bigint[] := array_fill(0::bigint,ARRAY[cardinality(terms)]);
    pieces text[] := '{}'; result text; total bigint := 0; k int;
    tag text := lower((terms[places[1]]->>'xml:lang') COLLATE "C");
BEGIN
    FOR k IN 1..cardinality(terms) LOOP
        parts := array_append(parts,sparql.string(terms[k]));
        IF parts[k] IS NULL THEN RETURN NULL; END IF;
        IF lower((terms[k]->>'xml:lang') COLLATE "C") IS DISTINCT FROM tag THEN tag := NULL; END IF;
    END LOOP;
    FOREACH k IN ARRAY places LOOP counts[k] := counts[k]+1; END LOOP;
    FOR k IN 1..cardinality(terms) LOOP total := total+octet_length(parts[k])*counts[k]; END LOOP;
    PERFORM sparql.built(total,bytes);
    FOREACH k IN ARRAY places LOOP pieces := array_append(pieces,parts[k]); END LOOP;
    result := array_to_string(pieces,'');
    RETURN CASE WHEN tag IS NULL THEN sparql.term(result) ELSE sparql.tagged(result,terms[places[1]]) END;
END $$;

-- The value of an xsd:integer or a type derived from it, else NULL.
CREATE FUNCTION sparql.whole(term jsonb) RETURNS numeric
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
BEGIN
    RETURN CASE WHEN sparql.numeric_kind(term->>'datatype')='integer' THEN sparql.numeric(term) END;
END $$;

CREATE FUNCTION sparql.substr(term jsonb,start jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE value text := sparql.string(term); first numeric := sparql.whole(start);
BEGIN
    IF value IS NULL OR first IS NULL THEN RETURN NULL; END IF;
    value := substring(value FROM greatest(1,least(length(value)+1,first))::integer);
    RETURN sparql.tagged(value,term);
END $$;

CREATE FUNCTION sparql.substr(term jsonb,start jsonb,count jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE value text := sparql.string(term); first numeric := sparql.whole(start);
        amount numeric := sparql.whole(count); pos integer;
BEGIN
    IF value IS NULL OR first IS NULL OR amount IS NULL THEN RETURN NULL; END IF;
    pos := greatest(1,least(length(value)+1,first))::integer;
    value := substring(value FROM pos FOR greatest(0,least(length(value)+1,first+amount)-pos)::integer);
    RETURN sparql.tagged(value,term);
END $$;

CREATE FUNCTION sparql.contains(term jsonb,other jsonb) RETURNS boolean
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
BEGIN
    RETURN strpos(sparql.string(term),sparql.argument(term,other))>0;
END $$;

CREATE FUNCTION sparql.strstarts(term jsonb,other jsonb) RETURNS boolean
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
BEGIN
    RETURN starts_with(sparql.string(term),sparql.argument(term,other));
END $$;

CREATE FUNCTION sparql.strends(term jsonb,other jsonb) RETURNS boolean
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE tail text := sparql.argument(term,other);
BEGIN
    RETURN right(sparql.string(term),length(tail))=tail;
END $$;

CREATE FUNCTION sparql.strbefore(term jsonb,other jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE value text := sparql.string(term); pos integer := strpos(value,sparql.argument(term,other)); result text;
BEGIN
    IF pos=0 THEN RETURN sparql.term(''); END IF;
    result := left(value,pos-1);
    RETURN sparql.tagged(result,term);
END $$;

CREATE FUNCTION sparql.strafter(term jsonb,other jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE value text := sparql.string(term); head text := sparql.argument(term,other);
        pos integer := strpos(value,head); result text;
BEGIN
    IF pos=0 THEN RETURN sparql.term(''); END IF;
    result := substring(value FROM pos+length(head));
    RETURN sparql.tagged(result,term);
END $$;

CREATE FUNCTION sparql.langmatches(term jsonb,range jsonb) RETURNS boolean
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE tag text := lower(sparql.string(term) COLLATE "C"); match text := lower(sparql.argument(term,range) COLLATE "C");
BEGIN
    RETURN CASE WHEN match='*' THEN tag<>'' ELSE tag=match OR starts_with(tag,match || '-') END;
END $$;

-- The text after "invalid regular expression: " is of PostgreSQL's regerrs.h,
-- which no server translates.
CREATE FUNCTION sparql.regex_limit(pattern text,message text) RETURNS void
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
BEGIN
    IF message ~ 'too complex|out of memory|too many colors' THEN
        RAISE EXCEPTION 'expected a pattern PostgreSQL can compile, found `%`: %; write fewer or smaller repetitions, or fewer distinct characters',
            pattern,message USING ERRCODE='0A000';
    END IF;
END $$;

-- Inlined, so the planner computes a constant pattern's operand once.
CREATE FUNCTION sparql.regex(term jsonb,pattern jsonb,flags jsonb DEFAULT '{"type":"literal","value":""}') RETURNS boolean
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT sparql.string(term) COLLATE "pg_unicode_fast" ~
        sparql.regex_operand(sparql.simple(pattern),sparql.simple(flags))
$$;

-- What sparql.replaced reads that depends only on the pattern, flags and
-- replacement: the operand, PostgreSQL's replacement, its literal bytes, its
-- count of references, and each distinct reference as a replacement with its
-- count. PL/pgSQL takes a composite for less per call than a text[] or jsonb.
CREATE TYPE sparql.replacement AS (regex text, replacement text, literal bigint, refs bigint,
                                   groups text[], times bigint[]);

-- SQLSTATE 54000 before the replacement once its value's bytes pass its share
-- of the byte limit. A pattern that matches empty anywhere matches '' and has no
-- operand, so every match is a character at least: the value is at most the
-- string's bytes, plus the replacement's literal bytes per character, plus the
-- string's bytes per \& or \1 to \9 in it. Past that bound it counts exactly: the
-- string's bytes without its matches, the literal bytes per match and, for each
-- distinct reference, its group's bytes in every match times its occurrences. Each
-- count replaces every match by '', 'x' or one group, none longer than the string.
CREATE FUNCTION sparql.replaced(bytes bigint,term jsonb,operand sparql.replacement) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE value text := sparql.string(term); result text; size bigint; rest bigint; total bigint;
BEGIN
    IF value IS NULL THEN RETURN NULL; END IF;
    size := octet_length(value);
    IF size+operand.literal*char_length(value)+operand.refs*size>bytes THEN
        rest := octet_length(regexp_replace(value,operand.regex COLLATE "pg_unicode_fast",'','g'));
        total := rest;
        IF operand.literal>0 THEN
            total := total+operand.literal*(octet_length(regexp_replace(value,operand.regex COLLATE "pg_unicode_fast",'x','g'))-rest);
        END IF;
        FOR pos IN 1..cardinality(operand.groups) LOOP
            total := total+operand.times[pos]*(octet_length(regexp_replace(value,operand.regex COLLATE "pg_unicode_fast",operand.groups[pos],'g'))-rest);
        END LOOP;
        PERFORM sparql.built(total,bytes);
    END IF;
    result := regexp_replace(value,operand.regex COLLATE "pg_unicode_fast",operand.replacement,'g');
    RETURN sparql.tagged(result,term);
END $$;

CREATE FUNCTION sparql.replace_operand(regex text,replacement text) RETURNS sparql.replacement
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE items text[]; item text; translated text; literal bigint; refs bigint := 0; groups text[] := '{}';
        times bigint[] := '{}'; counts bigint[] := '[0:9]={0,0,0,0,0,0,0,0,0,0}'; ref integer;
BEGIN
    IF starts_with(regex,'(?q') THEN
        translated:=replace(replacement,E'\\',E'\\\\');
    ELSE
        items:=ARRAY(SELECT m[1] FROM regexp_matches(replacement,'[^\\$]+|\\[\\$]|\$[0-9]*|\\','g') m);
        FOR pos IN 1..cardinality(items) LOOP
            item:=items[pos];
            IF item IN ('$',E'\\') THEN RETURN NULL;
            ELSIF item=E'\\$' THEN items[pos]:='$';
            ELSIF item='$0' THEN items[pos]:=E'\\&'; counts[0]:=counts[0]+1; refs:=refs+1;
            ELSIF item ~ '^\$..' THEN
                RAISE EXCEPTION 'expected $0 to $9, found `%`; write one digit after $, and no digit of the text after it',
                    item USING ERRCODE='0A000';
            ELSIF item LIKE '$_' THEN
                ref:=right(item,1)::integer;
                items[pos]:=E'\\' || ref; counts[ref]:=counts[ref]+1; refs:=refs+1;
            END IF;
        END LOOP;
        translated:=array_to_string(items,'');
        IF refs>0 THEN
            FOR ref IN 0..9 LOOP
                IF counts[ref]>0 THEN
                    groups:=groups || CASE ref WHEN 0 THEN E'\\&' ELSE E'\\' || ref END;
                    times:=times || counts[ref];
                END IF;
            END LOOP;
        END IF;
    END IF;
    literal := octet_length(regexp_replace(translated,'\\([&1-9])|\\(\\)','\2','g'));
    RETURN ROW(regex,translated,literal,refs,groups,times);
END $$;

-- Inlined, as sparql.regex is.
CREATE FUNCTION sparql.replace(bytes bigint,term jsonb,pattern jsonb,replacement jsonb,
    flags jsonb DEFAULT '{"type":"literal","value":""}') RETURNS jsonb
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT sparql.replaced(bytes,term,sparql.replace_operand(
               sparql.regex_operand(sparql.simple(pattern),sparql.simple(flags),true),
               sparql.simple(replacement)))
$$;

-- Each UTF-8 byte of the string but an unreserved character's becomes three,
-- so the value's bytes are known, and checked against its share of the byte
-- limit, before it is built.
CREATE FUNCTION sparql.encode_for_uri(bytes bigint,term jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE value text := sparql.string(term); octets bytea := convert_to(value,'UTF8'); result text;
BEGIN
    IF octets IS NULL THEN RETURN NULL; END IF;
    PERFORM sparql.built(length(octets)
        +2*octet_length(convert_to(regexp_replace(value COLLATE "C",'[-.0-9A-Z_a-z~]','','g'),'UTF8')),bytes);
    SELECT string_agg(CASE WHEN byte BETWEEN 65 AND 90 OR byte BETWEEN 97 AND 122 OR byte BETWEEN 48 AND 57
                                OR byte IN (45,46,95,126) THEN chr(byte)
                           ELSE '%' || upper(lpad(to_hex(byte),2,'0')) END,'' ORDER BY pos) INTO result
      FROM (SELECT pos,get_byte(octets,pos) AS byte FROM generate_series(0,length(octets)-1) pos) t;
    result := coalesce(result,'');
    RETURN sparql.term(result);
END $$;

CREATE FUNCTION sparql.md5(term jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE hash text := md5(convert_to(sparql.simple(term),'UTF8'));
BEGIN
    RETURN sparql.term(hash);
END $$;

CREATE FUNCTION sparql.sha256(term jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE hash text := encode(sha256(convert_to(sparql.simple(term),'UTF8')),'hex');
BEGIN
    RETURN sparql.term(hash);
END $$;

CREATE FUNCTION sparql.sha384(term jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE hash text := encode(sha384(convert_to(sparql.simple(term),'UTF8')),'hex');
BEGIN
    RETURN sparql.term(hash);
END $$;

CREATE FUNCTION sparql.sha512(term jsonb) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE AS $$
DECLARE hash text := encode(sha512(convert_to(sparql.simple(term),'UTF8')),'hex');
BEGIN
    RETURN sparql.term(hash);
END $$;

CREATE FUNCTION sparql.in(value jsonb,items jsonb[]) RETURNS boolean
LANGUAGE plpgsql IMMUTABLE PARALLEL SAFE AS $$
DECLARE item jsonb; equal boolean; failed boolean := false;
BEGIN
    FOREACH item IN ARRAY coalesce(items,'{}'::jsonb[]) LOOP
        equal := sparql.equal(value,item);
        IF equal THEN RETURN true; END IF;
        failed := failed OR equal IS NULL;
    END LOOP;
    RETURN CASE WHEN failed THEN NULL ELSE false END;
END $$;

-- An aggregate holds one term, one running total or one byte count per group,
-- never the group's terms. SUM/AVG must not silently discard a nonnumeric
-- value. MIN/MAX return original terms; SUM/AVG are promoted and spelled as
-- arithmetic promotes and spells them.

-- The term MIN or MAX keeps, and its key in ORDER BY's order. An unbound
-- term's key here is kind 0, below every term's: a NULL key would not compare,
-- and a row of two NULLs IS NULL, as the state before the first term is.
CREATE TYPE sparql.extreme AS (term jsonb, key sparql.order_key);

-- MIN keeps the first term in ORDER BY's order, which an unbound one leads
-- (SPARQL 1.1 sections 18.5.1.5, 15.1); of equal terms, MIN and MAX keep the
-- first.
CREATE FUNCTION sparql.min_step(best sparql.extreme, term jsonb) RETURNS sparql.extreme
LANGUAGE plpgsql IMMUTABLE PARALLEL SAFE AS $$
DECLARE key sparql.order_key := coalesce(sparql.order(term),ROW(0,NULL,NULL,NULL,NULL)::sparql.order_key);
BEGIN
    IF best IS NULL OR key<best.key THEN RETURN ROW(term,key)::sparql.extreme; END IF;
    RETURN best;
END $$;

CREATE FUNCTION sparql.max_step(best sparql.extreme, term jsonb) RETURNS sparql.extreme
LANGUAGE plpgsql IMMUTABLE PARALLEL SAFE AS $$
DECLARE key sparql.order_key := coalesce(sparql.order(term),ROW(0,NULL,NULL,NULL,NULL)::sparql.order_key);
BEGIN
    IF best IS NULL OR key>best.key THEN RETURN ROW(term,key)::sparql.extreme; END IF;
    RETURN best;
END $$;

CREATE FUNCTION sparql.extreme_term(best sparql.extreme) RETURNS jsonb
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT (best).term
$$;

CREATE AGGREGATE sparql.min(jsonb) (SFUNC=sparql.min_step, STYPE=sparql.extreme,
    FINALFUNC=sparql.extreme_term, PARALLEL=SAFE);
CREATE AGGREGATE sparql.max(jsonb) (SFUNC=sparql.max_step, STYPE=sparql.extreme,
    FINALFUNC=sparql.extreme_term, PARALLEL=SAFE);

-- SUM's and AVG's walk over the terms: kind is the running total's datatype,
-- total its exact value and sum its floating one; long says total's text may
-- pass 16,383 bytes, amount counts the terms and failed makes the result
-- unbound. While kind is integer or decimal, terms add up as numeric and one
-- that is no number makes the total NaN. The first float or double turns it
-- into one; from there each term is added as arithmetic adds it to the running
-- total's term, so that term must read back: an exact one past 16,383 bytes is
-- no number, and a term that is no number or an overflow makes the result
-- unbound. A float total keeps its real: the real's shortest text, which
-- arithmetic spells, reads back as the same real.
CREATE TYPE sparql.total AS (kind text, total numeric, long boolean, sum double precision,
                             amount bigint, failed boolean);

CREATE FUNCTION sparql.total_step(walk sparql.total, term jsonb) RETURNS sparql.total
LANGUAGE plpgsql IMMUTABLE PARALLEL SAFE AS $$
DECLARE datatype text := term->>'datatype'; next text; value double precision;
BEGIN
    walk.amount := walk.amount+1;
    IF walk.failed THEN RETURN walk; END IF;
    IF walk.kind IN ('integer','decimal') AND (datatype IN ('http://www.w3.org/2001/XMLSchema#float',
                                                            'http://www.w3.org/2001/XMLSchema#double')) IS NOT TRUE THEN
        -- Shorter than 16,002 bytes otherwise.
        IF abs(walk.total)>=1e8000 OR scale(walk.total)>8000 THEN
            walk.long := walk.long OR (octet_length(sparql.format_decimal(walk.total))>16383) IS TRUE;
        END IF;
        walk.total := walk.total + coalesce(sparql.numeric(term),'NaN');
        IF datatype='http://www.w3.org/2001/XMLSchema#decimal' THEN walk.kind := 'decimal'; END IF;
        RETURN walk;
    END IF;
    next := CASE WHEN walk.kind='double' OR datatype LIKE '%#double' THEN 'double' ELSE 'float' END;
    IF walk.kind IN ('integer','decimal') THEN
        IF walk.long THEN walk.failed := true; RETURN walk; END IF;
        walk.sum := sparql.floating(sparql.number(walk.total,walk.kind),next);
    END IF;
    value := sparql.floating(term,next);
    IF walk.sum IS NULL OR value IS NULL THEN walk.failed := true; RETURN walk; END IF;
    -- Below 1e37 no sum raises, and this test is cheaper than the exact ones.
    IF abs(walk.sum)<1e37 AND abs(value)<1e37 THEN
        walk.sum := CASE next WHEN 'float' THEN walk.sum::real+value::real ELSE walk.sum+value END;
    ELSIF next='float' THEN
        value := walk.sum+value;
        IF sparql.real_raises(value) THEN walk.failed := true; ELSE walk.sum := value::real; END IF;
    ELSIF sparql.double_sum_raises(walk.sum,value) THEN
        walk.failed := true;
    ELSE
        walk.sum := walk.sum+value;
    END IF;
    walk.kind := next;
    RETURN walk;
END $$;

CREATE FUNCTION sparql.total_sum(walk sparql.total) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE PARALLEL SAFE SET extra_float_digits=3 AS $$
BEGIN
    IF walk.failed THEN RETURN NULL; END IF;
    IF walk.kind IN ('float','double') THEN
        RETURN sparql.term(sparql.format_double(CASE walk.kind WHEN 'float' THEN walk.sum::real::text::double precision
                                                               ELSE walk.sum END),
                           'literal','http://www.w3.org/2001/XMLSchema#' || walk.kind);
    END IF;
    IF walk.total='NaN' THEN RETURN NULL; END IF;
    RETURN sparql.number(walk.total,walk.kind);
END $$;

CREATE FUNCTION sparql.total_avg(walk sparql.total) RETURNS jsonb
LANGUAGE plpgsql IMMUTABLE PARALLEL SAFE SET extra_float_digits=3 AS $$
DECLARE result jsonb := sparql.total_sum(walk);
BEGIN
    IF result IS NULL OR walk.amount=0 THEN RETURN result; END IF;
    RETURN sparql.arithmetic('/',result,sparql.number(walk.amount,'integer'));
END $$;

CREATE AGGREGATE sparql.sum(jsonb) (SFUNC=sparql.total_step, STYPE=sparql.total,
    FINALFUNC=sparql.total_sum, INITCOND='(integer,0,f,,0,f)', PARALLEL=SAFE);
CREATE AGGREGATE sparql.avg(jsonb) (SFUNC=sparql.total_step, STYPE=sparql.total,
    FINALFUNC=sparql.total_avg, INITCOND='(integer,0,f,,0,f)', PARALLEL=SAFE);

-- GROUP_CONCAT's guard: over the rows string_agg reads, it counts the bytes
-- string_agg's text holds and raises 54000 once they pass its share of the
-- byte limit; false once an unbound term or a blank node makes the text
-- unbound. Its state: bytes, NULL while no value is held, each value after
-- the first adding the separator's; bound, the result.
CREATE TYPE sparql.concat_count AS (bytes bigint, bound boolean);

CREATE FUNCTION sparql.count_step(count sparql.concat_count, term jsonb, separator text, bytes bigint)
RETURNS sparql.concat_count LANGUAGE plpgsql IMMUTABLE PARALLEL SAFE AS $$
DECLARE piece text := term->>'value';
BEGIN
    IF piece IS NOT NULL THEN
        count.bytes := coalesce(count.bytes+octet_length(separator),0)+octet_length(piece);
        -- Called only to raise: a call on every row costs a fifth more.
        IF count.bytes>bytes THEN PERFORM sparql.built(count.bytes,bytes); END IF;
    END IF;
    count.bound := count.bound AND term IS NOT NULL AND term->>'type' IS DISTINCT FROM 'bnode';
    RETURN count;
END $$;

CREATE FUNCTION sparql.count_bound(count sparql.concat_count) RETURNS boolean
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT (count).bound
$$;

CREATE AGGREGATE sparql.concat_bound(jsonb, text, bigint) (SFUNC=sparql.count_step, STYPE=sparql.concat_count,
    FINALFUNC=sparql.count_bound, INITCOND='(,t)', PARALLEL=SAFE);
