-- host.sql - a mapped store for src/lib/sparql-test.f: schema sparql_test,
-- its tables, the shapes `id`, `string`, `number`, `decimal`, `instant`,
-- `date`, `time` and `boolean`, the key sets `predicates`, `bases` and `kinds`, sparql_test.store, the
-- store description, and sparql_test.keys, its keys text. Node n is the IRI urn:test:n; a number renders an
-- integral value as xsd:integer and others as canonical xsd:decimal; a
-- decimal renders every value as xsd:decimal, ending in a 0 past the point as no
-- number's term does; an instant renders
-- its value as canonical xsd:dateTime in UTC, with Z; a date renders a range
-- of one year, one month or one day as xsd:gYear, xsd:gYearMonth or xsd:date
-- without a zone; a time renders its value as xsd:time without a zone,
-- 24:00:00 included; a boolean renders its value as xsd:boolean `true` or
-- `false`. The parts `class` and `thing` of `id` hold node kinds and
-- the subjects and objects of edge and value, which are
-- never a kind.
DROP SCHEMA IF EXISTS sparql_test CASCADE;
CREATE SCHEMA sparql_test;

CREATE TABLE sparql_test.node (id bigint PRIMARY KEY, label text, kind bigint);
CREATE TABLE sparql_test.label (id bigint PRIMARY KEY, label text,
    labelled boolean GENERATED ALWAYS AS (label IS NOT NULL) STORED);
CREATE TABLE sparql_test.edge (s bigint NOT NULL, p bigint NOT NULL, o bigint NOT NULL);
CREATE TABLE sparql_test.value (s bigint NOT NULL, p bigint NOT NULL, v numeric NOT NULL);
CREATE TABLE sparql_test.note (id bigint NOT NULL, note text NOT NULL);
CREATE TABLE sparql_test.mark (s bigint NOT NULL, o bigint NOT NULL);
-- s_kind and o_kind hold the kinds of s and o.
CREATE TABLE sparql_test.fact (s bigint NOT NULL, p bigint NOT NULL, pid bigint NOT NULL,
    o bigint NOT NULL, s_kind bigint, o_kind bigint);
-- The fact source's p for its key pid.
CREATE TABLE sparql_test.predicate (pid bigint PRIMARY KEY, p bigint NOT NULL);
-- o_type holds the kind of o's node.
CREATE TABLE sparql_test.typed (s bigint NOT NULL, o_id bigint, o_text text, o_num numeric,
    o_kind bigint, o_type bigint, CHECK (num_nonnulls(o_id, o_text, o_num, o_kind) <= 1));
CREATE TABLE sparql_test.held (id bigint PRIMARY KEY, s bigint NOT NULL, p bigint NOT NULL,
    pid bigint NOT NULL, o_num numeric, o_text text, alt bigint, CHECK (num_nonnulls(o_num, o_text) <= 1));
CREATE TABLE sparql_test.event (s bigint NOT NULL, at timestamptz NOT NULL);
CREATE TABLE sparql_test.dated (s bigint NOT NULL, days daterange NOT NULL);
CREATE TABLE sparql_test.timed (s bigint NOT NULL, at time NOT NULL);
CREATE TABLE sparql_test.flagged (s bigint NOT NULL, on_hand boolean);
CREATE TABLE sparql_test.base (s bigint NOT NULL, name text NOT NULL, bid bigint NOT NULL);

CREATE FUNCTION sparql_test.id(term jsonb) RETURNS bigint
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN term->>'type'='uri' AND term->>'value' ~ '^urn:test:[1-9][0-9]{0,17}$'
                THEN substring(term->>'value' FROM 10)::bigint END
$$;

CREATE FUNCTION sparql_test.id_term(id bigint) RETURNS jsonb
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN id IS NOT NULL THEN jsonb_object(ARRAY['type','uri','value','urn:test:' || id::text]) END
$$;

-- The pair of key k and text c, and the pairs of each key of K and c.
CREATE FUNCTION sparql_test.pair_text(k bigint, c text) RETURNS text
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$ SELECT k::text || '/' || c $$;

CREATE FUNCTION sparql_test.pair_text(k bigint[], c text) RETURNS text[]
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT ARRAY(SELECT x::text || '/' || c FROM unnest(k) x)
$$;

CREATE FUNCTION sparql_test.string(term jsonb) RETURNS text
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN term->>'type'='literal' AND NOT term ? 'datatype' AND NOT term ? 'xml:lang'
                THEN term->>'value' END
$$;

CREATE FUNCTION sparql_test.string_term(value text) RETURNS jsonb
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN value IS NOT NULL THEN jsonb_object(ARRAY['type','literal','value',value]) END
$$;

-- Only the canonical lexical forms are in the shape, so `in` inverts `out`.
CREATE FUNCTION sparql_test.number(term jsonb) RETURNS numeric
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN term->>'type'='literal'
                 AND (term->>'datatype'='http://www.w3.org/2001/XMLSchema#integer'
                      AND term->>'value' ~ '^(0|-?[1-9][0-9]*)$'
                   OR term->>'datatype'='http://www.w3.org/2001/XMLSchema#decimal'
                      AND term->>'value' ~ '^-?(0|[1-9][0-9]*)\.[0-9]*[1-9]$')
                THEN (term->>'value')::numeric END
$$;

CREATE FUNCTION sparql_test.number_term(value numeric) RETURNS jsonb
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN value=trunc(value)
        THEN jsonb_object(ARRAY['type','literal','value',trunc(value)::text,
                                'datatype','http://www.w3.org/2001/XMLSchema#integer'])
        WHEN value IS NOT NULL
        THEN jsonb_object(ARRAY['type','literal','value',trim_scale(value)::text,
                                'datatype','http://www.w3.org/2001/XMLSchema#decimal']) END
$$;

-- Only the forms decimal_term writes are in the shape, so `in` inverts `out`.
CREATE FUNCTION sparql_test.decimal(term jsonb) RETURNS numeric
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN term->>'type'='literal'
                 AND term->>'datatype'='http://www.w3.org/2001/XMLSchema#decimal'
                 AND term->>'value' ~ '^(-?(0|[1-9][0-9]*)\.[0-9]*[1-9]0|-?[1-9][0-9]*\.0|0\.0)$'
                THEN (term->>'value')::numeric END
$$;

CREATE FUNCTION sparql_test.decimal_term(value numeric) RETURNS jsonb
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN value IS NOT NULL
        THEN jsonb_object(ARRAY['type','literal','value',
                                CASE WHEN value=trunc(value) THEN trunc(value)::text || '.0'
                                     ELSE trim_scale(value)::text || '0' END,
                                'datatype','http://www.w3.org/2001/XMLSchema#decimal']) END
$$;

CREATE FUNCTION sparql_test.instant_term(value timestamptz) RETURNS jsonb
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN value IS NOT NULL
        THEN jsonb_object(ARRAY['type','literal','value',
                                to_char(value AT TIME ZONE 'UTC','YYYY-MM-DD"T"HH24:MI:SS')
                                || rtrim(rtrim(to_char(value AT TIME ZONE 'UTC','.US'),'0'),'.') || 'Z',
                                'datatype','http://www.w3.org/2001/XMLSchema#dateTime']) END
$$;

-- Only the canonical lexical forms are in the shape, so `in` inverts `out`.
CREATE FUNCTION sparql_test.instant(term jsonb) RETURNS timestamptz
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN term->>'type'='literal'
                 AND term->>'datatype'='http://www.w3.org/2001/XMLSchema#dateTime'
                 AND sparql_test.instant_term(sparql.instant(term->>'value',term->>'datatype'))=term
                THEN sparql.instant(term->>'value',term->>'datatype') END
$$;

CREATE FUNCTION sparql_test.date_term(days daterange) RETURNS jsonb
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN upper(days)-lower(days)=1
                THEN jsonb_object(ARRAY['type','literal','value',to_char(lower(days),'YYYY-MM-DD'),
                                        'datatype','http://www.w3.org/2001/XMLSchema#date'])
                WHEN upper(days)=(lower(days)+interval '1 year')::date AND extract(doy FROM lower(days))=1
                THEN jsonb_object(ARRAY['type','literal','value',to_char(lower(days),'YYYY'),
                                        'datatype','http://www.w3.org/2001/XMLSchema#gYear'])
                WHEN upper(days)=(lower(days)+interval '1 month')::date AND extract(day FROM lower(days))=1
                THEN jsonb_object(ARRAY['type','literal','value',to_char(lower(days),'YYYY-MM'),
                                        'datatype','http://www.w3.org/2001/XMLSchema#gYearMonth']) END
$$;

-- The range a date's text names, NULL for text that names none.
CREATE FUNCTION sparql_test.date_days(value text) RETURNS daterange
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN value ~ '^[0-9]{4}$' AND pg_input_is_valid(value || '-01-01','date')
                THEN daterange((value || '-01-01')::date,((value || '-01-01')::date+interval '1 year')::date)
                WHEN value ~ '^[0-9]{4}-[0-9]{2}$' AND pg_input_is_valid(value || '-01','date')
                THEN daterange((value || '-01')::date,((value || '-01')::date+interval '1 month')::date)
                WHEN value ~ '^[0-9]{4}-[0-9]{2}-[0-9]{2}$' AND pg_input_is_valid(value,'date')
                THEN daterange(value::date,value::date+1) END
$$;

-- Only the forms date_term writes are in the shape, so `in` inverts `out`.
CREATE FUNCTION sparql_test.date(term jsonb) RETURNS daterange
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN sparql_test.date_term(sparql_test.date_days(term->>'value'))=term
                THEN sparql_test.date_days(term->>'value') END
$$;

CREATE FUNCTION sparql_test.day(days daterange) RETURNS date
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN upper(days)-lower(days)=1 THEN lower(days) END
$$;

CREATE FUNCTION sparql_test.time_term(value time) RETURNS jsonb
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN value IS NOT NULL
        THEN jsonb_object(ARRAY['type','literal','value',
                                to_char(value,'HH24:MI:SS') || rtrim(rtrim(to_char(value,'.US'),'0'),'.'),
                                'datatype','http://www.w3.org/2001/XMLSchema#time']) END
$$;

-- Only the forms time_term writes are in the shape, so `in` inverts `out`.
CREATE FUNCTION sparql_test.time(term jsonb) RETURNS time
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN term->>'type'='literal'
                 AND term->>'datatype'='http://www.w3.org/2001/XMLSchema#time'
                 AND sparql_test.time_term(sparql.time_of_day(term->>'value',term->>'datatype'))=term
                THEN sparql.time_of_day(term->>'value',term->>'datatype') END
$$;

-- Only `true` and `false`, the forms sparql.boolean writes, are in the
-- shape, so `in` inverts `out`.
CREATE FUNCTION sparql_test.flag(term jsonb) RETURNS boolean
LANGUAGE sql IMMUTABLE PARALLEL SAFE AS $$
    SELECT CASE WHEN term->>'type'='literal'
                 AND term->>'datatype'='http://www.w3.org/2001/XMLSchema#boolean'
                 AND term->>'value' IN ('true','false')
                THEN term->>'value'='true' END
$$;

CREATE FUNCTION sparql_test.store(bytes bigint DEFAULT 1048576) RETURNS jsonb
LANGUAGE sql IMMUTABLE STRICT AS $$
SELECT jsonb_build_object('bytes',bytes) || $store${
  "shapes": {
    "id": {"in": "sparql_test.id", "out": "sparql_test.id_term", "holds": "uri",
           "type": "bigint"},
    "class": {"within": "id"},
    "thing": {"within": "id"},
    "string": {"in": "sparql_test.string", "out": "sparql_test.string_term",
               "holds": ["http://www.w3.org/2001/XMLSchema#string"], "type": "text"},
    "number": {"in": "sparql_test.number", "out": "sparql_test.number_term",
               "holds": ["http://www.w3.org/2001/XMLSchema#integer",
                         "http://www.w3.org/2001/XMLSchema#decimal"],
               "type": "numeric"},
    "decimal": {"in": "sparql_test.decimal", "out": "sparql_test.decimal_term",
                "holds": ["http://www.w3.org/2001/XMLSchema#decimal"], "type": "numeric"},
    "instant": {"in": "sparql_test.instant", "out": "sparql_test.instant_term",
                "holds": ["http://www.w3.org/2001/XMLSchema#dateTime"], "type": "timestamptz"},
    "date": {"in": "sparql_test.date", "out": "sparql_test.date_term",
             "holds": ["http://www.w3.org/2001/XMLSchema#gYear",
                       "http://www.w3.org/2001/XMLSchema#gYearMonth",
                       "http://www.w3.org/2001/XMLSchema#date"],
             "day": "sparql_test.day"},
    "time": {"in": "sparql_test.time", "out": "sparql_test.time_term",
             "holds": ["http://www.w3.org/2001/XMLSchema#time"], "type": "time"},
    "boolean": {"in": "sparql_test.flag", "out": "sparql.boolean",
                "holds": ["http://www.w3.org/2001/XMLSchema#boolean"], "type": "boolean"}},
  "keys": {"predicates": "bigint[]", "bases": "bigint[]", "kinds": "bigint[]"},
  "sources": [
    {"from": "sparql_test.node", "graph": null,
     "s": {"col": "id", "shape": "id", "unique": true, "indexed": true},
     "p": {"term": {"type": "uri", "value": "http://www.w3.org/2000/01/rdf-schema#label"}},
     "o": {"col": "label", "shape": "string", "indexed": true}},
    {"from": "sparql_test.node", "graph": null,
     "s": {"col": "id", "shape": "id", "unique": true, "indexed": true},
     "p": {"term": {"type": "uri", "value": "http://www.w3.org/1999/02/22-rdf-syntax-ns#type"}},
     "o": {"col": "kind", "shape": "class", "indexed": true}},
    {"from": "sparql_test.edge", "graph": null,
     "s": {"col": "s", "shape": "thing", "indexed": true},
     "p": {"col": "p", "shape": "id", "indexed": true},
     "o": {"col": "o", "shape": "thing", "indexed": true}},
    {"from": "sparql_test.value", "graph": null,
     "s": {"col": "s", "shape": "thing", "indexed": true},
     "p": {"col": "p", "shape": "id", "indexed": true},
     "o": {"col": "v", "shape": "number", "indexed": true}},
    {"from": "sparql_test.note", "graph": {"type": "uri", "value": "urn:test:notes"},
     "s": {"col": "id", "shape": "id", "indexed": true},
     "p": {"term": {"type": "uri", "value": "http://www.w3.org/2000/01/rdf-schema#comment"}},
     "o": {"col": "note", "shape": "string", "digest": "md5", "indexed": true}},
    {"from": "sparql_test.mark", "graph": {"type": "uri", "value": "urn:test:7"},
     "s": {"col": "s", "shape": "id", "indexed": true},
     "p": {"term": {"type": "uri", "value": "urn:test:23"}},
     "o": {"col": "o", "shape": "id", "indexed": true}},
    {"from": "sparql_test.fact", "graph": null,
     "s": {"col": "s", "shape": "id", "indexed": true},
     "p": {"col": "p", "shape": "id", "key": {"col": "pid", "set": "predicates"}, "indexed": true},
     "o": {"col": "o", "shape": "id", "indexed": true}},
    {"from": "sparql_test.typed", "graph": null,
     "s": {"col": "s", "shape": "id", "indexed": true},
     "p": {"term": {"type": "uri", "value": "urn:test:80"}},
     "o": {"cols": [{"col": "o_id", "shape": "thing", "indexed": true},
                    {"col": "o_text", "shape": "string", "digest": "md5", "indexed": true},
                    {"col": "o_num", "shape": "number", "indexed": true},
                    {"col": "o_kind", "shape": "class", "indexed": true}]}},
    {"from": "sparql_test.base", "graph": null,
     "s": {"col": "s", "shape": "id", "indexed": true},
     "p": {"term": {"type": "uri", "value": "urn:test:85"}},
     "o": {"col": "name", "shape": "string", "key": {"col": "bid", "set": "bases"}, "indexed": true}}]}$store$::jsonb
$$;

CREATE FUNCTION sparql_test.keys() RETURNS jsonb
LANGUAGE sql IMMUTABLE AS $$
SELECT $keys${
  "predicates": {"urn:test:70": "{700,701}", "urn:test:71": "{710}"},
  "bases": {"sap": "{850}", "erp": "{851}"},
  "kinds": {"urn:test:10": "{10}", "urn:test:11": "{11}", "urn:test:12": "{12}"}}$keys$::jsonb
$$;

-- Nodes 1-4 are machines and parts, 10 and 11 their classes; node 5 has no
-- label; nodes 40-43, of class 12, have labels that order by code point.
-- Predicates: 20 part of, 21 next to, 22 same as, 23 marked, 25 the cycle
-- 50, 51, 52, 26 the chain 60, 61, 62, 30 weight, 31 count, 70 and 71 the
-- facts among 40-43, keyed 700 and 701 for 70 and 710 for 71, 80 the typed
-- objects of 40-43, a node, a label, a weight and a class the graph holds
-- already, and a row of 43's with none; 81 a number, 82 a text, 83 both and
-- 84 neither declared, the predicates of statements 801-808 about 40-43,
-- keyed 810, 820, 830 and 831, and 840; 85 the base of 44-46, a plain
-- string, keyed 850 for "sap" and 851 for "erp". The events of 2-5 and 9-12
-- are whole seconds, fractions, years 1 and 9999, and of 2, 5 and 9 one
-- instant written from UTC, +02:00 and -05:00. The dates of 2-5 and 9-13 are
-- days around 2020-06-01, which 2 and 3 share, its month and year, and the
-- days and years at the ends of years 1 and 9999. The flags of 1, 2 and
-- 6 are true, false and true, and 3's is NULL. The named graphs are
-- urn:test:notes and urn:test:7, a node's IRI, so an id column can hold its
-- name. sparql_test.label holds each node's label.
INSERT INTO sparql_test.node VALUES
    (1,'Lathe',10),(2,'Mill',10),(3,'Spindle',11),(4,'Bolt',11),(5,NULL,11),
    (10,'Machine',NULL),(11,'Part',NULL),(20,'part of',NULL),(30,'weight',NULL),
    (40,'b',12),(41,'B',12),(42,'a',12),(43,'é',12);
INSERT INTO sparql_test.label (id, label) SELECT id, label FROM sparql_test.node;
INSERT INTO sparql_test.edge VALUES (3,20,1),(4,20,2),(5,20,1),(1,21,2),(4,22,4),
    (50,25,51),(51,25,52),(52,25,50),(60,26,61),(61,26,62);
INSERT INTO sparql_test.value VALUES (1,30,1200),(2,30,950.5),(3,30,12),(4,30,0.25),(1,31,2);
INSERT INTO sparql_test.note VALUES (1,'oiled'),(3,'worn');
INSERT INTO sparql_test.mark VALUES (1,7),(2,8);
INSERT INTO sparql_test.fact VALUES (40,70,700,41),(42,70,701,43),(43,71,710,40);
UPDATE sparql_test.fact f SET s_kind = (SELECT kind FROM sparql_test.node WHERE id = f.s),
    o_kind = (SELECT kind FROM sparql_test.node WHERE id = f.o);
-- The facts, ok where the subject is of none of the kinds and mark is '{}': one
-- literal text serves arguments of two types.
CREATE FUNCTION sparql_test.fact_rows(kinds bigint[], mark text)
RETURNS TABLE (s bigint, p bigint, pid bigint, o bigint, ok boolean) LANGUAGE sql STABLE AS $$
SELECT f.s, f.p, f.pid, f.o, f.s_kind <> ALL (kinds) AND mark = '{}' FROM sparql_test.fact f
$$;
INSERT INTO sparql_test.predicate VALUES (700,70),(701,70),(710,71);
INSERT INTO sparql_test.typed VALUES (40,1,NULL,NULL,NULL),(41,NULL,'a',NULL,NULL),
    (42,NULL,NULL,0.25,NULL),(43,NULL,NULL,NULL,10),(43,NULL,NULL,NULL,NULL);
UPDATE sparql_test.typed t SET o_type = (SELECT kind FROM sparql_test.node
    WHERE id = coalesce(t.o_id, t.o_kind));
INSERT INTO sparql_test.held (id, s, p, pid, o_num, o_text) VALUES (801,40,81,810,3,NULL),(802,41,81,810,4.5,NULL),
    (803,40,82,820,NULL,'b'),(804,41,82,820,NULL,'a'),(805,40,83,830,7,NULL),
    (806,41,83,831,NULL,'c'),(807,42,84,840,2,NULL),(808,43,84,840,NULL,'d');
INSERT INTO sparql_test.event VALUES (2,'2020-06-01T12:00:00Z'),(3,'2020-06-01T12:00:00.5Z'),
    (4,'2020-06-01T12:00:00.123456Z'),(5,'2020-06-01T14:00:00+02:00'),(9,'2020-06-01T07:00:00-05:00'),
    (10,'0001-01-01T00:00:00Z'),(11,'9999-12-31T23:59:59.999999Z'),(12,'2020-06-01T10:30:00Z');
INSERT INTO sparql_test.dated SELECT s,daterange(first,(first+span)::date) FROM (VALUES
    (2,date '2020-06-01',interval '1 day'),(3,date '2020-06-01',interval '1 day'),
    (4,date '2020-05-31',interval '1 day'),(5,date '2020-06-02',interval '1 day'),
    (9,date '2020-06-01',interval '1 month'),(10,date '2020-01-01',interval '1 year'),
    (11,date '0001-01-01',interval '1 day'),(12,date '9999-12-31',interval '1 day'),
    (13,date '0001-01-01',interval '1 year'),(13,date '9999-01-01',interval '1 year')) t(s,first,span);
INSERT INTO sparql_test.timed VALUES (2,'00:00:00'),(3,'06:00:00'),(4,'07:00:00'),
    (5,'08:00:00.5'),(9,'23:59:59'),(10,'24:00:00');
INSERT INTO sparql_test.flagged VALUES (1,true),(2,false),(3,NULL),(6,true);
INSERT INTO sparql_test.base VALUES (44,'sap',850),(45,'erp',851),(46,'sap',850);
