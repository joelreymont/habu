-- Expression results and errors through PostgreSQL, in the compiler's RDF terms.
BEGIN;
DO $$
DECLARE
    x text := 'http://www.w3.org/2001/XMLSchema#';
    one jsonb := sparql.term('1','literal',x || 'integer');
    max_bytes constant bigint := 1048576;
    decimal jsonb := sparql.term('1.0','literal',x || 'decimal');
    nan jsonb := sparql.term('NaN','literal',x || 'double');
    float_digits text := current_setting('extra_float_digits');
BEGIN
    IF sparql.equal(one,decimal) IS DISTINCT FROM true THEN RAISE EXCEPTION 'numeric equality'; END IF;
    IF sparql.normalize(one)=sparql.normalize(decimal) THEN RAISE EXCEPTION 'term identity'; END IF;
    IF sparql.equal(sparql.term('16777217','literal',x || 'integer'),
            sparql.term('16777216','literal',x || 'float')) IS DISTINCT FROM true
       OR sparql.equal(sparql.term('0.1','literal',x || 'float'),
            sparql.term('0.10000000149011612','literal',x || 'double')) IS DISTINCT FROM true
       THEN RAISE EXCEPTION 'numeric operand promotion'; END IF;
    IF sparql.arithmetic('+',sparql.term('16777217','literal',x || 'integer'),
            sparql.term('-16777216','literal',x || 'float')) IS DISTINCT FROM sparql.number(0,'float')
       THEN RAISE EXCEPTION 'floating arithmetic promotes operands'; END IF;
    IF sparql.arithmetic('+',sparql.term('0.1','literal',x || 'double'),
            sparql.term('0.2','literal',x || 'double')) IS DISTINCT FROM sparql.number(0.30000000000000004,'double')
       OR sparql.arithmetic('+',sparql.term('0.1','literal',x || 'decimal'),
            sparql.term('0.2','literal',x || 'decimal')) IS DISTINCT FROM sparql.number(0.3,'decimal')
       THEN RAISE EXCEPTION 'floating and decimal arithmetic'; END IF;
    IF sparql.isnumeric(sparql.term('1','literal',
            'integerhttp://www.w3.org/2001/XMLSchema#')) IS DISTINCT FROM false
       THEN RAISE EXCEPTION 'numeric datatype identity'; END IF;
    IF EXISTS (SELECT FROM (SELECT sparql.term('-1','literal',x || 'negativeInteger')) v(term)
        CROSS JOIN LATERAL (VALUES (sparql.abs(term)),(sparql.ceil(term)),(sparql.floor(term)),(sparql.round(term))) f(result)
        WHERE result->>'datatype' IS DISTINCT FROM x || 'integer') THEN RAISE EXCEPTION 'numeric function result type'; END IF;
    IF EXISTS (SELECT FROM (VALUES ('float'),('double')) d(kind) CROSS JOIN (VALUES
        ('+','INF','-INF','NaN'),('+','INF','1','INF'),('-','-INF','1','-INF'),
        ('*','0','INF','NaN'),('/','1','0','INF'),('/','-1','0','-INF'),
        ('/','0','0','NaN'),('/','INF','INF','NaN'),('+','NaN','1','NaN'),('/','1','INF','0')) v(op,a,b,expected)
        WHERE sparql.arithmetic(op,sparql.term(a,'literal',x || kind),
              sparql.term(b,'literal',x || kind)) IS DISTINCT FROM sparql.term(expected,'literal',x || kind))
       THEN RAISE EXCEPTION 'floating nonfinite arithmetic'; END IF;
    IF EXISTS (SELECT FROM (VALUES ('float'),('double')) d(kind) CROSS JOIN (VALUES
        ('1','-INF'),('-1','INF'),('0','NaN')) v(a,expected)
        WHERE sparql.arithmetic('/',sparql.term(a,'literal',x || kind),
              sparql.term('-0','literal',x || kind)) IS DISTINCT FROM sparql.term(expected,'literal',x || kind))
       THEN RAISE EXCEPTION 'division by negative zero'; END IF;
    IF EXISTS (SELECT FROM (VALUES ('float'),('double')) d(kind)
        WHERE sparql.arithmetic('/',sparql.term('1','literal',x || kind),
              sparql.arithmetic('/',sparql.term('0','literal',x || kind),
                  sparql.term('-1','literal',x || kind)))
              IS DISTINCT FROM sparql.term('-INF','literal',x || kind))
       THEN RAISE EXCEPTION 'computed negative zero survives'; END IF;
    PERFORM set_config('extra_float_digits','-3',true);
    IF sparql.numeric(sparql.term('0.1','literal',x || 'float')) IS DISTINCT FROM 0.10000000149011612
       OR sparql.arithmetic('+',sparql.term('0.1','literal',x || 'double'),
              sparql.term('0.2','literal',x || 'double'))
              IS DISTINCT FROM sparql.term('0.30000000000000004','literal',x || 'double')
       OR sparql.cast(x || 'double',sparql.term('0.1','literal',x || 'float'))
              IS DISTINCT FROM sparql.term('0.10000000149011612','literal',x || 'double')
       THEN RAISE EXCEPTION 'floating precision is session independent'; END IF;
    PERFORM set_config('extra_float_digits',float_digits,true);
    IF sparql.relation('<',nan,one) IS DISTINCT FROM false THEN RAISE EXCEPTION 'NaN comparison'; END IF;
    IF sparql.equal(nan,nan) IS DISTINCT FROM false THEN RAISE EXCEPTION 'NaN equality'; END IF;
    IF sparql.ebv(sparql.term('','literal')) IS DISTINCT FROM false THEN RAISE EXCEPTION 'empty string EBV'; END IF;
    IF sparql.ebv(sparql.term('bad','literal',x || 'integer')) IS DISTINCT FROM false THEN RAISE EXCEPTION 'invalid numeric EBV'; END IF;
    IF sparql.arithmetic('/',one,sparql.term('0','literal',x || 'integer')) IS NOT NULL THEN RAISE EXCEPTION 'zero division'; END IF;
    IF sparql.arithmetic('/',one,one)->>'datatype' IS DISTINCT FROM x || 'decimal' THEN RAISE EXCEPTION 'integer division promotion'; END IF;
    IF EXISTS (SELECT FROM (VALUES
            (sparql.term('b0','bnode'),sparql.term('urn:x','uri')),(sparql.term('urn:x','uri'),one),
            (one,sparql.term('10','literal',x || 'integer')),(sparql.term('B'),sparql.term('a')),
            (sparql.term('a'),sparql.term('b')),(sparql.term('b'),sparql.term('é'))) v(low,high)
        WHERE sparql.order(low)>=sparql.order(high))
       THEN RAISE EXCEPTION 'ordering: blank, IRI, literal; numbers by value; code points'; END IF;
    IF sparql.strlang(sparql.term('hello'),sparql.term('EN'))->>'xml:lang' IS DISTINCT FROM 'en' THEN RAISE EXCEPTION 'language normalization'; END IF;
    IF sparql.abs(sparql.term('-2.5','literal',x || 'decimal'))->>'value' IS DISTINCT FROM '2.5' THEN RAISE EXCEPTION 'ABS'; END IF;
    IF sparql.substr(sparql.term('AéB'),sparql.term('2','literal',x || 'integer'),one)->>'value' IS DISTINCT FROM 'é' THEN RAISE EXCEPTION 'Unicode substring'; END IF;
    IF sparql.regex(sparql.term(E'A\nB'),sparql.term('A.B')) IS DISTINCT FROM false THEN RAISE EXCEPTION 'regex default newline'; END IF;
    IF sparql.regex(sparql.term(E'A\nB'),sparql.term('A.B'),sparql.term('s')) IS DISTINCT FROM true THEN RAISE EXCEPTION 'regex dotall'; END IF;
    IF EXISTS (SELECT FROM (VALUES
        (E'A\nB','A[^C]B','',true),(E'A\nB','^B','m',true),
        ('A.B',E'A\\.B','',true),('A.B','A[.]B','',true),
        ('a?+*.{}()[]c','a?+*.{}()[]C','iq',true),
        ('a # b','a # b','qx',true),('a#b','a # b','x',true),
        ('a b',E'a\\ sb','x',true),('ab','a[ ]b','x',false),
        (E'\n\r\t\\|.?*+(){}-[]^$',E'\\n\\r\\t\\\\\\|\\.\\?\\*\\+\\(\\)\\{\\}\\-\\[\\]\\^\\$','',true),
        ('aa',E'^(a)\\1$','',true),('a1-',E'^[\\w\\-]+[^\\s[:alpha:]]$','',true),('a',E'a\\','',NULL),
        ('b','a+?|b','',true),('ya','(x|y)a+?','',true),
        ('\p','^[\\p]+$','',true),('(i','^\(?i$','',true),('a bc','^a[ ]b c$','x',true),
        ('[\]a','^\[\ \\] \ w$','x',true),('aa','^a {2} ?$','x',true)
      ) t(value,pattern,flags,expected)
      WHERE sparql.regex(sparql.term(value),
          sparql.term(pattern),sparql.term(flags)) IS DISTINCT FROM expected)
      THEN RAISE EXCEPTION 'regex flags and character classes'; END IF;
    IF EXISTS (SELECT FROM
          (SELECT '(^|\W)(' || string_agg(w,'|') || ')(\W|$)' list,upper(min(w)) word
             FROM (SELECT chr(97+n%26)||chr(97+n*7%26)||chr(97+n/26%26)||chr(97+n*3%26) w
                     FROM generate_series(1,300) n) words) l,
          (SELECT left(repeat('the quick brown fox jumps over the lazy dog ',7),300) phrase) p,
          LATERAL (VALUES ('say ' || word || '.',list,'i',true),('say ' || word || 'x',list,'i',false),
              ('on 2024-05-01',E'\\d{4}-\\d{2}','',true),('on 24-05',E'\\d{4}-\\d{2}','',false),
              (upper(phrase),phrase,'i',true),(upper(phrase),phrase,'',false),
              ('a word.',E'(^|\\W)word(\\W|$)','',true),('swordfish',E'(^|\\W)word(\\W|$)','',false),
              ('x a',E'(^|\\W)+a','',true),('xa',E'(^|\\W)+a','',false),('b','(a$)?','',true)
          ) t(value,pattern,flags,expected)
        WHERE sparql.regex(sparql.term(value),sparql.term(pattern),sparql.term(flags)) IS DISTINCT FROM expected)
      THEN RAISE EXCEPTION 'patterns a person writes stay within the matcher limit'; END IF;
    IF sparql.replace(max_bytes,sparql.term('a.b'),sparql.term('.'),
            sparql.term(E'$1\\'),sparql.term('q'))->>'value' IS DISTINCT FROM E'a$1\\b'
       THEN RAISE EXCEPTION 'quoted replacement'; END IF;
    -- The test cluster's locale is C, whose classes and case are ASCII.
    IF sparql.regex(sparql.term('É'),sparql.term(E'^\\w$')) IS DISTINCT FROM true
       OR sparql.regex(sparql.term('É'),sparql.term('é'),sparql.term('i')) IS DISTINCT FROM true
       OR sparql.replace(max_bytes,sparql.term('É'),sparql.term('é'),sparql.term('e'),sparql.term('i'))->>'value'
          IS DISTINCT FROM 'e'
       THEN RAISE EXCEPTION 'regex classes and case are Unicode'; END IF;
    IF sparql.regex_operand('warrant(y|ies)','i') IS DISTINCT FROM '(?si)warrant(y|ies)'
       OR sparql.regex_operand('(a)b*?c+\1','') IS DISTINCT FROM '(?s)(a)b*c+\1'
       OR sparql.regex_operand('a','z') IS NOT NULL OR sparql.regex_operand('[z-a]','') IS NOT NULL
       THEN RAISE EXCEPTION 'regex operand'; END IF;
    BEGIN
        PERFORM sparql.regex_operand('\p{L}','');
        RAISE EXCEPTION 'regex operand of a pattern past PostgreSQL';
    EXCEPTION WHEN feature_not_supported THEN NULL;
    END;
    IF EXISTS (SELECT FROM (VALUES ('[$0]','L[a]the'),('<$2$1$3>','L<ta>he'),(E'\\$','L$the'),(E'\\$1','L$1the'),
            (E'\\\\',E'L\\the'),(E'\\\\$1',E'L\\athe'),('&','L&the'),('$x',NULL),('$',NULL),(E'\\1',NULL),(E'\\',NULL)
          ) t(replacement,expected)
          WHERE sparql.replace(max_bytes,sparql.term('Lathe'),
              sparql.term(CASE WHEN replacement LIKE '%$2%' THEN '(a)(t)' ELSE '(a)' END),
              sparql.term(replacement))->>'value' IS DISTINCT FROM expected)
       THEN RAISE EXCEPTION 'replacement'; END IF;
    -- A pattern PostgreSQL compiles only without its captures.
    IF sparql.replace(max_bytes,sparql.term('a'),sparql.term('[^\w\W](abcdefgh(?:.?){255}(?:.?){255}(?:.?){200})'),
            sparql.term('x'))->>'value' IS DISTINCT FROM 'a'
       THEN RAISE EXCEPTION 'replacement that names no group'; END IF;
    BEGIN
        PERFORM sparql.replace(max_bytes,sparql.term('a'),sparql.term('[^\w\W](abcdefgh(?:.?){255}(?:.?){255}(?:.?){200})'),
            sparql.term('$1'));
        RAISE EXCEPTION 'replacement that names a group';
    EXCEPTION WHEN feature_not_supported THEN
        IF strpos(SQLERRM,'PostgreSQL can compile, found `[^\w\W](abcdefgh')=0
           THEN RAISE EXCEPTION 'regex message: %',SQLERRM; END IF;
    END;
    IF EXISTS (SELECT FROM unnest(ARRAY['''([^'']*)''','''([a-z]{2}.*?)''']) pattern
          WHERE sparql.replace(max_bytes,sparql.term('say ''hi'' and ''bye'''),sparql.term(pattern),
              sparql.term('<$1>'))->>'value' IS DISTINCT FROM 'say <hi> and <bye>')
       THEN RAISE EXCEPTION 'replacement by quantifiers of one kind'; END IF;
    IF (SELECT sparql.replace(max_bytes,sparql.term('say AABA.'),
              sparql.term('(^|\W)(' || string_agg(w,'|') || ')(\W|$)'),sparql.term('$1[$2]$3'),sparql.term('i'))->>'value'
          FROM (SELECT chr(97+n%26)||chr(97+n*7%26)||chr(97+n/26%26)||chr(97+n*3%26) w
                  FROM generate_series(1,100) n) words) IS DISTINCT FROM 'say [AABA].'
       THEN RAISE EXCEPTION 'replacement over a list of words'; END IF;
    IF sparql.encode_for_uri(max_bytes,sparql.term('é /'))->>'value' IS DISTINCT FROM '%C3%A9%20%2F' THEN RAISE EXCEPTION 'URI UTF8'; END IF;
    IF sparql.timezone(sparql.term('2026-11-13T10:20:30+02:30','literal',x || 'dateTime'))->>'value' IS DISTINCT FROM 'PT2H30M' THEN RAISE EXCEPTION 'timezone'; END IF;
    IF sparql.sha256(sparql.term('abc'))->>'value' IS DISTINCT FROM 'ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad' THEN RAISE EXCEPTION 'SHA256'; END IF;
    IF sparql.year(sparql.term('2024-01-01T00:00:00Z')) IS NOT NULL
       OR sparql.substr(sparql.term('abcd'),one,sparql.term('invalid')) IS NOT NULL
       OR sparql.substr(sparql.term('abcd'),decimal) IS NOT NULL
       OR sparql.regex(sparql.term('a'),sparql.term('a'),one) IS NOT NULL
       OR sparql.replace(max_bytes,sparql.term('a'),sparql.term(''),sparql.term('-')) IS NOT NULL
       OR sparql.sha256('{"type":"literal","value":"a","xml:lang":"en"}'::jsonb) IS NOT NULL
       THEN RAISE EXCEPTION 'function argument and pattern errors'; END IF;
    IF EXISTS (SELECT FROM (VALUES ('date','2025-03-14',2025,3,14),('date','2024-02-29Z',2024,2,29),
            ('date','2025-12-31-05:00',2025,12,31),('date','12345-06-07+14:00',12345,6,7),
            ('date','-0044-03-15',-44,3,15),('date','-0400-02-29',-400,2,29),
            ('gYearMonth','2025-07',2025,7,NULL),('gYearMonth','-0001-12Z',-1,12,NULL),
            ('gYear','2025',2025,NULL,NULL),('gYear','-0500',-500,NULL,NULL),('gYear','0000',0,NULL,NULL),
            ('dateTime','2025-12-31T24:00:00Z',2026,1,1),
            ('date','2025-02-29',NULL,NULL,NULL),('date','-0100-02-29',NULL,NULL,NULL),
            ('date','2025-13-01',NULL,NULL,NULL),('gYearMonth','2025-00',NULL,NULL,NULL),
            ('gYear','02025',NULL,NULL,NULL),('gYear','25',NULL,NULL,NULL),
            ('time','10:00:00',NULL,NULL,NULL),('gMonthDay','--03-14',NULL,NULL,NULL),
            ('gMonth','--03',NULL,NULL,NULL),('gDay','---14',NULL,NULL,NULL),
            ('string','2025-03-14',NULL,NULL,NULL),('gYear',repeat('9',131073),NULL,NULL,NULL),
            ('dateTime',repeat('9',131073) || '-01-01T00:00:00Z',NULL,NULL,NULL),
            ('date','2025-04-31',NULL,NULL,NULL),('date','2025-03-14+14:01',NULL,NULL,NULL)) v(kind,value,y,m,d)
          CROSS JOIN LATERAL (SELECT sparql.term(value,'literal',x || kind) AS term) a
          WHERE sparql.year(term) IS DISTINCT FROM sparql.term(y::text,'literal',x || 'integer')
             OR sparql.month(term) IS DISTINCT FROM sparql.term(m::text,'literal',x || 'integer')
             OR sparql.day(term) IS DISTINCT FROM sparql.term(d::text,'literal',x || 'integer'))
       THEN RAISE EXCEPTION 'year, month and day of dates and Gregorian years'; END IF;
    IF EXISTS (SELECT FROM (VALUES ('float'),('double')) d(kind)
         CROSS JOIN (VALUES ('u+','-0','-INF'),('u-','0','-INF'),('u-','-0','INF')) v(op,lexical,expected)
         WHERE sparql.arithmetic('/',one,sparql.arithmetic(op,NULL,
               sparql.term(lexical,'literal',x || kind)))->>'value' IS DISTINCT FROM expected)
       THEN RAISE EXCEPTION 'unary floating zero retains IEEE sign'; END IF;
    IF sparql.boolean(NULL) IS NOT NULL OR sparql.boolean(false)->>'value' IS DISTINCT FROM 'false' THEN RAISE EXCEPTION 'boolean error/value distinction'; END IF;
    IF sparql.in(one,ARRAY[sparql.term('error'),decimal]) IS DISTINCT FROM true
       OR sparql.in(one,ARRAY[sparql.term('error')]) IS NOT NULL THEN RAISE EXCEPTION 'IN errors'; END IF;
    IF (SELECT sparql.min(t) FROM unnest(ARRAY[decimal,sparql.term('2','literal',x || 'integer')]) t) IS DISTINCT FROM decimal
       THEN RAISE EXCEPTION 'selected aggregate term'; END IF;
    IF EXISTS (SELECT FROM (VALUES ('+001','integer'),('1.00','decimal'),('1.0e+2','double'),('-0','float')) v(lexical,kind)
        WHERE sparql.normalize(sparql.term(lexical,'literal',x || kind))->>'value' IS DISTINCT FROM lexical)
       OR EXISTS (SELECT FROM (VALUES ('+001','integer'),('1.00','decimal'),('1.0e+2','double'),('-0','float')) v(lexical,kind)
          CROSS JOIN LATERAL (SELECT sparql.term(lexical,'literal',x || kind) AS term) i
          CROSS JOIN LATERAL (SELECT sparql.min(t) AS lo,sparql.max(t) AS hi
                                FROM (VALUES (i.term)) s(t)) f
        WHERE lo IS DISTINCT FROM i.term OR hi IS DISTINCT FROM i.term)
       THEN RAISE EXCEPTION 'input and selected aggregate lexical forms'; END IF;
    IF (SELECT sparql.min(t) FROM unnest(ARRAY[sparql.term('0.1','literal',x || 'float'),
            sparql.term('0.1000000001','literal',x || 'double')]) t)
            IS DISTINCT FROM sparql.term('0.1000000001','literal',x || 'double')
       OR (SELECT sparql.max(t) FROM unnest(ARRAY[sparql.term('0.1','literal',x || 'float'),
            sparql.term('0.1000000001','literal',x || 'double')]) t)
            IS DISTINCT FROM sparql.term('0.1','literal',x || 'float')
       THEN RAISE EXCEPTION 'mixed floating extrema retain original terms'; END IF;
    IF EXISTS (SELECT FROM (SELECT sparql.sum(t) AS total,sparql.avg(t) AS average
                              FROM unnest(ARRAY[sparql.term('16777217','literal',x || 'integer'),
                                                sparql.term('-16777216','literal',x || 'float')]) t) f
        WHERE total IS DISTINCT FROM sparql.term('0','literal',x || 'float')
           OR average IS DISTINCT FROM sparql.term('0','literal',x || 'float'))
       THEN RAISE EXCEPTION 'aggregate operand promotion'; END IF;
    IF (SELECT sparql.avg(t) FROM unnest(ARRAY[one,sparql.number(2,'integer'),
            sparql.number(3,'integer'),sparql.number(4,'integer')]) t)
            IS DISTINCT FROM sparql.term('2.5','literal',x || 'decimal')
       THEN RAISE EXCEPTION 'computed decimal scale'; END IF;
    IF (SELECT sparql.sum(t) FROM unnest(ARRAY[one,sparql.term('error')]) t) IS NOT NULL THEN RAISE EXCEPTION 'SUM type error'; END IF;
    IF EXISTS (SELECT FROM (SELECT sparql.sum(t) AS total,sparql.avg(t) AS average FROM unnest(ARRAY[]::jsonb[]) t) f
        WHERE total IS DISTINCT FROM sparql.term('0','literal',x || 'integer')
           OR average IS DISTINCT FROM sparql.term('0','literal',x || 'integer'))
       THEN RAISE EXCEPTION 'empty numeric aggregate'; END IF;
    -- W3C SPARQL 1.1 aggregates/agg-numeric2.ttl and the queries of
    -- agg-sum-02 and agg-avg-02 (whose HAVING retains averages <= 2.0).
    IF EXISTS (WITH input(subject,lexical,kind) AS (VALUES
            ('ints','1','integer'),('ints','2','integer'),('ints','3','integer'),
            ('decimals','1.0','decimal'),('decimals','2.2','decimal'),('decimals','3.5','decimal'),
            ('doubles','1.0E2','double'),('doubles','2.0E3','double'),('doubles','3.0E4','double'),
            ('mixed1','1','integer'),('mixed1','2.2','decimal'),
            ('mixed2','2E-1','double'),('mixed2','0.2','decimal')),
        actual AS (SELECT subject,
            sparql.sum(sparql.term(lexical,'literal',x || kind)) AS total,
            sparql.avg(sparql.term(lexical,'literal',x || kind)) AS average
            FROM input GROUP BY subject),
        expected(subject,total,total_kind,average,average_kind) AS (VALUES
            ('ints','6','integer','2','decimal'),('decimals','6.7','decimal',NULL,NULL),
            ('doubles','32100','double',NULL,NULL),('mixed1','3.2','decimal','1.6','decimal'),
            ('mixed2','0.4','double','0.2','double'))
        SELECT FROM actual a JOIN expected e USING(subject)
        WHERE a.total IS DISTINCT FROM sparql.term(e.total,'literal',x || e.total_kind)
           OR CASE WHEN sparql.relation('<=',a.average,sparql.term('2.0','literal',x || 'decimal'))
                   THEN a.average END IS DISTINCT FROM sparql.term(e.average,'literal',x || e.average_kind))
       THEN RAISE EXCEPTION 'W3C grouped SUM and AVG result terms'; END IF;
    IF EXISTS (SELECT FROM (VALUES ('float'),('double')) d(kind) CROSS JOIN (VALUES ('NaN'),('INF'),('-INF')) v(lexical)
        CROSS JOIN LATERAL (SELECT sparql.term(lexical,'literal',x || kind) AS term) i
        CROSS JOIN LATERAL (SELECT sparql.sum(t) AS total,sparql.avg(t) AS average FROM (VALUES (i.term)) s(t)) f
        WHERE total IS DISTINCT FROM i.term OR average IS DISTINCT FROM i.term)
       THEN RAISE EXCEPTION 'aggregate nonfinite result terms'; END IF;
    IF (SELECT sparql.sum(t) FROM unnest(ARRAY[sparql.term('0.1','literal',x || 'double'),
            sparql.term('0.2','literal',x || 'double')]) t)
            IS DISTINCT FROM sparql.term('0.30000000000000004','literal',x || 'double')
       OR EXISTS (SELECT FROM (VALUES ('-1e-300','-1.0E-300'),('1e+300','1.0E300'),('0','0')) v(lexical,expected)
        WHERE (SELECT sparql.sum(t) FROM (VALUES (sparql.term(lexical,'literal',x || 'double'))) s(t))
              IS DISTINCT FROM sparql.term(expected,'literal',x || 'double'))
       THEN RAISE EXCEPTION 'aggregate scientific spelling retains precision and exponent'; END IF;
    IF sparql.equal(sparql.term('bad','literal',x || 'integer'),sparql.term('bad','literal',x || 'integer')) IS DISTINCT FROM true THEN RAISE EXCEPTION 'ill-typed numeric term identity'; END IF;
    IF sparql.cast(x || 'integer',sparql.term('211942')) IS DISTINCT FROM sparql.number(211942,'integer')
       OR sparql.cast(x || 'integer',sparql.term('-1.9','literal',x || 'decimal')) IS DISTINCT FROM sparql.number(-1,'integer') THEN RAISE EXCEPTION 'integer constructors'; END IF;
    IF sparql.cast(x || 'boolean',nan) IS DISTINCT FROM sparql.boolean(false)
       OR sparql.cast(x || 'double',sparql.boolean(true)) IS DISTINCT FROM sparql.number(1,'double') THEN RAISE EXCEPTION 'numeric boolean constructors'; END IF;
    IF sparql.cast(x || 'double',sparql.term('-0','literal',x || 'float'))
              IS DISTINCT FROM sparql.term('-0','literal',x || 'double')
       OR sparql.cast(x || 'float',sparql.term('-0'))
              IS DISTINCT FROM sparql.term('-0','literal',x || 'float')
       THEN RAISE EXCEPTION 'floating casts preserve negative zero'; END IF;
    IF sparql.cast(x || 'integer',sparql.term('1.9')) IS NOT NULL
       OR sparql.cast(x || 'integer',nan) IS NOT NULL
       OR sparql.cast(x || 'boolean',sparql.term('bad')) IS NOT NULL THEN RAISE EXCEPTION 'invalid constructors'; END IF;
    -- XPath "Casting to xs:string" for each numeric source.
    IF EXISTS (SELECT FROM (VALUES ('integer','+0042','42'),('integer','-7','-7'),
        ('decimal','2.00','2'),('decimal','-0.0','0'),('decimal','1.50','1.5'),('decimal','-0.25','-0.25'),
        ('double','0','0'),('double','-0.0E0','-0'),('float','-0','-0'),
        ('double','INF','INF'),('double','-INF','-INF'),('double','NaN','NaN'),('float','-INF','-INF'),
        ('double','1.5E0','1.5'),('double','1e-6','0.000001'),('double','1E2','100'),('double','-999999.5','-999999.5'),
        ('float','0.1','0.1'),('float','1e-6','0.000001'),('float','100','100'),
        ('double','1e300','1.0E300'),('double','1e6','1.0E6'),('double','9.99e-7','9.99E-7'),
        ('float','1e6','1.0E6'),('float','0.1e-6','1.0E-7')) v(kind,lexical,expected)
        WHERE sparql.cast(x || 'string',sparql.term(lexical,'literal',x || kind))
              IS DISTINCT FROM sparql.term(expected))
       THEN RAISE EXCEPTION 'numbers cast to string follow XPath'; END IF;
    IF sparql.cast(x || 'string',sparql.term('urn:zen:1','uri')) IS DISTINCT FROM sparql.term('urn:zen:1')
       OR sparql.cast(x || 'dateTime',sparql.term('2026-11-13T10:20:30Z')) IS DISTINCT FROM sparql.term('2026-11-13T10:20:30Z','literal',x || 'dateTime') THEN RAISE EXCEPTION 'string datetime constructors'; END IF;
    IF sparql.iri(max_bytes,sparql.term('bad space'),'http://a/b/c/d;p?q') IS NOT NULL
       OR sparql.iri(max_bytes,sparql.term('bad%GG'),'http://a/b/c/d;p?q') IS NOT NULL
       OR sparql.iri(max_bytes,sparql.term('relative'),NULL) IS NOT NULL THEN RAISE EXCEPTION 'invalid IRI'; END IF;
    -- RFC 3986 section 5.4 normal and abnormal resolution examples.
    IF EXISTS (SELECT FROM (VALUES
        ('eXAMPLE://a/./b/../b/%63/%7bfoo%7d#xyz','eXAMPLE://a/./b/../b/%63/%7bfoo%7d#xyz'),
        ('g:h','g:h'),('g','http://a/b/c/g'),('./g','http://a/b/c/g'),('g/','http://a/b/c/g/'),
        ('/g','http://a/g'),('//g','http://g'),('?y','http://a/b/c/d;p?y'),('g?y','http://a/b/c/g?y'),
        ('#s','http://a/b/c/d;p?q#s'),('g#s','http://a/b/c/g#s'),('g?y#s','http://a/b/c/g?y#s'),
        (';x','http://a/b/c/;x'),('g;x','http://a/b/c/g;x'),('g;x?y#s','http://a/b/c/g;x?y#s'),
        ('','http://a/b/c/d;p?q'),('.','http://a/b/c/'),('./','http://a/b/c/'),('..','http://a/b/'),
        ('../','http://a/b/'),('../g','http://a/b/g'),('../..','http://a/'),('../../','http://a/'),('../../g','http://a/g'),
        ('../../../g','http://a/g'),('../../../../g','http://a/g'),('/./g','http://a/g'),('/../g','http://a/g'),
        ('g.','http://a/b/c/g.'),('.g','http://a/b/c/.g'),('g..','http://a/b/c/g..'),('..g','http://a/b/c/..g'),
        ('./../g','http://a/b/g'),('./g/.','http://a/b/c/g/'),('g/./h','http://a/b/c/g/h'),('g/../h','http://a/b/c/h'),
        ('g;x=1/./y','http://a/b/c/g;x=1/y'),('g;x=1/../y','http://a/b/c/y'),
        ('g?y/./x','http://a/b/c/g?y/./x'),('g?y/../x','http://a/b/c/g?y/../x'),
        ('g#s/./x','http://a/b/c/g#s/./x'),('g#s/../x','http://a/b/c/g#s/../x'),('http:g','http:g')
      ) t(reference,expected)
       WHERE sparql.iri(max_bytes,sparql.term(reference),'http://a/b/c/d;p?q')->>'value' IS DISTINCT FROM expected)
       THEN RAISE EXCEPTION 'IRI reference resolution'; END IF;
END $$;
DO $$
DECLARE
    x constant text := 'http://www.w3.org/2001/XMLSchema#';
    lang jsonb := '{"type":"literal","value":"xyz","xml:lang":"en"}';
    timezone text := current_setting('TimeZone'); zone text;
BEGIN
    IF EXISTS (SELECT FROM (VALUES (x || 'integer'),('urn:unknown')) d(datatype)
        WHERE sparql.equal(lang,sparql.term('xyz','literal',datatype)) IS DISTINCT FROM false
           OR sparql.equal(sparql.term('xyz','literal',datatype),lang) IS DISTINCT FROM false)
       THEN RAISE EXCEPTION 'language-tagged literals differ from incompatible typed values'; END IF;
    IF EXISTS (SELECT FROM (VALUES (x || 'integer'),('urn:unknown')) d(datatype)
        WHERE sparql.equal(sparql.term('xyz','literal',datatype),
                                    sparql.term('abc','literal',datatype)) IS NOT NULL)
       THEN RAISE EXCEPTION 'different unresolved literal values remain errors'; END IF;
    FOREACH zone IN ARRAY ARRAY['UTC','Europe/Berlin','America/Los_Angeles','Pacific/Chatham'] LOOP
        PERFORM set_config('TimeZone',zone,true);
        IF EXISTS (SELECT FROM (VALUES
            ('2010-06-21T11:28:01Z',2010,6,21,11,28,1),
            ('2010-12-21T15:38:02-08:00',2010,12,21,15,38,2),
            ('2008-06-20T23:59:00Z',2008,6,20,23,59,0),
            ('2011-02-01T01:02:03',2011,2,1,1,2,3),
            ('2000-12-31T23:59:58.125+14:00',2000,12,31,23,59,58.125)) v(value,y,m,d,h,mi,s)
            CROSS JOIN LATERAL (SELECT sparql.term(value,'literal',x || 'dateTime') AS term) a
            WHERE (sparql.year(term)->>'value')::numeric IS DISTINCT FROM y
               OR (sparql.month(term)->>'value')::numeric IS DISTINCT FROM m
               OR (sparql.day(term)->>'value')::numeric IS DISTINCT FROM d
               OR (sparql.hours(term)->>'value')::numeric IS DISTINCT FROM h
               OR (sparql.minutes(term)->>'value')::numeric IS DISTINCT FROM mi
               OR (sparql.seconds(term)->>'value')::numeric IS DISTINCT FROM s)
           THEN RAISE EXCEPTION 'lexical date components in session timezone %',zone; END IF;
    END LOOP;
    PERFORM set_config('TimeZone',timezone,true);
END $$;
DO $$
DECLARE
    x constant text := 'http://www.w3.org/2001/XMLSchema#';
    raised boolean := false; number double precision; amount numeric; expected text;
BEGIN
    IF sparql.within(10,10) IS DISTINCT FROM 10 THEN RAISE EXCEPTION 'within at the limit'; END IF;
    BEGIN
        PERFORM sparql.within(11,10);
    EXCEPTION WHEN SQLSTATE '54000' THEN
        IF SQLERRM IS DISTINCT FROM 'SPARQL result exceeds 10 bytes; select fewer variables or rows, or page through it with ORDER BY, LIMIT and OFFSET' THEN RAISE EXCEPTION 'within message: %',SQLERRM; END IF;
        raised := true;
    END;
    IF NOT raised THEN RAISE EXCEPTION 'within one past the limit'; END IF;
    -- GROUP_CONCAT's bound: a blank node or an unbound term makes the text
    -- unbound; 'abc,de', the text string_agg holds, is 6 bytes: a limit of 6
    -- passes, 5 raises 54000.
    IF (SELECT sparql.concat_bound(t,',',10) FROM unnest(ARRAY[sparql.term('a'),sparql.term('b0','bnode')]) t) IS DISTINCT FROM false
       OR (SELECT sparql.concat_bound(t,',',6) FROM unnest(ARRAY[NULL,sparql.term('abc'),sparql.term('de')]) t) IS DISTINCT FROM false
       OR (SELECT sparql.concat_bound(t,',',0) FROM unnest(ARRAY[]::jsonb[]) t) IS DISTINCT FROM true
       THEN RAISE EXCEPTION 'GROUP_CONCAT bound'; END IF;
    raised := false;
    BEGIN
        PERFORM sparql.concat_bound(t,',',5) FROM unnest(ARRAY[NULL,sparql.term('abc'),sparql.term('de')]) t;
    EXCEPTION WHEN SQLSTATE '54000' THEN
        raised := true;
    END;
    IF NOT raised THEN RAISE EXCEPTION 'GROUP_CONCAT bound one past the limit'; END IF;
    FOR number,expected IN VALUES (1::double precision,'1'),(125,'125'),(1050,'1050'),(999999.5,'999999.5'),
            (1e6,'1.0E6'),(1e-7,'1.0E-7'),(-3.5e-7,'-3.5E-7'),(0,'0'),('-0','-0'),
            ('Infinity','INF'),('-Infinity','-INF'),('NaN','NaN') LOOP
        IF sparql.format_double(number) IS DISTINCT FROM expected THEN
            RAISE EXCEPTION 'format_double(%) is %, expected %',number,sparql.format_double(number),expected; END IF;
    END LOOP;
    FOR amount,expected IN VALUES (1::numeric,'1'),(0.5,'0.5'),(2.25,'2.25'),(-0.125,'-0.125'),(2.500,'2.5') LOOP
        IF sparql.format_decimal(amount) IS DISTINCT FROM expected THEN
            RAISE EXCEPTION 'format_decimal(%) is %, expected %',amount,sparql.format_decimal(amount),expected; END IF;
    END LOOP;
    -- A SUM or AVG and the arithmetic of the same value are spelled alike.
    IF (SELECT sparql.sum(t) FROM unnest(ARRAY[sparql.term('1.0E2','literal',x || 'double'),
            sparql.term('2.5E1','literal',x || 'double')]) t)
            IS DISTINCT FROM sparql.term('125','literal',x || 'double')
       OR sparql.arithmetic('+',sparql.term('1.0E2','literal',x || 'double'),sparql.term('2.5E1','literal',x || 'double'))
            IS DISTINCT FROM sparql.term('125','literal',x || 'double')
       THEN RAISE EXCEPTION 'double aggregate and arithmetic spelling'; END IF;
    IF (SELECT sparql.avg(t) FROM unnest(ARRAY[sparql.number(1,'integer'),sparql.number(3,'integer')]) t)
            IS DISTINCT FROM sparql.term('2','literal',x || 'decimal')
       OR sparql.arithmetic('/',sparql.number(4,'integer'),sparql.number(2,'integer'))
            IS DISTINCT FROM sparql.term('2','literal',x || 'decimal')
       THEN RAISE EXCEPTION 'decimal aggregate and arithmetic spelling'; END IF;
END $$;
DO $$
DECLARE
    x constant text := 'http://www.w3.org/2001/XMLSchema#';
    one jsonb := sparql.term('1','literal',x || 'integer');
BEGIN
    IF EXISTS (SELECT FROM (VALUES ('float'),('double')) d(kind) CROSS JOIN (VALUES
        ('1e400','INF'),('-1e400','-INF'),('1e-400','0'),('-1e-400','-0'),('1e999999999','INF'),('0e999999999','0'),
        (repeat('9',400),'INF'),('-0.' || repeat('0',400) || '1','-0'),
        ('0.' || repeat('0',400) || '1E+900','INF'),('1' || repeat('0',400) || 'e-900','0')) v(lexical,expected)
        CROSS JOIN LATERAL (SELECT sparql.term(lexical,'literal',x || kind) AS term) t
        WHERE sparql.numeric(term) IS DISTINCT FROM replace(expected,'INF','Infinity')::numeric
           OR sparql.format_double(sparql.floating(term,kind)) IS DISTINCT FROM expected)
       THEN RAISE EXCEPTION 'a float or double out of range is INF, -INF or a signed zero'; END IF;
    IF EXISTS (SELECT FROM (VALUES ('integer',''),('decimal','0.'),('double','')) v(kind,prefix)
        CROSS JOIN (VALUES (16383),(16384)) b(bytes)
        CROSS JOIN LATERAL (SELECT sparql.term(prefix || repeat('1',bytes-length(prefix)),'literal',x || kind) AS term) t
        WHERE (sparql.numeric(term) IS NULL) IS DISTINCT FROM (bytes>16383))
       THEN RAISE EXCEPTION 'a lexical form longer than 16383 bytes is no number'; END IF;
    IF EXISTS (SELECT FROM (VALUES (ARRAY[one,NULL]),(ARRAY[NULL,one])) v(terms)
        WHERE (SELECT sparql.min(t) FROM unnest(terms) t) IS NOT NULL
           OR (SELECT sparql.max(t) FROM unnest(terms) t) IS DISTINCT FROM one)
       THEN RAISE EXCEPTION 'MIN and MAX over a partly unbound operand'; END IF;
END $$;
DO $$
DECLARE pattern text; replacement text; flags text; replacing boolean; found text;
    max_bytes constant bigint := 1048576;
BEGIN
    FOR pattern,replacement,found IN
        SELECT e,'',left(e,2) FROM unnest(string_to_array('\p{Lu} \P{L} \i \c \C \b \B \y \m \u0041 \x41 \0 \é',' ')) e
        UNION ALL VALUES ('[a\p{Lu}]','','\p'),('[a\b]','','\b'),('[a-z-[aeiou]]','','[a-z-[aeiou]]'),
            ('[a-z&&[^b]]','','[a-z&&[^b]]'),
            ('(a)\10','','\10'),('a','$10','$10'),('a','$01','$01'),('''(.*?)''(.*)','','*` and `*?'),
            ('a+?|b','','|` and `+?'),('(x|y)a+?','','|` and `+?'),('a{,3}','','{,3}'),('a}','','}'),('a]','',']'),
            ('[a','','[a'),('\\(?i)','','(?i'),('a{256}','','{256}'),('a{0,00300}','','{0,00300}'),
            ('(?i)a','','(?i'),('***=a','','*'),('[]a]','','[]a]'),('[^]a]','','[^]a]'),('[[=a=]]','','[[=a=]]'),
            ('[[:<:]]a','','[[:<:]]a') LOOP
        BEGIN
            PERFORM sparql.replace(max_bytes,sparql.term('a'),sparql.term(pattern),sparql.term(replacement));
        EXCEPTION WHEN feature_not_supported THEN
            IF strpos(SQLERRM,'found `' || found || '`')=0
               THEN RAISE EXCEPTION 'regex message: %',SQLERRM; END IF;
            CONTINUE;
        END;
        RAISE EXCEPTION 'not rejected: % %',pattern,replacement;
    END LOOP;
    -- Past the matcher limit, as REGEX and as REPLACE, with ^ or $ in groups that
    -- follow one another, or past what PostgreSQL compiles; and a quantifier with no
    -- item to repeat: after another once x drops the space, or after ^, $, (, (?: or |.
    FOR pattern,flags,replacing,found IN
        WITH c(cjk) AS (SELECT string_agg(chr(19968+n),'') FROM generate_series(0,5999) n)
        SELECT cjk,'',false,'more than 1,048,576 KiB: `' || left(cjk,20) || '`' FROM c
        UNION ALL SELECT cjk,'',true,'KiB: `' || left(cjk,20) || '`' FROM c
        UNION ALL SELECT cjk,'q',false,'KiB: `' || left(cjk,20) || '`' FROM c
        UNION ALL SELECT '[[:alpha:]][[:digit:]][[:space:]][[:punct:]](' || left(cjk,100) || '){255}','',false,
            'KiB: `[[:alpha:]][[:digit:`' FROM c
        UNION ALL SELECT repeat('($|(^)|)',n),'',false,'groups that follow one another, found `($|(^)|)($|(^)|)($|(`'
            FROM unnest('{8,11}'::int[]) n
        -- Empty captures: REPLACE counts a matcher for each node, of a few states.
        UNION ALL SELECT repeat('()',250),'',true,'KiB: `()()()()()()()()()()`'
        -- Fifty groups whose subexpression matchers together pass 4 MiB, the whole
        -- pattern's staying under it.
        UNION ALL SELECT p,'',false,'KiB: `' || left(p,20) || '`'
            FROM (SELECT string_agg('(' || chr(19968+n) || ')','') || '\1' p FROM generate_series(0,49) n) b
        UNION ALL SELECT repeat('(?:',10000) || 'a' || repeat(')',10000),'',false,'too complex'
        UNION ALL SELECT '((z)|' || string_agg(chr(97+n%26)||chr(97+n*7%26)||chr(97+n/26%26)||chr(97+n*3%26),'|') || ')','',true,'KiB: `((z)|' FROM generate_series(1,300) n
        UNION ALL VALUES ('((a{1,255}){1,255}){1,255}','',true,'KiB: `((a{1,255}){1,255}){`'),
            ('a*?*','',false,'found `*?*`: quantifier operand invalid'),
            ('($|(^)|){8}','',false,'repeated group, found `($|(^)|){8}`'),
            ('a{3} {8}','x',false,'found `{3}{8}`: quantifier operand invalid'),
            ('^*','',false,'item before the quantifier, found `^*`: quantifier operand invalid'),
            ('a${3}','',false,'item before the quantifier, found `${3}`: quantifier operand invalid'),
            ('(*a)','',false,'item before the quantifier, found `(*a)`: quantifier operand invalid'),
            ('(?:+a)','',false,'item before the quantifier, found `(?:+a)`: quantifier operand invalid'),
            ('a|?b','',false,'item before the quantifier, found `|?b`: quantifier operand invalid') LOOP
        BEGIN
            IF replacing THEN
                PERFORM sparql.replace(max_bytes,sparql.term('a'),sparql.term(pattern),sparql.term(''));
            ELSE
                PERFORM sparql.regex(sparql.term('a'),sparql.term(pattern),sparql.term(flags));
            END IF;
        EXCEPTION WHEN feature_not_supported THEN
            IF strpos(SQLERRM,found)=0 THEN RAISE EXCEPTION 'regex message: %',SQLERRM; END IF;
            CONTINUE;
        END;
        RAISE EXCEPTION 'not rejected: % %',left(pattern,40),flags;
    END LOOP;
END $$;
DO $$
DECLARE
    x constant text := 'http://www.w3.org/2001/XMLSchema#';
    one jsonb := sparql.term('1','literal',x || 'double');
    inf jsonb := sparql.term('INF','literal',x || 'double');
    max_bytes constant bigint := 1048576;
BEGIN
    -- The last two are doubles halfway between a float and INF or 0, whose even neighbour is
    -- INF and 0; the digits that spell them lie on the float's side.
    IF EXISTS (SELECT FROM (VALUES ('1e300','double','INF'),('-1e300','double','-INF'),
        ('1e-300','double','0'),('-1e-300','double','-0'),
        (repeat('9',400),'integer','INF'),('-' || repeat('9',400),'integer','-INF'),
        ('0.' || repeat('0',400) || '1','decimal','0'),('-0.' || repeat('0',400) || '1','decimal','-0'),
        ('3.4028235677973362E38','double','3.4028235E38'),('-3.4028235677973366E38','double','-INF'),
        ('1.7976931348623157E308','double','INF'),('-7.006492321624085E-46','double','-0'),
        ('7.006492321624087E-46','double','1.0E-45'),('4.9E-324','double','0'),('-4.9E-324','double','-0'),
        ('0','double','0'),('-0','double','-0'),('INF','double','INF'),('-INF','double','-INF'),('NaN','double','NaN'),
        ('3.4028235677973366e38','double','INF'),('7.00649232162408536e-46','double','0')) v(lexical,kind,expected)
        WHERE sparql.cast(x || 'float',sparql.term(lexical,'literal',x || kind))
              IS DISTINCT FROM sparql.term(expected,'literal',x || 'float'))
       THEN RAISE EXCEPTION 'a cast to a float rounds to the nearest, past its range to INF, -INF or a signed zero'; END IF;
    IF EXISTS (SELECT FROM (SELECT sparql.term(repeat('9',400),'literal',x || 'integer')) v(term)
        WHERE sparql.equal(term,inf) IS DISTINCT FROM true OR sparql.relation('>',term,one) IS DISTINCT FROM true
           OR sparql.arithmetic('+',term,one) IS DISTINCT FROM inf)
       THEN RAISE EXCEPTION 'an integer out of a double''s range is compared and added as INF'; END IF;
    IF EXISTS (SELECT FROM (VALUES ('float'),('double')) d(kind)
        CROSS JOIN LATERAL (SELECT sparql.term('+INF','literal',x || kind) AS term) t
        WHERE sparql.numeric(term) IS DISTINCT FROM 'Infinity'
           OR sparql.equal(term,inf) IS DISTINCT FROM true
           OR sparql.cast(x || kind,sparql.term('+INF')) IS DISTINCT FROM sparql.term('INF','literal',x || kind))
       THEN RAISE EXCEPTION '+INF is INF'; END IF;
    IF EXISTS (SELECT FROM (VALUES ('2024-12-31T23:59:59.9999999Z','2024-12-31 23:59:59.999999Z'),
        ('2024-12-31T23:59:59.999999999','2024-12-31 23:59:59.999999Z'),
        ('2024-06-30T10:00:00.1234567+02:00','2024-06-30 08:00:00.123456Z'),
        ('2024-06-30T10:00:00.123456-02:00','2024-06-30 12:00:00.123456Z'),
        ('2024-06-30T10:00:00.' || repeat('1',300) || 'Z','2024-06-30 10:00:00.111111Z'),
        ('2024-06-30T24:00:00.0000000Z','2024-07-01 00:00:00Z'),('2024-06-30T24:00:00.0000001Z',NULL),
        ('2024-06-30T23:59:60Z',NULL),('2024-06-30T23:59:59Z','2024-06-30 23:59:59Z'),
        ('2024-06-30','2024-06-30 00:00:00Z'),('2024-06-30+02:00','2024-06-29 22:00:00Z'),
        ('2024-06-30-02:00','2024-06-30 02:00:00Z'),('10000-01-01','10000-01-01 00:00:00Z'),
        ('02024-01-01',NULL),('0000-01-01T00:00:00Z','0001-01-01 00:00:00Z BC'),
        ('0000-12-31T23:00:00-05:00','0001-01-01 04:00:00Z'),('-0044-03-15T12:00:00+02:00','0045-03-15 10:00:00Z BC'),
        ('-0044-03-15-05:00','0045-03-15 05:00:00Z BC'),('-4712-01-01','4713-01-01 00:00:00Z BC'),
        ('-4713-11-24T00:00:00Z','4714-11-24 00:00:00Z BC'),('-4713-11-23T23:59:59Z',NULL),('-4713-01-01',NULL),
        ('-0001-02-29',NULL),('-99999-01-01',NULL)) v(lexical,expected)
        WHERE sparql.instant(lexical,x || CASE WHEN lexical LIKE '%T%' THEN 'dateTime' ELSE 'date' END)
              IS DISTINCT FROM expected::timestamptz)
       OR sparql.year(sparql.term('2024-12-31T23:59:59.9999999Z','literal',x || 'dateTime'))
          IS DISTINCT FROM sparql.integer(2024)
       THEN RAISE EXCEPTION 'XSD dates and times as instants'; END IF;
    IF EXISTS (SELECT FROM (VALUES ('dateTime','2024-01-01','2024-03-01T00:00:00Z','2024-01-01T00:00:00Z'),
        ('date','2024-01-01T10:00:00','2024-03-01','2024-01-01T10:00:00Z')) v(kind,lexical,later,same)
        CROSS JOIN LATERAL (SELECT sparql.term(lexical,'literal',x || kind) AS term,
            sparql.term(later,'literal',x || kind) AS other) t
        WHERE sparql.relation('<',term,other) IS NOT NULL OR sparql.relation('>',other,term) IS NOT NULL
           OR sparql.equal(term,sparql.term(same,'literal',x || kind)) IS NOT NULL
           OR sparql.equal(term,term) IS DISTINCT FROM true
           OR sparql.order(term)<sparql.order(other)
           OR sparql.cast(x || 'string',term) IS NOT NULL OR sparql.cast(x || kind,term) IS NOT NULL
           OR sparql.cast(x || kind,sparql.term(lexical)) IS NOT NULL OR sparql.year(term) IS NOT NULL)
       THEN RAISE EXCEPTION 'a date with a time or a dateTime without one is ill-typed'; END IF;
    IF EXISTS (WITH t AS (SELECT kind,rank,y,m,d,sparql.term(lexical || clock,'literal',x || kind) AS term
            FROM (VALUES ('dateTime','T12:00:00Z'),('date','')) k(kind,clock)
            CROSS JOIN (VALUES (1,'-4712-01-01',-4712,1,1),(2,'-0044-03-15',-44,3,15),(3,'0000-02-29',0,2,29),
                (4,'0000-12-31',0,12,31),(5,'0001-01-01',1,1,1)) v(rank,lexical,y,m,d))
        SELECT FROM t a LEFT JOIN t b ON b.kind=a.kind AND b.rank=a.rank+1
        WHERE b.term IS NOT NULL AND (sparql.relation('<',a.term,b.term) IS DISTINCT FROM true
                OR sparql.relation('>',b.term,a.term) IS DISTINCT FROM true
                OR sparql.equal(a.term,b.term) IS DISTINCT FROM false OR sparql.order(a.term)>=sparql.order(b.term))
           OR sparql.equal(a.term,a.term) IS DISTINCT FROM true
           OR sparql.cast(x || a.kind,sparql.term(a.term->>'value')) IS DISTINCT FROM a.term
           OR sparql.year(a.term) IS DISTINCT FROM sparql.integer(a.y)
           OR sparql.month(a.term) IS DISTINCT FROM sparql.integer(a.m)
           OR sparql.day(a.term) IS DISTINCT FROM sparql.integer(a.d))
       OR sparql.year(sparql.term('0000-12-31T23:00:00-05:00','literal',x || 'dateTime')) IS DISTINCT FROM sparql.integer(0)
       OR sparql.relation('>',sparql.term('0000-12-31T23:00:00-05:00','literal',x || 'dateTime'),
              sparql.term('0001-01-01T03:00:00Z','literal',x || 'dateTime')) IS DISTINCT FROM true
       OR sparql.year(sparql.term('-4713-01-01T00:00:00Z','literal',x || 'dateTime')) IS NOT NULL
       OR sparql.relation('<',sparql.term('-4713-01-01','literal',x || 'date'),
              sparql.term('-4712-01-01','literal',x || 'date')) IS NOT NULL
       OR EXISTS (SELECT FROM (VALUES ('-4713-11-23T23:00:00-01:00'),('294277-01-01T00:30:00+01:00'),('294276-12-31T24:00:00+01:00')) v(lexical)
            CROSS JOIN LATERAL (SELECT sparql.term(lexical,'literal',x || 'dateTime') AS term) a
            WHERE sparql.year(term) IS NOT NULL
               OR sparql.relation('<',term,sparql.term('0001-01-01T00:00:00Z','literal',x || 'dateTime')) IS NOT NULL)
       THEN RAISE EXCEPTION 'dates and dateTimes before year 1: XSD 0000 is 1 BC, -Y is (Y+1) BC'; END IF;
    IF sparql.relation('>=',sparql.term('08:00:00','literal',x || 'time'),sparql.term('07:00:00','literal',x || 'time')) IS DISTINCT FROM true
       OR sparql.relation('<',sparql.term('06:00:00','literal',x || 'time'),sparql.term('07:00:00','literal',x || 'time')) IS DISTINCT FROM true
       OR sparql.equal(sparql.term('08:00:00','literal',x || 'time'),sparql.term('07:00:00','literal',x || 'time')) IS DISTINCT FROM false
       OR sparql.equal(sparql.term('07:00:00+02:00','literal',x || 'time'),sparql.term('05:00:00Z','literal',x || 'time')) IS DISTINCT FROM true
       OR sparql.relation('>',sparql.term('24:00:00','literal',x || 'time'),sparql.term('23:59:59','literal',x || 'time')) IS DISTINCT FROM true
       OR sparql.equal(sparql.term('24:00:00','literal',x || 'time'),sparql.term('00:00:00','literal',x || 'time')) IS DISTINCT FROM false
       OR sparql.time_of_day('01:00:00+02:00',x || 'time') IS NOT NULL
       OR sparql.time_of_day('24:00:00',x || 'time') IS DISTINCT FROM '24:00:00'::time
       OR sparql.order(sparql.term('07:00:00+02:00','literal',x || 'time'))>=sparql.order(sparql.term('06:00:00','literal',x || 'time'))
       THEN RAISE EXCEPTION 'xsd:time compares as its instant on 1972-12-31, 24:00:00 the next midnight'; END IF;
    IF EXISTS (SELECT FROM (VALUES ('7','integer','2','integer','3.5'),('-7','integer','0.5','decimal','-14'),
        ('0.1','decimal','4','byte','0.025'),('1','integer','0','integer',NULL),('1.5','decimal','0.0','decimal',NULL),
        ('0','integer','-0','decimal',NULL)) v(a,akind,b,bkind,expected)
        WHERE sparql.arithmetic('/',sparql.term(a,'literal',x || akind),sparql.term(b,'literal',x || bkind))
              IS DISTINCT FROM sparql.term(expected,'literal',x || 'decimal'))
       THEN RAISE EXCEPTION 'exact division'; END IF;
    IF EXISTS (SELECT FROM (SELECT sparql.term(repeat('9',16383),'literal',x || 'integer')) v(term)
        CROSS JOIN LATERAL (VALUES (sparql.arithmetic('+',term,term)),
            ((SELECT sparql.sum(t) FROM unnest(ARRAY[term,term]) t))) f(result)
        WHERE result IS DISTINCT FROM sparql.term('1' || repeat('9',16382) || '8','literal',x || 'integer'))
       THEN RAISE EXCEPTION 'a sum of 16,383 digits'; END IF;
    IF sparql.strdt(sparql.term('a'),sparql.term('http://www.w3.org/1999/02/22-rdf-syntax-ns#langString','uri')) IS NOT NULL
       OR sparql.strdt(sparql.term('a'),sparql.term('urn:x','uri')) IS DISTINCT FROM sparql.term('a','literal','urn:x')
       THEN RAISE EXCEPTION 'STRDT makes no language-tagged string'; END IF;
    IF EXISTS (SELECT FROM (VALUES ('straße','STRASSE','straße'),('ÉI','ÉI','éi'),('ΑΣ','ΑΣ','ας')) v(value,upper,lower)
        WHERE sparql.ucase(max_bytes,sparql.term(value)) IS DISTINCT FROM sparql.term(upper)
           OR sparql.lcase(max_bytes,sparql.term(value)) IS DISTINCT FROM sparql.term(lower))
       THEN RAISE EXCEPTION 'full case mapping'; END IF;
    IF sparql.encode_for_uri(max_bytes,sparql.term('')) IS DISTINCT FROM sparql.term('')
       OR sparql.encode_for_uri(max_bytes,sparql.term(E'\u0001\u007F aZ09-._~!*()''@[`{/é𝄞')) IS DISTINCT FROM
          sparql.term('%01%7F%20aZ09-._~%21%2A%28%29%27%40%5B%60%7B%2F%C3%A9%F0%9D%84%9E')
       THEN RAISE EXCEPTION 'URI bytes'; END IF;
END $$;
DO $$
DECLARE x text := 'http://www.w3.org/2001/XMLSchema#';
BEGIN
    IF EXISTS (SELECT FROM (VALUES
        ('+','3.4028235E38','float','1.0141205E31','float',NULL),('+','3.4028235E38','float','5.0706024E30','float','3.4028235E38'),
        ('-','-3.4028235E38','float','1.0141205E31','float',NULL),('*','3.4028235E38','float','2','float',NULL),
        ('/','3.4028235E38','float','0.5','float',NULL),('*','2.646978E-23','float','2.646978E-23','float',NULL),
        ('*','2.646978E-23','float','2.6469783E-23','float','1.0E-45'),('/','1.4E-45','float','2','float',NULL),
        ('/','-1.4E-45','float','1.9999999','float','-1.0E-45'),('*','-0','float','3.4028235E38','float','-0'),
        ('*','INF','float','1.4E-45','float','INF'),
        ('+','1.7976931348623157E308','double','9.9792015476736E291','double',NULL),
        ('+','1.7976931348623157E308','double','4.9896007738368E291','double','1.7976931348623157E308'),
        ('-','-1.7976931348623157E308','double','9.9792015476736E291','double',NULL),
        ('+','8.98846567431158E307','double','8.98846567431158E307','double',NULL),
        ('+','4.9E-324','double','1.7976931348623157E308','double','1.7976931348623157E308'),
        ('+','INF','double','1.7976931348623157E308','double','INF'),('+','NaN','double','1.7976931348623157E308','double','NaN'),
        ('-','1.7976931348623157E308','double','1.7976931348623157E308','double','0'),
        ('*','2.9968786083033525E146','double','5.998551726057595E161','double',NULL),
        ('*','2','double','8.988465674311579E307','double','1.7976931348623157E308'),
        ('*','-2.0000000000000004','double','8.988465674311579E307','double',NULL),
        ('*','3.054936363499605E-151','double','8.08634922390439E-174','double',NULL),
        ('*','3.054936363499605E-151','double','-8.086349223904392E-174','double','-5.0E-324'),
        ('*','0','double','1.7976931348623157E308','double','0'),('*','-0','double','1E300','double','-0'),
        ('*','INF','double','1E-300','double','INF'),('*','1E-300','double','1E-300','double',NULL),
        ('/','1.7976931348623157E308','double','0.5','double',NULL),('/','4.9E-324','double','2','double',NULL),
        ('/','4.9E-324','double','1.9999999999999998','double','5.0E-324'),('/','1.5E-323','double','2','double','1.0E-323'),
        ('/','1E300','double','-INF','double','-0'),('/','1E-300','double','1E300','double',NULL),
        ('*','3.4028235E38','float','1E300','double',NULL)) v(op,a,akind,b,bkind,expected)
        WHERE sparql.arithmetic(op,sparql.term(a,'literal',x || akind),sparql.term(b,'literal',x || bkind))
              IS DISTINCT FROM sparql.term(expected,'literal',x || CASE WHEN 'double' IN (akind,bkind) THEN 'double' ELSE 'float' END))
       THEN RAISE EXCEPTION 'a floating result that rounds past the largest finite value or to zero is unbound'; END IF;
    IF EXISTS (SELECT FROM (VALUES ('3E38','3E38','float',NULL),('3.4028235E38','5.0706024E30','float','3.4028235E38'),
            ('3.4028235E38','1.0141205E31','float',NULL),('INF','3.4028235E38','float','INF'),('1E308','1E308','double',NULL),
            ('1.7976931348623157E308','4.9896007738368E291','double','1.7976931348623157E308'),
            ('1.7976931348623157E308','9.9792015476736E291','double',NULL),('-1.7976931348623157E308','-9.9792015476736E291','double',NULL),
            ('INF','1.7976931348623157E308','double','INF'),('NaN','1E308','double','NaN'),('-INF','-1E308','double','-INF'),
            ('NaN','3E38','float','NaN'),('-0','-0','float','0'),('-0','-0','double','0')) v(a,b,kind,expected)
        WHERE (SELECT sparql.sum(t) FROM unnest(ARRAY[sparql.term(a,'literal',x || kind),sparql.term(b,'literal',x || kind)]) t)
              IS DISTINCT FROM sparql.term(expected,'literal',x || kind))
       THEN RAISE EXCEPTION 'a floating SUM past the largest finite value is unbound'; END IF;
END $$;
-- A forced parallel plan with no worker runs every call in the leader, where an
-- EXCEPTION block's exit fails 25000 once the statement has written a row.
SET LOCAL debug_parallel_query = on;
SET LOCAL max_parallel_workers = 0;
CREATE TEMP TABLE parallel_cast AS
    SELECT sparql.cast('http://www.w3.org/2001/XMLSchema#integer',sparql.term(g::text)) FROM generate_series(1,3) g;
CREATE TEMP TABLE parallel_arithmetic AS
    SELECT sparql.float_arithmetic('*',sparql.term(g::text,'literal','http://www.w3.org/2001/XMLSchema#double'),
                                   sparql.term('1E308','literal','http://www.w3.org/2001/XMLSchema#double')) FROM generate_series(1,3) g;
ROLLBACK;
