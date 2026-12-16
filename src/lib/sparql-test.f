\ sparql-test.f - SPARQL:COMPILE against a live PostgreSQL server.
\ test/db/pg-cluster.f runs this file in the run's database on the host's
\ server, with that database's conninfo as its one script argument (`bin/hb
\ --load test/db/pg-cluster.f -- src/lib/sparql-test.f`). The file loads
\ src/lib/sparql/runtime.sql and test/sparql/host.sql. A case compiles a
\ query on the description sparql_test.store answers, runs the statement
\ with its parameter and compares the document with the expected one as
\ JSON, the bindings as a multiset or, for ORDERED, in order; an expected
\ document writes `'` for `"`.
\ Two properties draw queries over host.sql. A drawn query is a tape of
\ cells: LIMIT and OFFSET, 0 for none, then the WHERE group. A group is its
\ part count and parts; a part is a triple (P-TRIPLE, verb code, subject,
\ object), a FILTER (P-FILTER, count, then op, left and right of each
\ comparison), an OPTIONAL (P-OPTIONAL, group), a union (P-UNION, count,
\ groups) or a nested group (P-NESTED, group).
\ Loaded without the argument, the file dies naming the harness.

require src/lib/test/assert.f
require src/lib/fmt.f
require src/lib/string.f
require src/lib/json.f
require src/lib/fs.f
require src/lib/sparql.f
require src/lib/pg.f
require test/sparql/server.f
require src/lib/vector.f
require src/lib/json/value.f
require src/lib/json/equal.f
require src/lib/property.f

package SPARQL-TEST
private

\ The text the statement answers for the answer limit bytes, in decimal.
: DESCRIBED ( str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: sql:str bytes:str a:^ :}
   a TEXT-VEC {: out:^ :}
   sql bytes out RUN-TEXT TTRUE out ;

\ A store's description and the keys text a compile on it reads.
STRUCTURE texts DERIVE addr
   FIELD store ^VEC:vector<u8>
   FIELD keys ^VEC:vector<u8>
;STRUCTURE

: STORE-TEXTS ( ^VEC:vector<u8> ^VEC:vector<u8> ^ARENA:arena -- ^texts )
   {: store:^ keys:^ a:^ :}
   a ARENA:ALLOCATOR [type] texts ALLOC:NEW {: t:^ :}
   store t TEXTS-STORE !  keys t TEXTS-KEYS !  t ;

\ The keys text of sparql_test.store()'s key sets.
: KEYS ( ^ARENA:arena -- ^VEC:vector<u8> )
   {: a:^ :}
   a TEXT-VEC {: out:^ :}
   CONN @ PG:PARAMS
   s" select sparql_test.keys()::text" out RUN TTRUE out ;

\ The description the select answers for the bytes, with KEYS.
: KEYED-STORE ( str str ^ARENA:arena -- ^texts )
   {: sql:str bytes:str a:^ :}
   sql bytes a DESCRIBED a KEYS a STORE-TEXTS ;

: STORE ( str ^ARENA:arena -- ^texts )
   {: bytes:str a:^ :}
   s" select sparql_test.store($1::bigint)::text" bytes a KEYED-STORE ;

\ The store's description with its two node sources alone.
: NODE-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(s,'{sources}',jsonb_path_query_array(s,'$.sources[0 to 1]'))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ The store's two node sources, the rdf:type one's object the constant
\ t:11 in place of kind.
: CONSTANT-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(jsonb_set(s,'{sources}',jsonb_path_query_array(s,'$.sources[0 to 1]')),'{sources,1,o}',jsonb_build_object('term',jsonb_build_object('type','uri','value','urn:test:11')))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ The store's description with its value source alone.
: VALUE-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(s,'{sources}',jsonb_path_query_array(s,'$.sources[3]'))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ The store's description with its base source alone.
: BASE-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(s,'{sources}',jsonb_path_query_array(s,'$.sources[8]'))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ The store's description with its keyed fact source alone.
: FACT-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(s,'{sources}',jsonb_path_query_array(s,'$.sources[6]'))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ The store's description whose fact source's `p` key has a `lookup`.
: LOOKUP-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(s,'{sources,6,p,key,lookup}','{\"from\":\"sparql_test.predicate\",\"on\":\"pid\"}')::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ LOOKUP-STORE whose `lookup` has no row for pid 710.
: MISSING-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(s,'{sources,6,p,key,lookup}','{\"from\":\"(SELECT * FROM sparql_test.predicate WHERE pid <> 710)\",\"on\":\"pid\"}')::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ LOOKUP-STORE with the fact source in the graph urn:test:facts.
: GRAPHED-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(jsonb_set(s,'{sources,6,p,key,lookup}','{\"from\":\"sparql_test.predicate\",\"on\":\"pid\"}'),'{sources,6,graph}','{\"type\":\"uri\",\"value\":\"urn:test:facts\"}')::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ FACT-STORE whose `p` key has a `lookup`.
: LOOKUP-FACT-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(jsonb_set(s,'{sources}',jsonb_path_query_array(s,'$.sources[6]')),'{sources,0,p,key,lookup}','{\"from\":\"sparql_test.predicate\",\"on\":\"pid\"}')::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ LOOKUP-FACT-STORE and a copy of its source whose `o` is the column s.
: TWO-FACT-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(v,'{sources}',jsonb_build_array(v#>'{sources,6}',jsonb_set(v#>'{sources,6}','{o,col}','\"s\"')))::text from (select jsonb_set(s,'{sources,6,p,key,lookup}','{\"from\":\"sparql_test.predicate\",\"on\":\"pid\"}') v from sparql_test.store($1::bigint) s) t"
   s" 1048576" a KEYED-STORE ;

\ Four copies of the fact source, `p` t:90-93, `o` its p by the key pid's
\ `lookup`.
: LOOKUP-OBJECT-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(s,'{sources}',(select jsonb_agg(jsonb_set(jsonb_set(s#>'{sources,6}','{p}',jsonb_build_object('term',jsonb_build_object('type','uri','value','urn:test:9'||n))),'{o}','{\"col\":\"p\",\"shape\":\"id\",\"indexed\":true,\"key\":{\"col\":\"pid\",\"set\":\"predicates\",\"lookup\":{\"from\":\"sparql_test.predicate\",\"on\":\"pid\"}}}')) from generate_series(0,3) n))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ Two sources of the fact table by its subject, unique: urn:a's object the
\ p of predicate's row by pid, urn:b's the label of node's row by o.
: TWO-LOOKUP-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(jsonb_set(s,'{keys,nodes}','\"bigint[]\"'),'{sources}','[{\"from\":\"sparql_test.fact\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id\",\"indexed\":true,\"unique\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:a\"}},\"o\":{\"col\":\"p\",\"shape\":\"id\",\"indexed\":true,\"key\":{\"col\":\"pid\",\"set\":\"predicates\",\"lookup\":{\"from\":\"sparql_test.predicate\",\"on\":\"pid\"}}}},{\"from\":\"sparql_test.fact\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id\",\"indexed\":true,\"unique\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:b\"}},\"o\":{\"col\":\"label\",\"shape\":\"string\",\"indexed\":true,\"key\":{\"col\":\"o\",\"set\":\"nodes\",\"lookup\":{\"from\":\"sparql_test.node\",\"on\":\"id\"}}}}]')::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ The store's description with two parts within `thing`: `machine`, which
\ edge's subjects hold, and `tool`, which its objects hold.
: NESTED-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(jsonb_set(jsonb_set(jsonb_set(s,'{shapes,machine}',jsonb_build_object('within','thing')),'{shapes,tool}',jsonb_build_object('within','thing')),'{sources,2,s,shape}',to_jsonb('machine'::text)),'{sources,2,o,shape}',to_jsonb('tool'::text))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ The store's description with a shape `term` that holds any term, a
\ blank node included.
: BLANK-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(s,'{shapes,term}',jsonb_build_object('in','sparql_test.id','out','sparql_test.id_term'))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ The store's description with its value source in the graph
\ urn:test:values.
: GRAPHED-VALUE-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(s,'{sources,3,graph}','{\"type\":\"uri\",\"value\":\"urn:test:values\"}')::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ The store's description with its value source in the mark source's graph
\ urn:test:7.
: SHARED-GRAPH-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(s,'{sources,3,graph}','{\"type\":\"uri\",\"value\":\"urn:test:7\"}')::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ The store's rdf:type, edge and mark sources alone, edge's subject and
\ object of shape id, so a triple of rdf:type reads both node and edge.
: TYPE-EDGE-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(jsonb_set(jsonb_set(s,'{sources}',jsonb_path_query_array(s,'$.sources[1,2,5]')),'{sources,1,s,shape}','\"id\"'),'{sources,1,o,shape}','\"id\"')::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ The store's description whose fact source gives `rows` with `scope`, F
\ holding also a row outside it: subject 99, predicate 72 keyed 720.
: SCOPE-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(s,'{sources,6}',((s#>'{sources,6}')-'from')||jsonb_build_object('rows',jsonb_build_object('from','(SELECT *, true AS ok, true AS scope FROM sparql_test.fact UNION ALL VALUES (99,72,720,40,NULL::bigint,12,true,false))','where','ok','scope','scope')))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ The store's text, its fact source last of `rows` F, c ok, d scope, p t:91,
\ then one of F, c ok2, no `scope`, p t:90; F has ok2 beside SCOPE-STORE's.
: SCOPE-TWO-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(s,'{sources}',((s->'sources')-6)||jsonb_build_array(b||jsonb_build_object('rows',jsonb_build_object('from',f,'where','ok','scope','scope'),'p',jsonb_build_object('term',jsonb_build_object('type','uri','value','urn:test:91'))),b||jsonb_build_object('rows',jsonb_build_object('from',f,'where','ok2'),'p',jsonb_build_object('term',jsonb_build_object('type','uri','value','urn:test:90')))))::text from sparql_test.store($1::bigint) s, lateral (select (s#>'{sources,6}')-'from' as b, '(SELECT *, true AS ok, true AS scope, true AS ok2 FROM sparql_test.fact UNION ALL VALUES (99,72,720,40,NULL::bigint,12,true,false,true))'::text as f) x"
   s" 1048576" a KEYED-STORE ;

\ The store's text, its fact source last of `rows` F, c ok, p t:91, then one
\ of F, c ok2, p t:90; F's rows are 97's, of ok, 98's, of ok2, and 99's.
: TWO-WHERES-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(s,'{sources}',((s->'sources')-6)||jsonb_build_array(b||jsonb_build_object('rows',jsonb_build_object('from',f,'where','ok'),'p',jsonb_build_object('term',jsonb_build_object('type','uri','value','urn:test:91'))),b||jsonb_build_object('rows',jsonb_build_object('from',f,'where','ok2'),'p',jsonb_build_object('term',jsonb_build_object('type','uri','value','urn:test:90')))))::text from sparql_test.store($1::bigint) s, lateral (select (s#>'{sources,6}')-'from' as b, '(SELECT *, true AS ok, true AS ok2 FROM sparql_test.fact WHERE false UNION ALL VALUES (97,72,720,40,NULL::bigint,12,true,false),(98,72,720,40,NULL::bigint,12,false,true),(99,72,720,40,NULL::bigint,12,false,false))'::text as f) x"
   s" 1048576" a KEYED-STORE ;

\ The store's description of its rdfs:label and fact sources alone, each
\ giving `rows` with `scope`, F holding also a row outside it of no subject a
\ row in it holds: a label 'Ghost' of 97, and a fact 47 t:70 97 in it.
: SCOPE-JOIN-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(s,'{sources}',jsonb_build_array(((s#>'{sources,0}')-'from')||jsonb_build_object('rows',jsonb_build_object('from','(SELECT *, true AS ok, true AS scope FROM sparql_test.node UNION ALL VALUES (97,''Ghost'',12,true,false))','where','ok','scope','scope')),((s#>'{sources,6}')-'from')||jsonb_build_object('rows',jsonb_build_object('from','(SELECT *, true AS ok, true AS scope FROM sparql_test.fact UNION ALL VALUES (47,70,700,97,NULL::bigint,NULL::bigint,true,true))','where','ok','scope','scope'))))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ SCOPE-JOIN-STORE whose fact source's `follows` lists its object column o,
\ F holding also a fact 48 t:70 97 outside the scope.
: FOLLOWS-JOIN-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(s,'{sources}',jsonb_build_array(((s#>'{sources,0}')-'from')||jsonb_build_object('rows',jsonb_build_object('from','(SELECT *, true AS ok, true AS scope FROM sparql_test.node UNION ALL VALUES (97,''Ghost'',12,true,false))','where','ok','scope','scope')),((s#>'{sources,6}')-'from')||jsonb_build_object('rows',jsonb_build_object('from','(SELECT *, true AS ok, true AS scope FROM sparql_test.fact UNION ALL VALUES (47,70,700,97,NULL::bigint,NULL::bigint,true,true),(48,70,702,97,NULL::bigint,NULL::bigint,true,false))','where','ok','scope','scope','follows',jsonb_build_array('o')))))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ SCOPE-JOIN-STORE whose F of facts holds also a fact 49 t:72 40 outside the
\ scope, its object a node in it, keyed 720 of no key set.
: OBJECT-JOIN-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(s,'{sources}',jsonb_build_array(((s#>'{sources,0}')-'from')||jsonb_build_object('rows',jsonb_build_object('from','(SELECT *, true AS ok, true AS scope FROM sparql_test.node UNION ALL VALUES (97,''Ghost'',12,true,false))','where','ok','scope','scope')),((s#>'{sources,6}')-'from')||jsonb_build_object('rows',jsonb_build_object('from','(SELECT *, true AS ok, true AS scope FROM sparql_test.fact UNION ALL VALUES (47,70,700,97,NULL::bigint,NULL::bigint,true,true),(49,72,720,40,NULL::bigint,NULL::bigint,true,false))','where','ok','scope','scope'))))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ The store's description whose default graph's sources give `rows`: each
\ F its table in the store and a row whose `ok` is false, of subject 2 or, in
\ node, 6.
: ROWS-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(s,'{sources}',(select jsonb_agg(case when f.r is null then e else (e-'from')||jsonb_build_object('rows',jsonb_build_object('from','(SELECT *, true AS ok FROM '||(e->>'from')||' UNION ALL VALUES '||f.r||')','where','ok')) end order by x.i) from jsonb_array_elements(s->'sources') with ordinality x(e,i) left join (values (1,'(6,''Ghost'',1,false)'),(2,'(6,''Ghost'',1,false)'),(3,'(2,21,1,false)'),(4,'(2,31,7,false)'),(7,'(2,70,700,1,10,10,false)'),(8,'(2,1,NULL::text,NULL::numeric,NULL::bigint,NULL::bigint,false)'),(9,'(2,''erp'',851,false)')) f(k,r) on f.k=x.i))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ The store's description with its rdfs:label source and two copies of its
\ edge source, `p` t:90 and t:91.
: EDGE-PAIR-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(s,'{sources}',jsonb_build_array(s#>'{sources,0}',jsonb_set(s#>'{sources,2}','{p}','{\"term\":{\"type\":\"uri\",\"value\":\"urn:test:90\"}}'),jsonb_set(s#>'{sources,2}','{p}','{\"term\":{\"type\":\"uri\",\"value\":\"urn:test:91\"}}')))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ The store's description with its edge source alone.
: EDGE-ONLY-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(s,'{sources}',jsonb_build_array(s#>'{sources,2}'))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ The store's description of its fact source alone, `rows` F.
: CALL-STORE ( str ^ARENA:arena -- ^texts )
   {: f:str a:^ :}
   a TEXT-VEC {: sql:^ :}
   s" select jsonb_set(s,'{sources}',jsonb_build_array(((s#>'{sources,6}')-'from')||jsonb_build_object('rows',jsonb_build_object('from',$f$" sql VEC:APPEND
   f sql VEC:APPEND
   s" $f$::text,'where','ok'))))::text from sparql_test.store($1::bigint) s" sql VEC:APPEND
   sql $ s" 1048576" a KEYED-STORE ;

\ Four `rows` sources over all nodes: rdfs:label and rdf:type of classes 10
\ and 11 and of things, whose Fs add a false row 6; type ends the rdf:type Fs.
: ROW-JOIN-STORE ( str ^ARENA:arena -- ^texts )
   {: type:str a:^ :}
   a TEXT-VEC {: sql:^ :}
   s" select jsonb_set(s,'{sources}',format($j$[" sql VEC:APPEND
   s\" {\"graph\":null,\"s\":{\"col\":\"id\",\"shape\":\"class\",\"indexed\":true,\"unique\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"http://www.w3.org/2000/01/rdf-schema#label\"}},\"o\":{\"col\":\"label\",\"shape\":\"string\",\"indexed\":true},\"rows\":{\"from\":\"(SELECT *, id IN (10,11) AS ok FROM sparql_test.node)\",\"where\":\"ok\"}},"
   sql VEC:APPEND
   s\" {\"graph\":null,\"s\":{\"col\":\"id\",\"shape\":\"thing\",\"indexed\":true,\"unique\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"http://www.w3.org/2000/01/rdf-schema#label\"}},\"o\":{\"col\":\"label\",\"shape\":\"string\",\"indexed\":true},\"rows\":{\"from\":\"(SELECT *, id NOT IN (10,11) AS ok FROM sparql_test.node UNION ALL VALUES (6,'Ghost',1,false))\",\"where\":\"ok\"}},"
   sql VEC:APPEND
   s\" {\"graph\":null,\"s\":{\"col\":\"id\",\"shape\":\"class\",\"indexed\":true,\"unique\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}},\"o\":{\"col\":\"kind\",\"shape\":\"class\",\"indexed\":true},\"rows\":{\"from\":\"(SELECT *, id IN (10,11) AS ok FROM sparql_test.node%1$s)\",\"where\":\"ok\"}},"
   sql VEC:APPEND
   s\" {\"graph\":null,\"s\":{\"col\":\"id\",\"shape\":\"thing\",\"indexed\":true,\"unique\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}},\"o\":{\"col\":\"kind\",\"shape\":\"class\",\"indexed\":true},\"rows\":{\"from\":\"(SELECT *, id NOT IN (10,11) AS ok FROM sparql_test.node%1$s UNION ALL VALUES (6,'Ghost',1,false))\",\"where\":\"ok\"}}"
   sql VEC:APPEND
   s" ]$j$,$t$" sql VEC:APPEND  type sql VEC:APPEND
   s" $t$)::jsonb)::text from sparql_test.store($1::bigint) s" sql VEC:APPEND
   sql $ s" 1048576" a KEYED-STORE ;

\ The store's description whose mark source gives `rows` with `scope`, F
\ holding also a row outside it of no subject a row in it holds: subject 3,
\ object 9.
: SCOPE-MARK-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(s,'{sources,5}',((s#>'{sources,5}')-'from')||jsonb_build_object('rows',jsonb_build_object('from','(SELECT *, true AS ok, true AS scope FROM sparql_test.mark UNION ALL VALUES (3,9,true,false))','where','ok','scope','scope')))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ SCOPE-MARK-STORE's description and a source with `scope` in graph t:7 whose
\ subject is the constant t:3, which no subject column holds: t:24 of node
\ 1's label.
: SCOPE-TERM-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_insert(jsonb_set(s,'{sources,5}',((s#>'{sources,5}')-'from')||jsonb_build_object('rows',jsonb_build_object('from','(SELECT *, true AS ok, true AS scope FROM sparql_test.mark UNION ALL VALUES (3,9,true,false))','where','ok','scope','scope'))),'{sources,-1}',jsonb_build_object('rows',jsonb_build_object('from','(SELECT *, true AS ok, true AS scope FROM sparql_test.node WHERE id = 1)','where','ok','scope','scope'),'graph',jsonb_build_object('type','uri','value','urn:test:7'),'s',jsonb_build_object('term',jsonb_build_object('type','uri','value','urn:test:3')),'p',jsonb_build_object('term',jsonb_build_object('type','uri','value','urn:test:24')),'o',jsonb_build_object('col','label','shape','string','indexed',true)),true)::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ The store's two node sources, the first's `from` of 5,032 bytes, more than
\ a chunk of the statement's text, and their shape `string` without its type.
: LONG-FROM-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(jsonb_set(jsonb_set(s,'{sources}',jsonb_path_query_array(s,'$.sources[0 to 1]')),'{sources,0,from}',to_jsonb('(SELECT * FROM sparql_test.node'||repeat(' ',5000)||')')),'{shapes,string}',(s#>'{shapes,string}')-'type')::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

: PREFIXES ( -- str )
   s" PREFIX rdfs: <http://www.w3.org/2000/01/rdf-schema#> PREFIX t: <urn:test:> " ;

: PREFIXED ( str ^ARENA:arena -- ^VEC:vector<u8> )
   {: q:str a:^ :}
   a TEXT-VEC {: out:^ :}
   PREFIXES out VEC:APPEND q out VEC:APPEND out ;

: COMPILED ( str ^texts ^ARENA:arena -- ^VEC:vector<u8> bool )
   {: q:str store:^ a:^ :}
   a TEXT-VEC {: sql:^ :}
   sql q store TEXTS-STORE @ $ store TEXTS-KEYS @ $ sql COMPILE ;

\ The statement the query compiles to on the store, and whether it compiled.
: QUERY-SQL ( str ^ARENA:arena -- ^VEC:vector<u8> bool )
   {: q:str a:^ :}
   q a PREFIXED $ s" 1048576" a STORE a COMPILED ;

\ The expected document with each `'` read as `"`.
: UNQUOTE ( str ^ARENA:arena -- ^VEC:vector<u8> )
   {: w:str a:^ :}
   a TEXT-VEC {: out:^ :}
   w STR:LEN 0 ?do
      w STR:DATA i + c@ dup [char] ' = if drop [char] " >U8 then
      out VEC:PUSH c!
   loop out ;

STRUCTURE row DERIVE addr FIELD text str ;STRUCTURE

: ADD-ROW ( ^VEC:vector<row> JSON:value -- ^VEC:vector<row> )
   {: rows:^ v :}
   v JSON:TEXT$ rows VEC:PUSH ROW-TEXT ! rows ;

: ROWS ( JSON:value ^ARENA:arena -- ^VEC:vector<row> )
   {: doc a:^ :}
   a ARENA:ALLOCATOR 0 [type] row VEC:NEW
   doc s" results" JSON:GET s" bindings" JSON:GET
   [: ADD-ROW ;] JSON:EACH ;

: TALLY ( ^VEC:vector<row> str -- n )
   {: rows:^ t:str :}
   0 rows VEC:COUNT 0 ?do
      rows i VEC:AT ROW-TEXT @ t JSON:VALUE= if 1+ then
   loop ;

: SAME-ROWS? ( ^VEC:vector<row> ^VEC:vector<row> -- bool )
   {: want:^ got:^ :}
   want VEC:COUNT got VEC:COUNT <> if false exit then
   want VEC:COUNT 0 ?do
      want i VEC:AT ROW-TEXT @ {: t:str :}
      want t TALLY got t TALLY <> if false unloop exit then
   loop true ;

: SAME-ORDER? ( ^VEC:vector<row> ^VEC:vector<row> -- bool )
   {: want:^ got:^ :}
   want VEC:COUNT got VEC:COUNT <> if false exit then
   want VEC:COUNT 0 ?do
      want i VEC:AT ROW-TEXT @ got i VEC:AT ROW-TEXT @ JSON:VALUE=
      0= if false unloop exit then
   loop true ;

: MEMBER= ( JSON:value JSON:value str -- bool )
   {: got want name:str :}
   got name JSON:GET JSON:TEXT$
   want name JSON:GET JSON:TEXT$ JSON:VALUE= ;

: SAME? ( str str ^ARENA:arena bool -- bool )
   {: g:str w:str a:^ ordered:bool :}
   g s" {" STR:STARTS-WITH? 0= if false exit then
   g JSON:PARSE {: got :} w JSON:PARSE {: want :}
   got want s" head" MEMBER= 0= if false exit then
   want s" boolean" HAS? {: ask:bool :}
   got s" boolean" HAS? ask xor if false exit then
   ask if got want s" boolean" MEMBER= exit then
   ordered if want a ROWS got a ROWS SAME-ORDER? exit then
   want a ROWS got a ROWS SAME-ROWS? ;

\ The query's statement and document on the store; the document is the
\ failure when the statement fails.
: ANSWER-ON ( str ^texts ^ARENA:arena -- ^VEC:vector<u8> ^VEC:vector<u8> )
   {: q:str store:^ a:^ :}
   q T-LABEL
   q a PREFIXED $ store a COMPILED {: sql:^ ok:bool :}
   ok TTRUE a TEXT-VEC {: doc:^ :}
   ok if sql $ doc RUN drop then
   sql doc ;

: ANSWER ( str str ^ARENA:arena -- ^VEC:vector<u8> ^VEC:vector<u8> )
   {: q:str bytes:str a:^ :} q bytes a STORE a ANSWER-ON ;

\ The query's plan on the store as JSON, EXPLAIN given the options too.
: PLAN-ON ( str str ^texts ^ARENA:arena -- ^VEC:vector<u8> )
   {: options:str q:str store:^ a:^ :}
   q T-LABEL
   q a PREFIXED $ store a COMPILED TTRUE {: sql:^ :}
   a TEXT-VEC {: text:^ :}
   s" EXPLAIN (FORMAT JSON, " text VEC:APPEND
   options text VEC:APPEND  s" ) " text VEC:APPEND
   sql $ text VEC:APPEND
   a TEXT-VEC {: plan:^ :}
   text $ plan RUN TTRUE plan ;

: EXPECT-IN ( str str ^ARENA:arena bool -- )
   {: q:str w:str a:^ ordered:bool :}
   q s" 1048576" a ANSWER {: sql:^ doc:^ :}
   doc $ w a UNQUOTE $ a ordered SAME? dup TTRUE
   0= if doc $ type cr then ;

\ The query answers the expected document.
: EXPECT ( str str -- ) [: false EXPECT-IN ;] ARENA:WITH ;

\ Two queries each answer the expected document.
: BOTH-EXPECT ( str str str -- )
   {: q:str r:str w:str :} q w EXPECT r w EXPECT ;

\ The query answers the expected document, its bindings in order.
: ORDERED ( str str -- ) [: true EXPECT-IN ;] ARENA:WITH ;

: WITHOUT-ON ( str str str ^texts ^ARENA:arena -- )
   {: q:str gone:str w:str store:^ a:^ :}
   q store a ANSWER-ON {: sql:^ doc:^ :}
   sql $ gone STR:CONTAINS? TFALSE
   doc $ w a UNQUOTE $ a false SAME? TTRUE ;

: WITHOUT-IN ( str str str ^ARENA:arena -- )
   {: a:^ :} s" 1048576" a STORE a WITHOUT-ON ;

\ The query answers the expected document and its statement never names
\ gone.
: WITHOUT ( str str str -- ) [: WITHOUT-IN ;] ARENA:WITH ;

: VALUE-WITHOUT-IN ( str str str ^ARENA:arena -- )
   {: a:^ :} a GRAPHED-VALUE-STORE a WITHOUT-ON ;

\ WITHOUT on GRAPHED-VALUE-STORE.
: VALUE-WITHOUT ( str str str -- ) [: VALUE-WITHOUT-IN ;] ARENA:WITH ;

: BLANK-IN ( str str str ^ARENA:arena -- )
   {: q:str keep:str w:str a:^ :}
   q a BLANK-STORE a ANSWER-ON {: sql:^ doc:^ :}
   sql $ keep STR:CONTAINS? TTRUE
   doc $ w a UNQUOTE $ a false SAME? TTRUE ;

\ On BLANK-STORE the query answers the expected document and its
\ statement names keep.
: BLANK ( str str str -- ) [: BLANK-IN ;] ARENA:WITH ;

: SAME-STATEMENT-IN ( str str ^ARENA:arena bool -- )
   {: q:str r:str a:^ same:bool :}
   q T-LABEL
   s" 1048576" a STORE {: store:^ :}
   q a PREFIXED $ store a COMPILED TTRUE {: x:^ :}
   r a PREFIXED $ store a COMPILED TTRUE {: y:^ :}
   x $ y $ STR:= same xor TFALSE ;

\ The two queries compile to the same statement.
: SAME-STATEMENT ( str str -- )
   [: true SAME-STATEMENT-IN ;] ARENA:WITH ;

\ The two queries compile to different statements.
: OTHER-STATEMENT ( str str -- )
   [: false SAME-STATEMENT-IN ;] ARENA:WITH ;

: ORDERED-ALIKE-IN ( str str ^ARENA:arena -- )
   {: q:str r:str a:^ :}
   s" 1048576" a STORE {: store:^ :}
   q store a ANSWER-ON nip {: qdoc:^ :}
   r store a ANSWER-ON nip {: rdoc:^ :}
   qdoc $ JSON:PARSE a ROWS VEC:COUNT 1 > TTRUE
   qdoc $ rdoc $ a true SAME? dup TTRUE
   0= if qdoc $ type cr rdoc $ type cr then ;

\ The two queries answer the same bindings, more than one, in order.
: ORDERED-ALIKE ( str str -- ) [: ORDERED-ALIKE-IN ;] ARENA:WITH ;

\ The query answers no rows and its statement never names gone.
: DEAD ( str str -- )
   s" {'head':{'vars':['l']},'results':{'bindings':[]}}" WITHOUT ;

: NESTED-IN ( str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: q:str w:str a:^ :}
   q a NESTED-STORE a ANSWER-ON {: sql:^ doc:^ :}
   doc $ w a UNQUOTE $ a false SAME? TTRUE sql ;

\ On NESTED-STORE the query answers the expected document.
: NESTED ( str str -- ) [: NESTED-IN drop ;] ARENA:WITH ;

\ On NESTED-STORE the query answers no ?l and its statement never names
\ sparql_test.node.
: NESTED-DEAD ( str -- )
   s" {'head':{'vars':['l']},'results':{'bindings':[]}}"
   [: NESTED-IN $ s" sparql_test.node" STR:CONTAINS? TFALSE ;]
   ARENA:WITH ;

: KEYED-ON ( str str ^texts ^ARENA:arena -- )
   {: q:str w:str store:^ a:^ :}
   q store a ANSWER-ON {: sql:^ doc:^ :}
   sql $ s" }'::bigint[]" STR:CONTAINS? TTRUE
   doc $ w a UNQUOTE $ a false SAME? TTRUE ;

: KEYED-IN ( str str ^ARENA:arena -- )
   {: a:^ :} s" 1048576" a STORE a KEYED-ON ;

\ The query answers the expected document, matching a key column.
: KEYED ( str str -- ) [: KEYED-IN ;] ARENA:WITH ;

: FACT-KEYED-IN ( str str ^ARENA:arena -- )
   {: a:^ :} a FACT-STORE a KEYED-ON ;

\ On FACT-STORE the query answers the expected document, matching a key
\ column.
: FACT-KEYED ( str str -- ) [: FACT-KEYED-IN ;] ARENA:WITH ;

: BASE-KEYED-IN ( str str ^ARENA:arena -- )
   {: a:^ :} a BASE-STORE a KEYED-ON ;

\ On BASE-STORE the query answers the expected document, matching a key
\ column.
: BASE-KEYED ( str str -- ) [: BASE-KEYED-IN ;] ARENA:WITH ;

: FACT-WITHOUT-IN ( str str str ^ARENA:arena -- )
   {: a:^ :} a FACT-STORE a WITHOUT-ON ;

\ WITHOUT on FACT-STORE.
: FACT-WITHOUT ( str str str -- ) [: FACT-WITHOUT-IN ;] ARENA:WITH ;

: BASE-WITHOUT-IN ( str str str ^ARENA:arena -- )
   {: a:^ :} a BASE-STORE a WITHOUT-ON ;

\ WITHOUT on BASE-STORE.
: BASE-WITHOUT ( str str str -- ) [: BASE-WITHOUT-IN ;] ARENA:WITH ;

: FACT-RESTRICTED-IN ( str str ^ARENA:arena -- )
   {: q:str w:str a:^ :}
   q a FACT-STORE a ANSWER-ON {: sql:^ doc:^ :}
   sql $ s" }'::bigint[]" STR:CONTAINS? TTRUE
   sql $ s" FROM (VALUES" STR:CONTAINS? TFALSE
   doc $ w a UNQUOTE $ a false SAME? TTRUE ;

\ On FACT-STORE the query answers the expected document, matching a key
\ column, and its statement has no VALUES table.
: FACT-RESTRICTED ( str str -- ) [: FACT-RESTRICTED-IN ;] ARENA:WITH ;

: TIMES-ON ( str str n str ^texts ^ARENA:arena -- )
   {: q:str t:str n:n w:str store:^ a:^ :}
   q store a ANSWER-ON {: sql:^ doc:^ :}
   sql $ t STR:COUNT-SUB n T=
   doc $ w a UNQUOTE $ a false SAME? dup TTRUE
   0= if doc $ type cr then ;

: TIMES-IN ( str str n str ^ARENA:arena -- )
   {: a:^ :} s" 1048576" a STORE a TIMES-ON ;

\ The query answers the expected document and its statement names t n
\ times.
: TIMES ( str str n str -- ) [: TIMES-IN ;] ARENA:WITH ;

: ON-NODES-IN ( str str n str ^ARENA:arena -- )
   {: a:^ :} a NODE-STORE a TIMES-ON ;

\ On the node sources alone, the query answers the expected document and
\ its statement names t n times.
: ON-NODES ( str str n str -- ) [: ON-NODES-IN ;] ARENA:WITH ;

: ON-TYPE-EDGES-IN ( str str n str ^ARENA:arena -- )
   {: a:^ :} a TYPE-EDGE-STORE a TIMES-ON ;

\ On TYPE-EDGE-STORE, the query answers the expected document and its
\ statement names t n times.
: ON-TYPE-EDGES ( str str n str -- ) [: ON-TYPE-EDGES-IN ;] ARENA:WITH ;

: ON-VALUES-IN ( str str n str ^ARENA:arena -- )
   {: a:^ :} a VALUE-STORE a TIMES-ON ;

\ On the value source alone, the query answers the expected document and
\ its statement names t n times.
: ON-VALUES ( str str n str -- ) [: ON-VALUES-IN ;] ARENA:WITH ;

: ON-CONSTANT-IN ( str str n str ^ARENA:arena -- )
   {: a:^ :} a CONSTANT-STORE a TIMES-ON ;

\ On CONSTANT-STORE, the query answers the expected document and its
\ statement names t n times.
: ON-CONSTANT ( str str n str -- ) [: ON-CONSTANT-IN ;] ARENA:WITH ;

\ On the node sources alone, the query answers the expected document and
\ its statement names their table n times.
: NODES ( str n str -- )
   {: q:str n:n w:str :} q s" sparql_test.node" n w ON-NODES ;

: NODES-ANSWER-IN ( str str ^ARENA:arena -- )
   {: q:str w:str a:^ :}
   q a NODE-STORE a ANSWER-ON nip {: doc:^ :}
   doc $ w a UNQUOTE $ a false SAME? dup TTRUE
   0= if doc $ type cr then ;

\ On the node sources alone, the query answers the expected document.
: NODES-ANSWER ( str str -- ) [: NODES-ANSWER-IN ;] ARENA:WITH ;

\ The store's description with a third source of node, `t:90` from a
\ class to its members: its subject is node's kind.
: MEMBER-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(s,'{sources}',(s->'sources')||jsonb_build_array(jsonb_build_object('from','sparql_test.node','graph',null,'s',jsonb_build_object('col','kind','shape','class','indexed',true),'p',jsonb_build_object('term',jsonb_build_object('type','uri','value','urn:test:90')),'o',jsonb_build_object('col','id','shape','id','indexed',true))))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

: ON-MEMBERS-IN ( str str n str ^ARENA:arena -- )
   {: a:^ :} a MEMBER-STORE a TIMES-ON ;

\ On MEMBER-STORE, the query answers the expected document and its
\ statement names t n times.
: ON-MEMBERS ( str str n str -- ) [: ON-MEMBERS-IN ;] ARENA:WITH ;

\ The query answers the expected document and its statement names t once.
: ONCE ( str str str -- )
   {: q:str t:str w:str :} q t 1 w TIMES ;

: HOLDS-IN ( str str str [ ^ARENA:arena -- ^texts ] ^ARENA:arena
      -- )
   dup >r swap execute r>
   {: q:str t:str w:str store:^ a:^ :}
   q store a ANSWER-ON {: sql:^ doc:^ :}
   sql $ t STR:CONTAINS? TTRUE
   doc $ w a UNQUOTE $ a false SAME? TTRUE ;

\ On the store the quotation describes, the query answers the expected
\ document and its statement names t.
: HOLDS-ON ( str str str [ ^ARENA:arena -- ^texts ] -- )
   [: HOLDS-IN ;] ARENA:WITH ;

\ The query answers the expected document and its statement names t.
: HOLDS ( str str str -- ) [: s" 1048576" swap STORE ;] HOLDS-ON ;

: HOISTED-IN ( str n str ^ARENA:arena -- )
   {: q:str n:n w:str a:^ :}
   q s" 1048576" a ANSWER {: sql:^ doc:^ :}
   sql $ s" WITH " STR:STARTS-WITH? TTRUE
   sql $ s"  AS NOT MATERIALIZED (" STR:COUNT-SUB 1 T=
   sql $ s"  LATERAL (SELECT " STR:CONTAINS? TFALSE
   sql $ s" .*, " STR:COUNT-SUB n T=
   sql $ s" .v0 = u." STR:COUNT-SUB n T=
   sql $ s"  CROSS JOIN LATERAL (VALUES " STR:COUNT-SUB 1 T=
   doc $ w a UNQUOTE $ a false SAME? TTRUE ;

\ The query answers the expected document through one inlined CTE, which
\ each of n arms, one of VALUES rows, reads whole and meets on v0.
: HOISTED ( str n str -- ) [: HOISTED-IN ;] ARENA:WITH ;

\ The offset of t in the statement at or after from, else its length.
: OFFSET ( str str n -- n )
   {: sql:str t:str from:n :}
   sql t from STR:FIND-SUB-FROM MATCH option
      none OF sql STR:LEN ENDOF
      some OF IDX>N ENDOF
   ;MATCH ;

: UNHOISTED-IN ( str str str ^ARENA:arena -- )
   {: q:str t:str w:str a:^ :}
   q s" 1048576" a ANSWER {: sql:^ doc:^ :}
   sql $ s" ) SELECT " 0 OFFSET {: end:n :}
   end sql $ STR:LEN < TTRUE
   sql $ STR:DATA end >str t STR:CONTAINS? TFALSE
   sql $ t STR:COUNT-SUB 1 T=
   doc $ w a UNQUOTE $ a false SAME? TTRUE ;

\ The query answers the expected document and its statement names t once,
\ past its WITH list: the text before its first `) SELECT `.
: UNHOISTED ( str str str -- ) [: UNHOISTED-IN ;] ARENA:WITH ;

: BETWEEN-IN ( str str str str str ^ARENA:arena -- )
   {: q:str from:str t:str to:str w:str a:^ :}
   q s" 1048576" a ANSWER {: sql:^ doc:^ :}
   sql $ from 0 OFFSET {: start:n :}
   sql $ to start OFFSET {: end:n :}
   end sql $ STR:LEN < TTRUE
   sql $ t STR:COUNT-SUB 1 T=
   sql $ t start OFFSET end < TTRUE
   doc $ w a UNQUOTE $ a false SAME? TTRUE ;

\ The query answers w; its statement names t once, past from, before to.
: BETWEEN ( str str str str str -- ) [: BETWEEN-IN ;] ARENA:WITH ;

: ALIKE-IN ( str str str ^ARENA:arena -- )
   {: q:str r:str w:str a:^ :}
   q s" 1048576" a ANSWER {: qsql:^ qdoc:^ :}
   r s" 1048576" a ANSWER {: rsql:^ rdoc:^ :}
   rsql $ qsql $ T$=
   rdoc $ w a UNQUOTE $ a false SAME? TTRUE ;

\ Queries q and r compile to one statement, which answers the expected
\ document.
: ALIKE ( str str str -- ) [: ALIKE-IN ;] ARENA:WITH ;

\ The statement names keep but never gone, and the document is w.
: ALONE-OF ( ^VEC:vector<u8> ^VEC:vector<u8> str str str ^ARENA:arena -- )
   {: sql:^ doc:^ keep:str gone:str w:str a:^ :}
   sql $ keep STR:CONTAINS? TTRUE
   sql $ gone STR:CONTAINS? TFALSE
   doc $ w a UNQUOTE $ a false SAME? TTRUE ;

: ALONE-IN ( str str str str ^ARENA:arena -- )
   {: q:str keep:str gone:str w:str a:^ :}
   q s" 1048576" a ANSWER keep gone w a ALONE-OF ;

\ The query answers the expected document and its statement names keep
\ but never gone.
: ALONE ( str str str str -- ) [: ALONE-IN ;] ARENA:WITH ;

: NEITHER-IN ( str str str str ^ARENA:arena -- )
   {: q:str x:str y:str w:str a:^ :}
   q s" 1048576" a ANSWER {: sql:^ doc:^ :}
   sql $ x STR:CONTAINS? TFALSE
   sql $ y STR:CONTAINS? TFALSE
   doc $ w a UNQUOTE $ a false SAME? TTRUE ;

\ The query answers the expected document and its statement names neither
\ x nor y.
: NEITHER ( str str str str -- ) [: NEITHER-IN ;] ARENA:WITH ;

: BOTH-IN ( str str str str ^ARENA:arena -- )
   {: q:str x:str y:str w:str a:^ :}
   q s" 1048576" a ANSWER {: sql:^ doc:^ :}
   sql $ x STR:CONTAINS? TTRUE
   sql $ y STR:CONTAINS? TTRUE
   doc $ w a UNQUOTE $ a false SAME? TTRUE ;

\ The query answers the expected document and its statement names both x
\ and y.
: BOTH ( str str str str -- ) [: BOTH-IN ;] ARENA:WITH ;

: SCOPE-IN ( str str str str ^ARENA:arena -- )
   {: q:str keep:str gone:str w:str a:^ :}
   q a SCOPE-STORE a ANSWER-ON {: sql:^ doc:^ :}
   sql doc keep gone w a ALONE-OF ;

\ On SCOPE-STORE the query answers the expected document and its
\ statement names keep but never gone.
: SCOPED ( str str str str -- ) [: SCOPE-IN ;] ARENA:WITH ;

: SCOPE-EACH-IN ( str str str str ^ARENA:arena -- )
   {: q:str at:str next:str w:str a:^ :}
   q a SCOPE-STORE a ANSWER-ON {: sql:^ doc:^ :}
   a TEXT-VEC {: t:^ :} at t VEC:APPEND next t VEC:APPEND
   sql $ at STR:COUNT-SUB {: n:n :} n 0<> TTRUE
   sql $ t $ STR:COUNT-SUB n T=
   doc $ w a UNQUOTE $ a false SAME? TTRUE ;

\ On SCOPE-STORE the query answers the expected document and its
\ statement names at, each time followed by next.
: SCOPED-EACH ( str str str str -- ) [: SCOPE-EACH-IN ;] ARENA:WITH ;

: SCOPE-TWO-IN ( str str n str ^ARENA:arena -- )
   {: a:^ :} a SCOPE-TWO-STORE a TIMES-ON ;

: TWO-WHERES-IN ( str str n str ^ARENA:arena -- )
   {: a:^ :} a TWO-WHERES-STORE a TIMES-ON ;

\ On TWO-WHERES-STORE the query answers the expected document and its
\ statement names t n times.
: TWO-WHERES ( str str n str -- ) [: TWO-WHERES-IN ;] ARENA:WITH ;

\ On SCOPE-TWO-STORE the query answers the expected document and its
\ statement names t n times.
: SCOPE-TWO ( str str n str -- ) [: SCOPE-TWO-IN ;] ARENA:WITH ;

: SCOPE-MARK-IN ( str str n str ^ARENA:arena -- )
   {: a:^ :} a SCOPE-MARK-STORE a TIMES-ON ;

\ On SCOPE-MARK-STORE the query answers the expected document and its
\ statement names t n times.
: SCOPE-MARK ( str str n str -- ) [: SCOPE-MARK-IN ;] ARENA:WITH ;

: SCOPE-JOIN-IN ( str str str str ^ARENA:arena -- )
   {: q:str keep:str gone:str w:str a:^ :}
   q s" 1048576" a ANSWER {: psql:^ pdoc:^ :}
   pdoc $ w a UNQUOTE $ a false SAME? TTRUE
   q a SCOPE-JOIN-STORE a ANSWER-ON {: sql:^ doc:^ :}
   sql doc keep gone w a ALONE-OF ;

\ The query answers the expected document on the store and on
\ SCOPE-JOIN-STORE, whose statement names keep but never gone.
: SCOPE-JOINED ( str str str str -- ) [: SCOPE-JOIN-IN ;] ARENA:WITH ;

: ALONE-ON ( str str str str ^texts ^ARENA:arena -- )
   {: q:str keep:str gone:str w:str store:^ a:^ :}
   q store a ANSWER-ON keep gone w a ALONE-OF ;

: SCOPE-JOIN-ON-IN ( str str str str ^ARENA:arena -- )
   {: a:^ :} a SCOPE-JOIN-STORE a ALONE-ON ;

\ On SCOPE-JOIN-STORE the query answers the expected document and its
\ statement names keep but never gone.
: SCOPE-JOIN-ON ( str str str str -- ) [: SCOPE-JOIN-ON-IN ;] ARENA:WITH ;

: FOLLOWS-JOIN-IN ( str str str str ^ARENA:arena -- )
   {: a:^ :} a FOLLOWS-JOIN-STORE a ALONE-ON ;

\ On FOLLOWS-JOIN-STORE the query answers the expected document and its
\ statement names keep but never gone.
: FOLLOWS-JOINED ( str str str str -- ) [: FOLLOWS-JOIN-IN ;] ARENA:WITH ;

: OBJECT-JOIN-IN ( str str str str ^ARENA:arena -- )
   {: a:^ :} a OBJECT-JOIN-STORE a ALONE-ON ;

\ On OBJECT-JOIN-STORE the query answers the expected document and its
\ statement names keep but never gone.
: OBJECT-JOINED ( str str str str -- ) [: OBJECT-JOIN-IN ;] ARENA:WITH ;

: SCOPE-TERM-IN ( str str n str ^ARENA:arena -- )
   {: a:^ :} a SCOPE-TERM-STORE a TIMES-ON ;

: CALL-TIMES-IN ( str str n str str ^ARENA:arena -- )
   {: f:str a:^ :} f a CALL-STORE a TIMES-ON ;

\ On CALL-STORE of F the query answers the expected document and its
\ statement holds t n times.
: CALL-TIMES ( str str n str str -- ) [: CALL-TIMES-IN ;] ARENA:WITH ;

\ On SCOPE-TERM-STORE the query answers the expected document and its
\ statement names t n times.
: SCOPE-TERM ( str str n str -- ) [: SCOPE-TERM-IN ;] ARENA:WITH ;

: ROWS-TIMES-IN ( str str n str ^ARENA:arena -- )
   {: a:^ :} a ROWS-STORE a TIMES-ON ;

\ On ROWS-STORE the query answers the expected document and its statement
\ names t n times.
: ROWS-TIMES ( str str n str -- ) [: ROWS-TIMES-IN ;] ARENA:WITH ;

: ROWS-ALIKE-IN ( str str ^ARENA:arena -- )
   {: q:str w:str a:^ :}
   q s" 1048576" a ANSWER {: psql:^ pdoc:^ :}
   pdoc $ w a UNQUOTE $ a false SAME? TTRUE
   q a ROWS-STORE a ANSWER-ON {: sql:^ doc:^ :}
   sql $ s" ) AS ok FROM t" STR:CONTAINS?
   sql $ s" ) AS ok FROM LATERAL (SELECT * FROM t" STR:CONTAINS? or TTRUE
   sql $ s"  AS NOT MATERIALIZED (SELECT * FROM (SELECT *, true AS ok FROM "
   STR:CONTAINS? TTRUE
   doc $ w a UNQUOTE $ a false SAME? TTRUE ;

\ The query answers the expected document on the store and on ROWS-STORE,
\ whose statement reads its sources' `rows` unions by their WITH names, in a
\ fence where the query gives a key.
: ROWS-ALIKE ( str str -- ) [: ROWS-ALIKE-IN ;] ARENA:WITH ;

: ROW-JOIN-IN ( str str str n ^ARENA:arena -- )
   {: q:str w:str type:str n:n a:^ :}
   q s" 1048576" a ANSWER {: psql:^ pdoc:^ :}
   pdoc $ w a UNQUOTE $ a false SAME? TTRUE
   q type a ROW-JOIN-STORE a ANSWER-ON {: sql:^ doc:^ :}
   sql $ s" id IN (10,11) AS ok" STR:COUNT-SUB n T=
   doc $ w a UNQUOTE $ a false SAME? TTRUE ;

\ The query answers the expected document on the store and on
\ ROW-JOIN-STORE of type, whose statement reads the classes' F n times.
: ROW-JOIN ( str str str n -- ) [: ROW-JOIN-IN ;] ARENA:WITH ;

\ A part before its parent, a list of datatypes one with an escape, a
\ shape of any term.
: SPELLED-SHAPES ( -- str )
   s" 'shapes':{'class':{'within':'id'},'id':{'in':'sparql_test.id','out':'sparql_test.id_term','holds':'uri'},'text':{'in':'sparql_test.string','out':'sparql_test.string_term','holds':['urn:none','http://www.w3.org/2001/XMLSchema#string']},'number':{'in':'sparql_test.number','out':'sparql_test.number_term'}}" ;

\ The second of two key sets: the description's member and the keys text.
: SPELLED-KEYS ( -- str str )
   s" 'keys':{'none':'bigint[]','facts':'bigint[]'}"
   s" {'facts':{'urn:test:70':'{700,701}'}}" ;

\ A FROM with an escape; its subject column is never NULL.
: SPELLED-LABELS ( -- str )
   s" {'from':'\'sparql_test\'.node','graph':null,'s':{'col':'id','shape':'id','indexed':true,'notnull':true},'p':{'term':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'}},'o':{'col':'label','shape':'text','indexed':true}}" ;

: SPELLED-FACTS ( -- str )
   s" {'from':'sparql_test.fact','graph':null,'s':{'col':'s','shape':'id','indexed':true},'p':{'col':'p','shape':'id','indexed':true,'key':{'col':'pid','set':'facts'}},'o':{'col':'o','shape':'id','indexed':true}}" ;

\ Two columns of a subject and two of an object.
: SPELLED-PAIRS ( -- str )
   s" {'from':'(SELECT * FROM (VALUES (1::bigint,NULL::bigint,2::bigint,NULL::numeric),(1,NULL,NULL,5),(NULL,10,2,NULL),(NULL,10,NULL,5)) t(sa,sb,oa,ob))','graph':null,'s':{'cols':[{'col':'sa','shape':'id','indexed':true},{'col':'sb','shape':'class','indexed':true}]},'p':{'term':{'type':'uri','value':'urn:test:90'}},'o':{'cols':[{'col':'oa','shape':'id','indexed':true},{'col':'ob','shape':'number','indexed':true}]}}" ;

\ A constant literal, its members in another order and one with an escape.
: SPELLED-CONSTANT ( -- str )
   s" {'from':'(SELECT 1::bigint AS id)','graph':null,'s':{'col':'id','shape':'id','indexed':true},'p':{'term':{'type':'uri','value':'urn:test:91'}},'o':{'term':{'datatype':'http://www.w3.org/2001/XMLSchema#integer','value':'\u0035','type':'literal'}}}" ;

\ A named graph and a constant literal holding `'` and `\`.
: SPELLED-QUOTED ( -- str )
   s" {'from':'(SELECT 1::bigint AS id)','graph':{'type':'uri','value':'urn:test:o\u0027k'},'s':{'col':'id','shape':'id','indexed':true},'p':{'term':{'type':'uri','value':'urn:test:92'}},'o':{'term':{'type':'literal','value':'it\u0027s \\ here'}}}" ;

\ A constant literal that spells a call of RAND's SQL.
: SPELLED-CALL ( -- str )
   s" {'from':'(SELECT 1::bigint AS id)','graph':null,'s':{'col':'id','shape':'id','indexed':true},'p':{'term':{'type':'uri','value':'urn:test:93'}},'o':{'term':{'type':'literal','value':'sparql.rand('}}}" ;

\ A subject and object on one column that may hold NULL.
: SPELLED-SHARED ( -- str )
   s" {'from':'(SELECT * FROM (VALUES (601::bigint),(602),(NULL)) t(id))','graph':null,'s':{'col':'id','shape':'id','indexed':true},'p':{'term':{'type':'uri','value':'urn:test:94'}},'o':{'col':'id','shape':'id','indexed':true}}" ;

\ The node table again, its triple reading no column that may hold NULL.
: SPELLED-IDS ( -- str )
   s" {'from':'\'sparql_test\'.node','graph':null,'s':{'col':'id','shape':'id','indexed':true,'notnull':true},'p':{'term':{'type':'uri','value':'urn:test:95'}},'o':{'col':'id','shape':'id','indexed':true,'notnull':true}}" ;

\ One column read as part `class` and as its root `id`.
: SPELLED-ROOTED ( -- str )
   s" {'from':'(SELECT 7::bigint AS id)','graph':null,'s':{'col':'id','shape':'class','indexed':true},'p':{'term':{'type':'uri','value':'urn:test:96'}},'o':{'term':{'type':'uri','value':'urn:test:1'}}},{'from':'(SELECT 7::bigint AS id)','graph':null,'s':{'col':'id','shape':'id','indexed':true},'p':{'term':{'type':'uri','value':'urn:test:97'}},'o':{'term':{'type':'uri','value':'urn:test:1'}}}" ;

: SPELLED-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   a TEXT-VEC {: out:^ :}
   s" {'bytes':1048576," out VEC:APPEND
   SPELLED-SHAPES out VEC:APPEND s" ," out VEC:APPEND
   SPELLED-KEYS {: listed:str :} out VEC:APPEND s" ,'sources':[" out VEC:APPEND
   SPELLED-LABELS out VEC:APPEND s" ," out VEC:APPEND
   SPELLED-FACTS out VEC:APPEND s" ," out VEC:APPEND
   SPELLED-PAIRS out VEC:APPEND s" ," out VEC:APPEND
   SPELLED-CONSTANT out VEC:APPEND s" ," out VEC:APPEND
   SPELLED-QUOTED out VEC:APPEND s" ," out VEC:APPEND
   SPELLED-CALL out VEC:APPEND s" ," out VEC:APPEND
   SPELLED-SHARED out VEC:APPEND s" ," out VEC:APPEND
   SPELLED-IDS out VEC:APPEND s" ," out VEC:APPEND
   SPELLED-ROOTED out VEC:APPEND s" ]}" out VEC:APPEND
   out $ a UNQUOTE listed a UNQUOTE a STORE-TEXTS ;

: SPELLED-IN ( str str ^ARENA:arena -- )
   {: q:str w:str a:^ :}
   q a SPELLED-STORE a ANSWER-ON {: sql:^ doc:^ :}
   doc $ w a UNQUOTE $ a false SAME? dup TTRUE
   0= if doc $ type cr then ;

\ On SPELLED-STORE the query answers the expected document.
: SPELLED ( str str -- ) [: SPELLED-IN ;] ARENA:WITH ;

: SPELLED-ALONE-IN ( str str str str ^ARENA:arena -- )
   {: q:str keep:str gone:str w:str a:^ :}
   q a SPELLED-STORE a ANSWER-ON {: sql:^ doc:^ :}
   sql $ keep STR:CONTAINS? TTRUE
   sql $ gone STR:CONTAINS? TFALSE
   doc $ w a UNQUOTE $ a false SAME? TTRUE ;

\ On SPELLED-STORE the query answers the expected document and its
\ statement names keep but never gone.
: SPELLED-ALONE ( str str str str -- ) [: SPELLED-ALONE-IN ;] ARENA:WITH ;

: SPELLED-TIMES-IN ( str str n str ^ARENA:arena -- )
   {: a:^ :} a SPELLED-STORE a TIMES-ON ;

\ On SPELLED-STORE the query answers the expected document and its
\ statement names t n times.
: SPELLED-TIMES ( str str n str -- ) [: SPELLED-TIMES-IN ;] ARENA:WITH ;

\ Constant objects of one table: t:810 by two sources, t:811, and t:812
\ by a source whose subject column `gone` is NULL in every row; and, in
\ graph t:g, subjects 810, 812 and 813.
: LISTED-SOURCES ( -- str )
   s" {'from':'(SELECT * FROM (VALUES (801::bigint,NULL::bigint),(802,NULL)) t(id,gone))','graph':null,'s':{'col':'id','shape':'id','indexed':true},'p':{'term':{'type':'uri','value':'urn:test:98'}},'o':{'term':{'type':'uri','value':'urn:test:810'}}},{'from':'(SELECT * FROM (VALUES (801::bigint,NULL::bigint),(802,NULL)) t(id,gone))','graph':null,'s':{'col':'id','shape':'id','indexed':true},'p':{'term':{'type':'uri','value':'urn:test:98'}},'o':{'term':{'type':'uri','value':'urn:test:811'}}},{'from':'(SELECT * FROM (VALUES (801::bigint,NULL::bigint),(802,NULL)) t(id,gone))','graph':null,'s':{'col':'id','shape':'id','indexed':true},'p':{'term':{'type':'uri','value':'urn:test:97'}},'o':{'term':{'type':'uri','value':'urn:test:810'}}},{'from':'(SELECT * FROM (VALUES (801::bigint,NULL::bigint),(802,NULL)) t(id,gone))','graph':null,'s':{'col':'gone','shape':'id','indexed':true},'p':{'term':{'type':'uri','value':'urn:test:98'}},'o':{'term':{'type':'uri','value':'urn:test:812'}}},{'from':'(SELECT * FROM (VALUES (810::bigint),(812),(813)) t(v))','graph':{'type':'uri','value':'urn:test:g'},'s':{'col':'v','shape':'id','indexed':true},'p':{'term':{'type':'uri','value':'urn:test:96'}},'o':{'term':{'type':'uri','value':'urn:test:1'}}}" ;

: LISTED-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   a TEXT-VEC {: out:^ :}
   s" {'bytes':1048576," out VEC:APPEND
   SPELLED-SHAPES out VEC:APPEND s" ," out VEC:APPEND
   SPELLED-KEYS {: listed:str :} out VEC:APPEND s" ,'sources':[" out VEC:APPEND
   LISTED-SOURCES out VEC:APPEND s" ]}" out VEC:APPEND
   out $ a UNQUOTE listed a UNQUOTE a STORE-TEXTS ;

: LISTED-IN ( str str ^ARENA:arena -- )
   {: q:str w:str a:^ :}
   q a LISTED-STORE a ANSWER-ON {: sql:^ doc:^ :}
   doc $ w a UNQUOTE $ a false SAME? dup TTRUE
   0= if doc $ type cr then ;

\ On LISTED-STORE the query answers the expected document.
: LISTED ( str str -- ) [: LISTED-IN ;] ARENA:WITH ;

\ Rows 1 and 2 of one table by a unique subject: urn:t's o is kind, the
\ other row, and urn:na's is a, NULL for row 1.
: FENCE-MAYBE-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" {'bytes':1048576,'shapes':{'id':{'in':'sparql_test.id','out':'sparql_test.id_term','holds':'uri'}},'keys':{},'sources':[{'from':'(SELECT * FROM (VALUES (1::bigint,2::bigint,NULL::bigint),(2,1,1)) t(id,kind,a))','graph':null,'s':{'col':'id','shape':'id','indexed':true,'unique':true},'p':{'term':{'type':'uri','value':'urn:t'}},'o':{'col':'kind','shape':'id','indexed':true}},{'from':'(SELECT * FROM (VALUES (1::bigint,2::bigint,NULL::bigint),(2,1,1)) t(id,kind,a))','graph':null,'s':{'col':'id','shape':'id','indexed':true,'unique':true},'p':{'term':{'type':'uri','value':'urn:na'}},'o':{'col':'a','shape':'id','indexed':true}}]}"
   a UNQUOTE s" {}" a UNQUOTE a STORE-TEXTS ;

: FENCE-MAYBE-IN ( ^ARENA:arena -- )
   {: a:^ :}
   s" SELECT ?y0 ?m ?k WHERE { ?y0 <urn:t> ?y1 . ?y1 <urn:t> ?y2 . ?y2 <urn:t> ?y3 . ?y3 <urn:t> ?y4 . ?y4 <urn:t> ?y5 . ?y5 <urn:t> ?y6 . ?y6 <urn:t> ?y7 . ?y7 <urn:t> ?y8 OPTIONAL { ?y0 <urn:na> ?m } ?m <urn:t> ?k }"
   a FENCE-MAYBE-STORE a ANSWER-ON {: sql:^ doc:^ :}
   doc $ s" {'head':{'vars':['y0','m','k']},'results':{'bindings':[{'y0':{'type':'uri','value':'urn:test:1'},'m':{'type':'uri','value':'urn:test:1'},'k':{'type':'uri','value':'urn:test:2'}},{'y0':{'type':'uri','value':'urn:test:1'},'m':{'type':'uri','value':'urn:test:2'},'k':{'type':'uri','value':'urn:test:1'}},{'y0':{'type':'uri','value':'urn:test:2'},'m':{'type':'uri','value':'urn:test:1'},'k':{'type':'uri','value':'urn:test:2'}}]}}"
   a UNQUOTE $ a false SAME? dup TTRUE 0= if doc $ type cr then ;

\ A triple binding an OPTIONAL's ?m past a level's eight tables, in a fence,
\ binds ?m where the OPTIONAL matched nothing.
: FENCE-MAYBE ( -- ) [: FENCE-MAYBE-IN ;] ARENA:WITH ;

: FENCE-MERGED-IN ( ^ARENA:arena -- )
   {: a:^ :}
   s" SELECT ?y0 ?m WHERE { ?y0 <urn:t> ?y1 . ?y1 <urn:t> ?y2 . ?y2 <urn:t> ?y3 . ?y3 <urn:t> ?y4 . ?y4 <urn:t> ?y5 . ?y5 <urn:t> ?y6 . ?y6 <urn:t> ?y7 . ?y7 <urn:t> ?y8 OPTIONAL { ?y0 <urn:na> ?m } ?m <urn:t> ?y0 . ?y1 <urn:na> ?m }"
   a FENCE-MAYBE-STORE a ANSWER-ON {: sql:^ doc:^ :}
   doc $ s" {'head':{'vars':['y0','m']},'results':{'bindings':[]}}"
   a UNQUOTE $ a false SAME? dup TTRUE 0= if doc $ type cr then ;

\ A triple meeting ?m after a fence merged it meets the fence's value: ?y1's
\ urn:na is no ?m the fence bound, so no row answers.
: FENCE-MERGED ( -- ) [: FENCE-MERGED-IN ;] ARENA:WITH ;

: FENCE-UNION-IN ( ^ARENA:arena -- )
   {: a:^ :}
   s" SELECT ?y0 ?m ?k WHERE { ?y0 <urn:t> ?y1 . ?y1 <urn:t> ?y2 . ?y2 <urn:t> ?y3 . ?y3 <urn:t> ?y4 . ?y4 <urn:t> ?y5 . ?y5 <urn:t> ?y6 . ?y6 <urn:t> ?y7 . ?y7 <urn:t> ?y8 OPTIONAL { ?y0 <urn:na> ?m } { ?m <urn:t> ?k } UNION { ?y0 <urn:t> ?k } }"
   a FENCE-MAYBE-STORE a ANSWER-ON {: sql:^ doc:^ :}
   doc $ s" {'head':{'vars':['y0','m','k']},'results':{'bindings':[{'y0':{'type':'uri','value':'urn:test:1'},'m':{'type':'uri','value':'urn:test:1'},'k':{'type':'uri','value':'urn:test:2'}},{'y0':{'type':'uri','value':'urn:test:1'},'m':{'type':'uri','value':'urn:test:2'},'k':{'type':'uri','value':'urn:test:1'}},{'y0':{'type':'uri','value':'urn:test:1'},'k':{'type':'uri','value':'urn:test:2'}},{'y0':{'type':'uri','value':'urn:test:2'},'m':{'type':'uri','value':'urn:test:1'},'k':{'type':'uri','value':'urn:test:2'}},{'y0':{'type':'uri','value':'urn:test:2'},'m':{'type':'uri','value':'urn:test:1'},'k':{'type':'uri','value':'urn:test:1'}}]}}"
   a UNQUOTE $ a false SAME? dup TTRUE 0= if doc $ type cr then ;

\ A union binding an OPTIONAL's ?m in one branch past a level's eight
\ tables, in a fence, binds ?m where the OPTIONAL matched nothing.
: FENCE-UNION ( -- ) [: FENCE-UNION-IN ;] ARENA:WITH ;

\ Subjects 1 and 2, each with predicates 101 to 113 and two objects per
\ predicate: s*10 and s*10+1, or s*100 and s*100+1 for 113.
: FENCE-STAR-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" {'bytes':1048576,'shapes':{'id':{'in':'sparql_test.id','out':'sparql_test.id_term','holds':'uri'}},'keys':{},'sources':[{'from':'(SELECT s::bigint, p::bigint, (CASE WHEN p = 113 THEN s * 100 ELSE s * 10 END + k)::bigint AS o FROM generate_series(1,2) AS g(s), generate_series(101,113) AS h(p), generate_series(0,1) AS i(k))','graph':null,'s':{'col':'s','shape':'id','indexed':true},'p':{'col':'p','shape':'id','indexed':true},'o':{'col':'o','shape':'id','indexed':true}}]}"
   a UNQUOTE s" {}" a UNQUOTE a STORE-TEXTS ;

: FENCE-STAR-IN ( ^ARENA:arena -- )
   {: a:^ :}
   s" SELECT ?x ?o ?z WHERE { ?x <urn:test:101> ?o . ?x <urn:test:102> ?o . ?x <urn:test:103> ?o . ?x <urn:test:104> ?o . ?x <urn:test:105> ?o . ?x <urn:test:106> ?o . ?x <urn:test:107> ?o . ?x <urn:test:108> ?o . ?x <urn:test:109> ?o . ?x <urn:test:110> ?o . ?x <urn:test:111> ?o . ?x <urn:test:112> ?o . ?x <urn:test:113> ?z }"
   a FENCE-STAR-STORE a ANSWER-ON {: sql:^ doc:^ :}
   doc $ s" {'head':{'vars':['x','o','z']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:10'},'z':{'type':'uri','value':'urn:test:100'}},{'x':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:10'},'z':{'type':'uri','value':'urn:test:101'}},{'x':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:11'},'z':{'type':'uri','value':'urn:test:100'}},{'x':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:11'},'z':{'type':'uri','value':'urn:test:101'}},{'x':{'type':'uri','value':'urn:test:2'},'o':{'type':'uri','value':'urn:test:20'},'z':{'type':'uri','value':'urn:test:200'}},{'x':{'type':'uri','value':'urn:test:2'},'o':{'type':'uri','value':'urn:test:20'},'z':{'type':'uri','value':'urn:test:201'}},{'x':{'type':'uri','value':'urn:test:2'},'o':{'type':'uri','value':'urn:test:21'},'z':{'type':'uri','value':'urn:test:200'}},{'x':{'type':'uri','value':'urn:test:2'},'o':{'type':'uri','value':'urn:test:21'},'z':{'type':'uri','value':'urn:test:201'}}]}}"
   a UNQUOTE $ a false SAME? dup TTRUE 0= if doc $ type cr then ;

\ A star of 13 triples, its last five in fences past a level's eight tables,
\ answers the rows its triples join to.
: FENCE-STAR ( -- ) [: FENCE-STAR-IN ;] ARENA:WITH ;

\ Subjects 1 and 2, each with predicates 101 to 137 and two objects per
\ predicate: s*10 and s*10+1, or s*100 and s*100+1 for 137.
: GROUP-STAR-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" {'bytes':1048576,'shapes':{'id':{'in':'sparql_test.id','out':'sparql_test.id_term','holds':'uri'}},'keys':{},'sources':[{'from':'(SELECT s::bigint, p::bigint, (CASE WHEN p = 137 THEN s * 100 ELSE s * 10 END + k)::bigint AS o FROM generate_series(1,2) AS g(s), generate_series(101,137) AS h(p), generate_series(0,1) AS i(k))','graph':null,'s':{'col':'s','shape':'id','indexed':true},'p':{'col':'p','shape':'id','indexed':true},'o':{'col':'o','shape':'id','indexed':true}}]}"
   a UNQUOTE s" {}" a UNQUOTE a STORE-TEXTS ;

: GROUP-STAR-IN ( ^ARENA:arena -- )
   {: a:^ :}
   a TEXT-VEC {: q:^ :}
   s" SELECT ?x ?o ?z WHERE {" q VEC:APPEND
   36 0 ?do
      s"  ?x <urn:test:" q VEC:APPEND  101 i + FMT:INT$ q VEC:APPEND
      s" > ?o ." q VEC:APPEND
   loop
   s"  ?x <urn:test:137> ?z }" q VEC:APPEND
   q $ a GROUP-STAR-STORE a ANSWER-ON {: sql:^ doc:^ :}
   sql $ s" OFFSET 0) AS t47 OFFSET 0) AS t48" STR:COUNT-SUB 1 T=
   doc $ s" {'head':{'vars':['x','o','z']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:10'},'z':{'type':'uri','value':'urn:test:100'}},{'x':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:10'},'z':{'type':'uri','value':'urn:test:101'}},{'x':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:11'},'z':{'type':'uri','value':'urn:test:100'}},{'x':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:11'},'z':{'type':'uri','value':'urn:test:101'}},{'x':{'type':'uri','value':'urn:test:2'},'o':{'type':'uri','value':'urn:test:20'},'z':{'type':'uri','value':'urn:test:200'}},{'x':{'type':'uri','value':'urn:test:2'},'o':{'type':'uri','value':'urn:test:20'},'z':{'type':'uri','value':'urn:test:201'}},{'x':{'type':'uri','value':'urn:test:2'},'o':{'type':'uri','value':'urn:test:21'},'z':{'type':'uri','value':'urn:test:200'}},{'x':{'type':'uri','value':'urn:test:2'},'o':{'type':'uri','value':'urn:test:21'},'z':{'type':'uri','value':'urn:test:201'}}]}}"
   a UNQUOTE $ a false SAME? dup TTRUE 0= if doc $ type cr then ;

\ A star of 37 triples, the fence of its 37th in a lateral group past its
\ level's head and seven fences, answers the rows its triples join to.
: GROUP-STAR ( -- ) [: GROUP-STAR-IN ;] ARENA:WITH ;

\ The query's document on a limit of so many bytes.
: ANSWER-WITHIN ( str n ^ARENA:arena -- ^VEC:vector<u8> )
   {: q:str bytes:n a:^ :}
   a TEXT-VEC {: text:^ :}
   bytes FMT:INT$ text VEC:APPEND
   q text $ a ANSWER {: sql:^ doc:^ :}
   doc ;

\ The query answers the document on a limit of so many bytes and fails on
\ one a byte shorter.
: ANSWERS-AT ( str str n ^ARENA:arena -- )
   {: q:str doc:str bytes:n a:^ :}
   q bytes a ANSWER-WITHIN $ doc a false SAME? TTRUE
   q bytes 1- a ANSWER-WITHIN $ s" 54000: " STR:STARTS-WITH? TTRUE ;

: LIMITED-IN ( str ^ARENA:arena -- )
   {: q:str a:^ :}
   q 1048576 a ANSWER-WITHIN {: doc:^ :}
   q doc $ doc VEC:COUNT a ANSWERS-AT ;

\ The query answers on a limit of its document's length.
: LIMITED ( str -- ) [: LIMITED-IN ;] ARENA:WITH ;

: FAIL-IN ( str str ^ARENA:arena -- )
   {: q:str text:str a:^ :}
   q 1048576 a ANSWER-WITHIN $ text STR:STARTS-WITH? TTRUE ;

\ The query's statement fails with a text that starts so.
: FAILS ( str str -- ) [: FAIL-IN ;] ARENA:WITH ;

: REJECT-IN ( str str ^ARENA:arena -- )
   {: q:str line:str a:^ :}
   q T-LABEL
   q s" 1048576" a STORE a COMPILED {: sql:^ ok:bool :}
   ok TFALSE sql $ line STR:STARTS-WITH? TTRUE ;

\ The query is rejected with a text whose first line is line.
: REJECTS ( str str -- ) [: REJECT-IN ;] ARENA:WITH ;

\ The forms of a description that host.sql does not write.
: SPELLINGS ( -- )
   s" SELECT ?s WHERE { ?s rdfs:label 'Lathe' }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}}]}}"
   SPELLED
   s" SELECT ?s ?o WHERE { ?s t:70 ?o }"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'o':{'type':'uri','value':'urn:test:41'}},{'s':{'type':'uri','value':'urn:test:42'},'o':{'type':'uri','value':'urn:test:43'}}]}}"
   SPELLED
   s" SELECT ?s ?o WHERE { ?s t:90 ?o }"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'literal','value':'5','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:10'},'o':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:10'},'o':{'type':'literal','value':'5','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   SPELLED
   s" SELECT ?s WHERE { ?s t:90 5 }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:10'}}]}}"
   SPELLED
   s" SELECT ?o WHERE { t:1 t:91 ?o }"
   s" {'head':{'vars':['o']},'results':{'bindings':[{'o':{'type':'literal','value':'5','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   SPELLED
   s" SELECT ?s WHERE { ?s t:91 5 }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}}]}}"
   SPELLED
   s" SELECT ?g ?o WHERE { GRAPH ?g { t:1 t:92 ?o } }"
   s" {'head':{'vars':['g','o']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:o\u0027k'},'o':{'type':'literal','value':'it\u0027s \\ here'}}]}}"
   SPELLED
   \ An OPTIONAL group joined as it is puts its WHERE in the ON unwrapped,
   \ less the null test of the column the ON's `=` reads.
   s" SELECT * WHERE { ?s rdfs:label 'Lathe' OPTIONAL { ?s a ?k OPTIONAL { ?s rdfs:label ?m } } }"
   s" = t1.id AND t1.kind IS NOT NULL WHERE" 1
   s" {'head':{'vars':['s','k','m']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'k':{'type':'uri','value':'urn:test:10'},'m':{'type':'literal','value':'Lathe'}}]}}"
   ON-NODES
   \ One whose nested OPTIONAL reads its triple's object reads the object
   \ from the row in hand, and node only twice.
   s" SELECT * WHERE { ?s rdfs:label 'Lathe' OPTIONAL { ?s a ?k OPTIONAL { ?k rdfs:label ?m } } }"
   2
   s" {'head':{'vars':['s','k','m']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'k':{'type':'uri','value':'urn:test:10'},'m':{'type':'literal','value':'Machine'}}]}}"
   NODES
   \ A FILTER after an OPTIONAL whose nested OPTIONAL joins by branch removes
   \ a solution, here t:3's, that the OPTIONAL matched.
   s" SELECT * WHERE { VALUES ?f { t:3 t:4 t:10 } OPTIONAL { ?f a ?o OPTIONAL { { ?o rdfs:label ?l } UNION { ?o a ?l } } } FILTER(?f != t:3) }"
   s" {'head':{'vars':['f','o','l']},'results':{'bindings':[{'f':{'type':'uri','value':'urn:test:4'},'o':{'type':'uri','value':'urn:test:11'},'l':{'type':'literal','value':'Part'}},{'f':{'type':'uri','value':'urn:test:10'}}]}}"
   NODES-ANSWER
   \ t:5 has no label, so its OPTIONAL binds no ?k, whose own OPTIONAL binds
   \ ?o only maybe.
   s" SELECT * WHERE { ?f a t:11 OPTIONAL { ?f rdfs:label ?o OPTIONAL { ?f a ?k OPTIONAL { ?k rdfs:label ?o ; a ?z } } } }"
   s" {'head':{'vars':['f','o','k','z']},'results':{'bindings':[{'f':{'type':'uri','value':'urn:test:3'},'o':{'type':'literal','value':'Spindle'},'k':{'type':'uri','value':'urn:test:11'}},{'f':{'type':'uri','value':'urn:test:4'},'o':{'type':'literal','value':'Bolt'},'k':{'type':'uri','value':'urn:test:11'}},{'f':{'type':'uri','value':'urn:test:5'}}]}}"
   NODES-ANSWER
   \ A met branch drops the null test of the column the meet's `=` reads;
   \ the one left is the outer triple's edge branch.
   s" SELECT ?s ?w WHERE { ?s a t:10 OPTIONAL { ?s t:30 ?w } }"
   s" u.s IS NOT NULL" 1
   s" {'head':{'vars':['s','w']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'w':{'type':'literal','value':'1200','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:2'},'w':{'type':'literal','value':'950.5','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}}]}}"
   TIMES
   \ A constant two triples hold on one kept row is one condition.
   s" SELECT ?s WHERE { ?s rdfs:label 'Lathe' . ?s rdfs:label 'Lathe' }"
   s" .label = $1::text" 1
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}}]}}"
   TIMES
   \ A negated predicate's null test comes after the WHERE's conditions.
   s" SELECT ?o WHERE { t:1 !t:21 ?o }"
   s" IS NOT TRUE AND u.p IS NOT NULL" s" u.p IS NOT NULL AND (u.p IN"
   s" {'head':{'vars':['o']},'results':{'bindings':[{'o':{'type':'literal','value':'Lathe'}},{'o':{'type':'uri','value':'urn:test:10'}},{'o':{'type':'literal','value':'1200','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'o':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   ALONE
   \ A variable needs no null test of a column never NULL, nor of one a
   \ FILTER's `=` reads.
   s" SELECT ?s ?l WHERE { ?s rdfs:label ?l FILTER(?l = 'Lathe') }"
   s" .label = sparql_test.string(" s" .label IS NOT NULL"
   s" {'head':{'vars':['s','l']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'l':{'type':'literal','value':'Lathe'}}]}}"
   SPELLED-ALONE
   \ An equality an EXISTS reads leaves the outer variable's null test.
   s" SELECT ?s ?l WHERE { ?s rdfs:label ?l FILTER(?s IN (t:2, t:5)) FILTER NOT EXISTS { ?x rdfs:label ?z FILTER(?l = 'Lathe') } }"
   s" {'head':{'vars':['s','l']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:2'},'l':{'type':'literal','value':'Mill'}}]}}"
   SPELLED
   \ A FILTER's `=` on a column drops every slot's null test of it.
   s" SELECT ?s ?o WHERE { ?s t:94 ?o FILTER(?o = t:601) }"
   s" .id = sparql_test.id(" s" .id IS NOT NULL"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:601'},'o':{'type':'uri','value':'urn:test:601'}}]}}"
   SPELLED-ALONE
   \ A join's `=` on a column drops every slot's null test of it.
   s" SELECT ?s ?t WHERE { ?s t:94 ?o . ?t t:94 ?o }"
   s" t1.id = t3.id" s" .id IS NOT NULL"
   s" {'head':{'vars':['s','t']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:601'},'t':{'type':'uri','value':'urn:test:601'}},{'s':{'type':'uri','value':'urn:test:602'},'t':{'type':'uri','value':'urn:test:602'}}]}}"
   SPELLED-ALONE
   \ An EXISTS group's own FILTER `=` drops its slots' null tests.
   s" SELECT ?s WHERE { ?s t:94 ?o FILTER(?o = t:601) FILTER EXISTS { ?y t:94 ?z FILTER(?z = t:602) } }"
   s" t3.id = sparql_test.id(" s" .id IS NOT NULL"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:601'}}]}}"
   SPELLED-ALONE
   \ An outer variable's `=` drops a later slot's null test of its column.
   s" SELECT ?s WHERE { ?s t:94 ?o FILTER(?o = t:601) FILTER EXISTS { ?s t:94 ?z } }"
   s" t3.id = t1.id" s" .id IS NOT NULL"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:601'}}]}}"
   SPELLED-ALONE
   \ An outer variable's `=` drops an earlier slot's null test of its column.
   s" SELECT ?s WHERE { ?s t:94 ?o FILTER(?o = t:601) FILTER EXISTS { ?z t:94 ?s } }"
   s" t3.id = t1.id" s" .id IS NOT NULL"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:601'}}]}}"
   SPELLED-ALONE
   \ An EXISTS's `=` with the outer row drops a kept row's earlier null
   \ test of its column.
   s" SELECT ?s WHERE { ?s rdfs:label ?l FILTER EXISTS { ?x a ?m . ?x a ?s } }"
   s" kind IS NOT NULL" 0
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:11'}}]}}"
   ON-NODES
   \ A kept row read twice tests its column once, and not its subject a
   \ join's `=` reads. The third test is the document's.
   s" SELECT ?y WHERE { ?x a ?y . ?y rdfs:label ?z . ?y rdfs:label ?w }"
   s" IS NOT NULL" 3
   s" {'head':{'vars':['y']},'results':{'bindings':[{'y':{'type':'uri','value':'urn:test:10'}},{'y':{'type':'uri','value':'urn:test:10'}},{'y':{'type':'uri','value':'urn:test:11'}},{'y':{'type':'uri','value':'urn:test:11'}},{'y':{'type':'uri','value':'urn:test:11'}}]}}"
   ON-NODES
   \ An EXISTS reading a maybe bound outer variable tests its column in the
   \ ELSE piece of its split alone: the other's gate `=` reads it.
   s" SELECT ?s ?o WHERE { ?s rdfs:label ?l OPTIONAL { { SELECT ?s ?o WHERE { ?s t:94 ?o } } } FILTER EXISTS { ?o t:94 ?z } }"
   s" t6.id IS NOT NULL" 1
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:4'}},{'s':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:11'}},{'s':{'type':'uri','value':'urn:test:20'}},{'s':{'type':'uri','value':'urn:test:30'}},{'s':{'type':'uri','value':'urn:test:40'}},{'s':{'type':'uri','value':'urn:test:41'}},{'s':{'type':'uri','value':'urn:test:42'}},{'s':{'type':'uri','value':'urn:test:43'}}]}}"
   SPELLED-TIMES
   \ The FILTER reads ?f, maybe bound outside, from the group's column: 1 keeps
   \ 5 of 3 and 5. The two `IS NULL OR` are the ON's and the lateral's.
   s" SELECT ?s ?f WHERE { ?s t:30 ?w OPTIONAL { ?f t:20 ?s FILTER(?f = t:4) } OPTIONAL { ?f t:20 ?s FILTER NOT EXISTS { ?f rdfs:label ?l } } }"
   s" IS NULL OR" 2
   s" {'head':{'vars':['s','f']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'f':{'type':'uri','value':'urn:test:5'}},{'s':{'type':'uri','value':'urn:test:2'},'f':{'type':'uri','value':'urn:test:4'}},{'s':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:4'}}]}}"
   TIMES
   \ A variable the group binds only through a nested OPTIONAL stays maybe
   \ bound in the FILTER: 1's rows, with ?x unbound, meet 1 t:21 2 and go.
   s" SELECT ?s ?f ?x WHERE { ?s t:30 ?w OPTIONAL { ?f t:20 ?s OPTIONAL { ?f t:22 ?x } FILTER NOT EXISTS { ?x t:21 ?y } } }"
   s" {'head':{'vars':['s','f','x']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:2'},'f':{'type':'uri','value':'urn:test:4'},'x':{'type':'uri','value':'urn:test:4'}},{'s':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:4'}}]}}"
   EXPECT
   \ An EXISTS under `||` holding another: 3 keeps by the inner one, 5 by
   \ its own test, and 4 meets no t:21.
   s" SELECT ?s WHERE { ?s t:20 ?o FILTER(?s = t:5 || EXISTS { ?o t:21 ?x FILTER(?x = t:1 || EXISTS { ?x rdfs:label ?l }) }) }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:5'}}]}}"
   EXPECT
   \ An outer variable in two slots on one column meets it once.
   s" SELECT ?s WHERE { ?s t:94 ?o FILTER EXISTS { ?s t:94 ?s } }"
   s" t3.id = t1.id" 1
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:601'}},{'s':{'type':'uri','value':'urn:test:602'}}]}}"
   SPELLED-TIMES
   \ An EXISTS chain's later level over a predicate of several sources meets
   \ the earlier level's variable in each branch.
   s" SELECT ?s WHERE { ?s t:70 ?a FILTER EXISTS { ?a t:71 ?b . ?b t:70 ?c } }"
   s" CROSS JOIN LATERAL (" 1
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:42'}}]}}"
   TIMES
   \ A FILTER written twice is one condition.
   s" SELECT ?s ?w WHERE { ?s t:30 ?w FILTER(?w > 100) FILTER(?w > 100) }"
   s" sparql.relation('>'," 1
   s" {'head':{'vars':['s','w']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'w':{'type':'literal','value':'1200','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:2'},'w':{'type':'literal','value':'950.5','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}}]}}"
   TIMES
   \ A volatile condition is written at each writing.
   s" SELECT ?s WHERE { ?s t:30 ?w FILTER(RAND() < 2) FILTER(RAND() < 2) }"
   s" sparql.rand(" 2
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:4'}}]}}"
   TIMES ;

: SLOTS ( -- )
   s" SELECT ?l WHERE { t:1 rdfs:label ?l }"
   s" {'head':{'vars':['l']},'results':{'bindings':[{'l':{'type':'literal','value':'Lathe'}}]}}"
   EXPECT
   s" SELECT ?s WHERE { ?s a t:11 }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:4'}},{'s':{'type':'uri','value':'urn:test:5'}}]}}"
   EXPECT
   s" SELECT ?s ?o WHERE { ?s t:20 ?o }"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'o':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:4'},'o':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:5'},'o':{'type':'uri','value':'urn:test:1'}}]}}"
   EXPECT ;

\ A source joins only where its columns' shapes hold the pattern's
\ constants and meet the other patterns' shapes: a part its root, never
\ another part of it.
: SHAPES ( -- )
   s" SELECT ?s WHERE { ?s ?p 12 }"
   s" sparql_test.node"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}}]}}"
   WITHOUT
   s" SELECT ?l WHERE { ?s a ?l . ?l t:20 ?o }"
   s" sparql_test.node" DEAD
   s" SELECT ?s ?l WHERE { ?s t:20 t:1 . ?s rdfs:label ?l }"
   s" {'head':{'vars':['s','l']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'l':{'type':'literal','value':'Spindle'}}]}}"
   EXPECT ;

\ A part within a part meets the shapes it is within, as a part meets its
\ root, and never another part of them.
: NESTED-PARTS ( -- )
   s" SELECT ?l WHERE { ?s a ?l . ?l t:20 ?o }" NESTED-DEAD
   s" SELECT ?s ?l WHERE { ?s t:20 t:1 . ?s rdfs:label ?l }"
   s" {'head':{'vars':['s','l']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'l':{'type':'literal','value':'Spindle'}}]}}"
   NESTED
   s" SELECT ?s ?w WHERE { ?s t:20 t:1 . ?s t:30 ?w }"
   s" {'head':{'vars':['s','w']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'w':{'type':'literal','value':'12','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   NESTED
   s" SELECT ?x WHERE { ?x t:20 ?y . ?y t:21 ?z }"
   s" {'head':{'vars':['x']},'results':{'bindings':[]}}"
   NESTED ;

\ t:1's triples as bindings of ?p and ?o.
: LATHE ( -- str )
   s" {'head':{'vars':['p','o']},'results':{'bindings':[{'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'Lathe'}},{'p':{'type':'uri','value':'http://www.w3.org/1999/02/22-rdf-syntax-ns#type'},'o':{'type':'uri','value':'urn:test:10'}},{'p':{'type':'uri','value':'urn:test:21'},'o':{'type':'uri','value':'urn:test:2'}},{'p':{'type':'uri','value':'urn:test:30'},'o':{'type':'literal','value':'1200','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'p':{'type':'uri','value':'urn:test:31'},'o':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}" ;

\ A variable predicate reads every default-graph source.
: ALL-SOURCES ( -- )
   s" SELECT ?p ?o WHERE { t:1 ?p ?o }" LATHE EXPECT ;

\ A fused run lifts no source's own need: t:5, whose label is NULL, still
\ answers its constant rdf:type.
: CONSTANT-OBJECT ( -- )
   s" SELECT ?p ?o WHERE { t:5 ?p ?o }" s" CROSS JOIN LATERAL (VALUES " 1
   s" {'head':{'vars':['p','o']},'results':{'bindings':[{'p':{'type':'uri','value':'http://www.w3.org/1999/02/22-rdf-syntax-ns#type'},'o':{'type':'uri','value':'urn:test:11'}}]}}"
   ON-CONSTANT ;

\ A listed predicate matches through its key column; an unlisted one
\ reads no branch of the keyed source.
: KEY-SETS ( -- )
   s" SELECT ?s ?o WHERE { ?s t:70 ?o }"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'o':{'type':'uri','value':'urn:test:41'}},{'s':{'type':'uri','value':'urn:test:42'},'o':{'type':'uri','value':'urn:test:43'}}]}}"
   KEYED
   s" SELECT ?l WHERE { ?s t:72 ?l }"
   s" sparql_test.fact" DEAD ;

\ The subjects t:44 and t:46, whose base is "sap".
: SAP-BASED ( -- str )
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:44'}},{'s':{'type':'uri','value':'urn:test:46'}}]}}" ;

\ A listed plain string matches its key column as written, by IN or by `=` on
\ the base store; unlisted or tagged reads no branch, HAVING on ?b no key.
: STRING-KEYS ( -- )
   s" SELECT ?s WHERE { ?s t:85 'sap' }" SAP-BASED KEYED
   s" SELECT ?s WHERE { ?s t:85 'sap'^^<http://www.w3.org/2001/XMLSchema#string> }"
   SAP-BASED KEYED
   s" SELECT ?s WHERE { ?s t:85 ?b FILTER(?b = 'sap') }" SAP-BASED BASE-KEYED
   s" SELECT ?s WHERE { ?s t:85 ?b FILTER('sap' = ?b) }" SAP-BASED BASE-KEYED
   s" SELECT ?s WHERE { VALUES ?s { t:44 t:45 t:1 } OPTIONAL { ?s t:85 ?b } FILTER(?b = 'sap') }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:44'}}]}}"
   BASE-KEYED
   s" SELECT ?s WHERE { ?s t:85 ?b FILTER(?b IN ('sap', 'mrp')) }" SAP-BASED
   KEYED
   s" SELECT ?l WHERE { ?l t:85 'mrp' }" s" sparql_test.base" DEAD
   s" SELECT ?l WHERE { ?l t:85 'sap'@en }" s" sparql_test.base" DEAD
   s" SELECT ?b (COUNT(*) AS ?n) WHERE { ?s t:85 ?b } GROUP BY ?b HAVING(?b = 'sap')"
   s" bid"
   s" {'head':{'vars':['b','n']},'results':{'bindings':[{'b':{'type':'literal','value':'sap'},'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   BASE-WITHOUT ;

\ t:70's triples, the only ones of t:70 or t:72.
: FACTS-70 ( -- str )
   s" {'head':{'vars':['s','p','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'p':{'type':'uri','value':'urn:test:70'},'o':{'type':'uri','value':'urn:test:41'}},{'s':{'type':'uri','value':'urn:test:42'},'p':{'type':'uri','value':'urn:test:70'},'o':{'type':'uri','value':'urn:test:43'}}]}}" ;

\ A FILTER, IN list or VALUES column fixing a keyed slot's variable matches
\ its key column; an unlisted IRI no row; HAVING, union or nested group no key.
: FIXED-KEYS ( -- )
   s" SELECT ?s ?p ?o WHERE { ?s ?p ?o FILTER(?p = t:70) }"
   FACTS-70 FACT-KEYED
   s" SELECT ?s ?p ?o WHERE { ?s ?p ?o FILTER(sameTerm(?p, t:70)) }"
   FACTS-70 FACT-KEYED
   s" SELECT ?s ?p ?o WHERE { ?s ?p ?o FILTER(?p IN (t:70, t:99)) }"
   s" pid = ANY(E'{700,701}'::bigint[])"
   FACTS-70 [: FACT-STORE ;] HOLDS-ON
   s" SELECT ?s ?p ?x WHERE { VALUES (?p ?x) { (t:70 1) (t:71 2) } ?s ?p ?o }"
   s" pid = ANY(t1.v0k2)"
   s" {'head':{'vars':['s','p','x']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'p':{'type':'uri','value':'urn:test:70'},'x':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:42'},'p':{'type':'uri','value':'urn:test:70'},'x':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:43'},'p':{'type':'uri','value':'urn:test:71'},'x':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   [: FACT-STORE ;] HOLDS-ON
   s" SELECT ?s ?p ?x WHERE { { VALUES (?p ?x) { (t:70 1) (t:71 2) } FILTER(?x > 0) } ?s ?p ?o }"
   s" FROM (VALUES"
   s" {'head':{'vars':['s','p','x']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'p':{'type':'uri','value':'urn:test:70'},'x':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:42'},'p':{'type':'uri','value':'urn:test:70'},'x':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:43'},'p':{'type':'uri','value':'urn:test:71'},'x':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   [: FACT-STORE ;] HOLDS-ON
   s" SELECT ?s ?p ?o WHERE { ?s ?p ?o FILTER(?p IN (t:99)) }"
   s" WHERE false"
   s" {'head':{'vars':['s','p','o']},'results':{'bindings':[]}}"
   [: FACT-STORE ;] HOLDS-ON
   s" SELECT ?p (COUNT(*) AS ?n) WHERE { ?s ?p ?o } GROUP BY ?p HAVING(?p = t:70)"
   s" pid"
   s" {'head':{'vars':['p','n']},'results':{'bindings':[{'p':{'type':'uri','value':'urn:test:70'},'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   FACT-WITHOUT ;

\ A one-row VALUES of the WHERE writes no column for a variable only the
\ projection names, which writes its cell, UNDEF unbound; a two-row one
\ writes every column.
: ONE-ROW-VALUES-IN ( ^ARENA:arena -- )
   {: a:^ :}
   s" SELECT ?s ?p ?x ?y WHERE { VALUES (?p ?x ?y) { (t:70 1 UNDEF) } ?s ?p ?o }"
   a FACT-STORE a ANSWER-ON {: sql:^ doc:^ :}
   sql $ s" AS d(v0,v0k2))" STR:CONTAINS? TTRUE
   doc $ s" {'head':{'vars':['s','p','x','y']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'p':{'type':'uri','value':'urn:test:70'},'x':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:42'},'p':{'type':'uri','value':'urn:test:70'},'x':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   a UNQUOTE $ a false SAME? dup TTRUE 0= if doc $ type cr then
   s" SELECT ?s ?p ?x ?y WHERE { VALUES (?p ?x ?y) { (t:70 1 UNDEF) (t:71 2 'b') } ?s ?p ?o }"
   a FACT-STORE a ANSWER-ON {: sql2:^ doc2:^ :}
   sql2 $ s" AS d(v0,v1,v2,v0k2))" STR:CONTAINS? TTRUE
   doc2 $ s" {'head':{'vars':['s','p','x','y']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'p':{'type':'uri','value':'urn:test:70'},'x':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:42'},'p':{'type':'uri','value':'urn:test:70'},'x':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:43'},'p':{'type':'uri','value':'urn:test:71'},'x':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'},'y':{'type':'literal','value':'b'}}]}}"
   a UNQUOTE $ a false SAME? dup TTRUE 0= if doc2 $ type cr then ;

: ONE-ROW-VALUES ( -- ) [: ONE-ROW-VALUES-IN ;] ARENA:WITH ;

\ Two VALUES of one variable join on it, whether `*` or a name projects it.
: JOINED-VALUES ( -- )
   s" {'head':{'vars':['x']},'results':{'bindings':[]}}" {: nothing:str :}
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   {: two:str :}
   s" SELECT * WHERE { VALUES ?x {1} VALUES ?x {2} }" nothing EXPECT
   s" SELECT ?x WHERE { VALUES ?x {1} VALUES ?x {2} }" nothing EXPECT
   s" SELECT * WHERE { VALUES ?x {1 2} VALUES ?x {2} }" two EXPECT
   s" SELECT ?x WHERE { VALUES ?x {1 2} VALUES ?x {2} }" two EXPECT ;

\ A one-row VALUES with no variable, one empty solution, answers one row
\ alone and, trailing the query, leaves its rows as they are.
: EMPTY-ROW-VALUES ( -- )
   s" SELECT * WHERE { VALUES () { () } }"
   s" {'head':{'vars':[]},'results':{'bindings':[{}]}}" EXPECT
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'}},{'s':{'type':'uri','value':'urn:test:42'}}]}}"
   {: rows:str :}
   s" SELECT ?s WHERE { ?s t:70 ?o }" rows EXPECT
   s" SELECT ?s WHERE { ?s t:70 ?o } VALUES () { () }" rows EXPECT ;

\ A VALUES of IRIs opening a group whose triples right after it do not read
\ its variable joins as a table, first, so the triple reading the variable
\ meets it next, of one row or of several.
: OPENING-VALUES ( -- )
   s" SELECT ?s ?x WHERE { VALUES ?o { t:41 } { ?s t:71 ?x } ?x t:70 ?o }"
   s" FROM (SELECT * FROM (VALUES ($1)) AS d(v0)) AS t1 CROSS JOIN sparql_test.fact AS t2 CROSS JOIN sparql_test.fact AS t3 WHERE t2.pid = ANY(E'{700,701}'::bigint[]) AND t2.o = sparql_test.id(t1.v0)"
   s" {'head':{'vars':['s','x']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:43'},'x':{'type':'uri','value':'urn:test:40'}}]}}"
   [: FACT-STORE ;] HOLDS-ON
   s" SELECT ?x ?o WHERE { VALUES ?o { t:41 t:43 t:40 } { ?x ?p ?y } ?x t:70 ?o }"
   s" FROM (SELECT * FROM (VALUES ($1),($2),($3)) AS d(v0)) AS t1 CROSS JOIN sparql_test.fact AS t2 CROSS JOIN sparql_test.fact AS t3 WHERE t2.pid = ANY(E'{700,701}'::bigint[]) AND t2.o = sparql_test.id(t1.v0)"
   s" {'head':{'vars':['x','o']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:40'},'o':{'type':'uri','value':'urn:test:41'}},{'x':{'type':'uri','value':'urn:test:42'},'o':{'type':'uri','value':'urn:test:43'}}]}}"
   [: FACT-STORE ;] HOLDS-ON ;

\ ?o's ?p, unbound for ?o 41, NOT IN (t:70, t:99), t:99 keyed by no row,
\ and != t:71.
: NEGATED-70 ( -- str )
   s" {'head':{'vars':['o','n','u','z']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:41'}},{'o':{'type':'uri','value':'urn:test:43'},'n':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'u':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'z':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'}},{'o':{'type':'uri','value':'urn:test:40'},'n':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'u':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'z':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'}}]}}" ;

\ ?b, a keyed string, NOT IN and != t:70.
: NEGATED-BASES ( -- str )
   s" {'head':{'vars':['s','n','u']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:44'},'n':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'u':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'}},{'s':{'type':'uri','value':'urn:test:45'},'n':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'u':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'}},{'s':{'type':'uri','value':'urn:test:46'},'n':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'u':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'}}]}}" ;

: UNMATCHED-KEYS ( -- )
   s" SELECT ?o (?p NOT IN (t:70, t:99) AS ?n) (?p != t:71 AS ?u) (t:99 != ?p AS ?z) WHERE { ?s ?q ?o OPTIONAL { ?o ?p ?x } }"
   s" (NOT (t1.pid = ANY(E'{700,701}'::bigint[])))" NEGATED-70
   [: FACT-STORE ;] HOLDS-ON
   s" SELECT ?o (?p NOT IN (t:70, t:99) AS ?n) (?p != t:71 AS ?u) (t:99 != ?p AS ?z) WHERE { ?s ?q ?o OPTIONAL { ?o ?p ?x } }"
   s" (NOT (t1.pid = (E'{710}'::bigint[])[1]))" NEGATED-70
   [: FACT-STORE ;] HOLDS-ON
   s" SELECT ?o (!(?p IN (t:70, t:99)) AS ?n) (!(?p = t:71) AS ?u) (!(t:99 = ?p) AS ?z) WHERE { ?s ?q ?o OPTIONAL { ?o ?p ?x } }"
   s" coalesce((t1.p IN (" NEGATED-70 [: FACT-STORE ;] HOLDS-ON
   s" SELECT ?s ?p ?o WHERE { ?s ?p ?o FILTER(?p NOT IN (t:70, t:99)) }"
   s" (NOT (t1.pid = ANY(E'{700,701}'::bigint[])))"
   s" {'head':{'vars':['s','p','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:43'},'p':{'type':'uri','value':'urn:test:71'},'o':{'type':'uri','value':'urn:test:40'}}]}}"
   [: FACT-STORE ;] HOLDS-ON
   s" SELECT ?s ?p ?o WHERE { ?s ?p ?o FILTER(?p != t:71) }"
   s" (NOT (t1.pid = (E'{710}'::bigint[])[1]))"
   s" {'head':{'vars':['s','p','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'p':{'type':'uri','value':'urn:test:70'},'o':{'type':'uri','value':'urn:test:41'}},{'s':{'type':'uri','value':'urn:test:42'},'p':{'type':'uri','value':'urn:test:70'},'o':{'type':'uri','value':'urn:test:43'}}]}}"
   [: FACT-STORE ;] HOLDS-ON
   s" SELECT ?s ?p ?o WHERE { ?s ?p ?o FILTER(?p NOT IN (t:99)) }"
   s" coalesce((t1.p NOT IN ("
   s" {'head':{'vars':['s','p','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'p':{'type':'uri','value':'urn:test:70'},'o':{'type':'uri','value':'urn:test:41'}},{'s':{'type':'uri','value':'urn:test:42'},'p':{'type':'uri','value':'urn:test:70'},'o':{'type':'uri','value':'urn:test:43'}},{'s':{'type':'uri','value':'urn:test:43'},'p':{'type':'uri','value':'urn:test:71'},'o':{'type':'uri','value':'urn:test:40'}}]}}"
   [: FACT-STORE ;] HOLDS-ON
   s" SELECT ?s (?b NOT IN (t:70) AS ?n) (?b != t:70 AS ?u) WHERE { ?s t:85 ?b }"
   s" ) NOT IN ($" NEGATED-BASES [: BASE-STORE ;] HOLDS-ON ;

: FACT-TIMES-IN ( str str n str ^ARENA:arena -- )
   {: a:^ :} a FACT-STORE a TIMES-ON ;

\ On FACT-STORE the query answers the expected document and its statement
\ names t n times.
: FACT-TIMES ( str str n str -- ) [: FACT-TIMES-IN ;] ARENA:WITH ;

\ A FILTER's IRI `=`, sameTerm or IN under `&&` and `||` alone is plain, with
\ no CASE for a maybe unbound ?k; under `!`, as `!=` or in a BIND, coalesced.
: PLAIN-CONDITIONS ( -- )
   s" SELECT ?s ?p ?o WHERE { ?s ?p ?o FILTER(sameTerm(?p, t:70)) }"
   s" ,false)" 0 FACTS-70 FACT-TIMES
   s" SELECT ?s ?p ?o WHERE { ?s ?p ?o FILTER(?p IN (t:70, t:99)) }"
   s" ,false)" 0 FACTS-70 FACT-TIMES
   s" SELECT ?s ?k WHERE { VALUES ?s { t:1 t:10 } OPTIONAL { ?s a ?k } FILTER(?k = t:10 || ?k IN (t:11, t:12)) }"
   s" ,false)" 0
   s" {'head':{'vars':['s','k']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'k':{'type':'uri','value':'urn:test:10'}}]}}"
   ON-NODES
   s" SELECT ?s ?k WHERE { VALUES ?s { t:1 t:10 } OPTIONAL { ?s a ?k } FILTER(?k = t:10 || ?k IN (t:11, t:12)) }"
   s" CASE WHEN" 0
   s" {'head':{'vars':['s','k']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'k':{'type':'uri','value':'urn:test:10'}}]}}"
   ON-NODES
   s" SELECT ?s ?p ?o WHERE { ?s ?p ?o FILTER(!(?p = t:70 || ?p = t:99)) }"
   s" ,false)" 2
   s" {'head':{'vars':['s','p','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:43'},'p':{'type':'uri','value':'urn:test:71'},'o':{'type':'uri','value':'urn:test:40'}}]}}"
   FACT-TIMES
   s" SELECT ?s ?k ?b WHERE { VALUES ?s { t:1 t:10 } OPTIONAL { ?s a ?k } BIND(?k = t:10 AS ?b) }"
   s" ,false)" 1
   s" {'head':{'vars':['s','k','b']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'k':{'type':'uri','value':'urn:test:10'},'b':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'}},{'s':{'type':'uri','value':'urn:test:10'}}]}}"
   ON-NODES ;

\ t:70 and t:71 counted, t:70 under its keys 700 and 701.
: COUNTED-70 ( -- str )
   s" {'head':{'vars':['p','n']},'results':{'bindings':[{'p':{'type':'uri','value':'urn:test:70'},'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'p':{'type':'uri','value':'urn:test:71'},'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}" ;

: COUNT-70 ( -- str )
   s" SELECT ?p (COUNT(*) AS ?n) WHERE { ?s ?p ?o } GROUP BY ?p HAVING(?p IN (t:70, t:71))" ;

\ The scalar subquery that reads the fact source's p for its key pid.
: LOOKED-UP ( -- str )
   s" (SELECT a.p FROM sparql_test.predicate AS a WHERE a.pid = " ;

\ A union's partial, a lone scan's or a branch's, groups a `lookup` slot on
\ its key column, t:70's keys regrouped; with no `lookup` it answers the same.
: KEY-GROUPS ( -- )
   COUNT-70 LOOKED-UP COUNTED-70
   [: LOOKUP-STORE ;] HOLDS-ON
   s" SELECT ?p (COUNT(*) AS ?n) (MIN(?s) AS ?lo) WHERE { ?s ?p ?o } GROUP BY ?p HAVING(?p IN (t:70, t:71))"
   LOOKED-UP
   s" {'head':{'vars':['p','n','lo']},'results':{'bindings':[{'p':{'type':'uri','value':'urn:test:70'},'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'},'lo':{'type':'uri','value':'urn:test:40'}},{'p':{'type':'uri','value':'urn:test:71'},'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'},'lo':{'type':'uri','value':'urn:test:43'}}]}}"
   [: LOOKUP-STORE ;] HOLDS-ON
   COUNT-70 COUNTED-70 EXPECT
   \ So do a union split by ?g and the fact source grouped whole.
   s" SELECT ?g ?p (COUNT(*) AS ?n) WHERE { GRAPH ?g { ?s ?p ?o } } GROUP BY ?g ?p HAVING(?p IN (t:70, t:71))"
   LOOKED-UP
   s" {'head':{'vars':['g','p','n']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:facts'},'p':{'type':'uri','value':'urn:test:70'},'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'g':{'type':'uri','value':'urn:test:facts'},'p':{'type':'uri','value':'urn:test:71'},'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   [: GRAPHED-STORE ;] HOLDS-ON
   COUNT-70 LOOKED-UP COUNTED-70
   [: LOOKUP-FACT-STORE ;] HOLDS-ON
   \ So does a union split by constant predicates, keys 700 and 701 one ?o.
   s" SELECT ?p ?o (MIN(?s) AS ?m) WHERE { ?s ?p ?o } GROUP BY ?p ?o"
   LOOKED-UP
   s" {'head':{'vars':['p','o','m']},'results':{'bindings':[{'p':{'type':'uri','value':'urn:test:90'},'o':{'type':'uri','value':'urn:test:70'},'m':{'type':'uri','value':'urn:test:40'}},{'p':{'type':'uri','value':'urn:test:90'},'o':{'type':'uri','value':'urn:test:71'},'m':{'type':'uri','value':'urn:test:43'}},{'p':{'type':'uri','value':'urn:test:91'},'o':{'type':'uri','value':'urn:test:70'},'m':{'type':'uri','value':'urn:test:40'}},{'p':{'type':'uri','value':'urn:test:91'},'o':{'type':'uri','value':'urn:test:71'},'m':{'type':'uri','value':'urn:test:43'}},{'p':{'type':'uri','value':'urn:test:92'},'o':{'type':'uri','value':'urn:test:70'},'m':{'type':'uri','value':'urn:test:40'}},{'p':{'type':'uri','value':'urn:test:92'},'o':{'type':'uri','value':'urn:test:71'},'m':{'type':'uri','value':'urn:test:43'}},{'p':{'type':'uri','value':'urn:test:93'},'o':{'type':'uri','value':'urn:test:70'},'m':{'type':'uri','value':'urn:test:40'}},{'p':{'type':'uri','value':'urn:test:93'},'o':{'type':'uri','value':'urn:test:71'},'m':{'type':'uri','value':'urn:test:43'}}]}}"
   [: LOOKUP-OBJECT-STORE ;] HOLDS-ON
   \ So do two sources of one `from` counted in one scan.
   COUNT-70 LOOKED-UP
   s" {'head':{'vars':['p','n']},'results':{'bindings':[{'p':{'type':'uri','value':'urn:test:70'},'n':{'type':'literal','value':'4','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'p':{'type':'uri','value':'urn:test:71'},'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   [: TWO-FACT-STORE ;] HOLDS-ON
   \ The inner OPTIONAL keeps the outer one's group, its key read as is.
   s" SELECT ?p (COUNT(*) AS ?n) WHERE { ?x ?p2 ?y OPTIONAL { ?y ?p ?o OPTIONAL { ?o ?q ?z } } } GROUP BY ?p"
   LOOKED-UP
   s" {'head':{'vars':['p','n']},'results':{'bindings':[{'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'p':{'type':'uri','value':'urn:test:70'},'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'p':{'type':'uri','value':'urn:test:71'},'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   [: LOOKUP-FACT-STORE ;] HOLDS-ON ;

\ Sources by a unique subject: of the fact table, urn:a's object the p of
\ predicate's row by pid; of node 1, urn:t's its kind and urn:na's its label.
: FENCE-LOOKUP-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(s,'{sources}','[{\"from\":\"sparql_test.fact\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id\",\"indexed\":true,\"unique\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:a\"}},\"o\":{\"col\":\"p\",\"shape\":\"id\",\"indexed\":true,\"key\":{\"col\":\"pid\",\"set\":\"predicates\",\"lookup\":{\"from\":\"sparql_test.predicate\",\"on\":\"pid\"}}}},{\"from\":\"(SELECT * FROM sparql_test.node WHERE id = 1)\",\"graph\":null,\"s\":{\"col\":\"id\",\"shape\":\"id\",\"indexed\":true,\"unique\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:t\"}},\"o\":{\"col\":\"kind\",\"shape\":\"id\",\"indexed\":true}},{\"from\":\"(SELECT * FROM sparql_test.node WHERE id = 1)\",\"graph\":null,\"s\":{\"col\":\"id\",\"shape\":\"id\",\"indexed\":true,\"unique\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:na\"}},\"o\":{\"col\":\"label\",\"shape\":\"string\",\"indexed\":true}}]')::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ The query on MISSING-STORE names t and answers as w on LOOKUP-STORE.
: MISSING-AS ( str str str ^ARENA:arena -- )
   {: q:str t:str w:str a:^ :}
   w a LOOKUP-STORE a ANSWER-ON nip {: want:^ :}
   q a MISSING-STORE a ANSWER-ON {: sql:^ got:^ :}
   sql $ t STR:CONTAINS? TTRUE
   got $ want $ a false SAME? TTRUE ;

\ The fact keyed 710, which the `lookup` lacks, is in no solution, joined or
\ grouped by its key; a HAVING on ?p would hide a group with ?p unbound.
: MISSING-ROWS ( -- )
   s" SELECT * WHERE { ?s ?p ?o }"
   s" LEFT JOIN t1 AS up"
   s" SELECT * WHERE { ?s ?p ?o FILTER(?p != t:71) }"
   [: MISSING-AS ;] ARENA:WITH
   s" SELECT ?p (COUNT(*) AS ?n) WHERE { ?s ?p ?o } GROUP BY ?p"
   s" (SELECT a.p FROM t1 AS a WHERE a.pid = "
   s" SELECT ?p (COUNT(*) AS ?n) WHERE { ?s ?p ?o FILTER(?p != t:71) } GROUP BY ?p"
   [: MISSING-AS ;] ARENA:WITH ;

\ Two lookups of one part on a row two sources share each read their own
\ table: ?l the predicate of the fact's pid, ?m the label of its object.
: TWO-LOOKUPS ( -- )
   s" SELECT * WHERE { ?s <urn:a> ?l . ?s <urn:b> ?m }"
   s" LEFT JOIN sparql_test.node AS t1o2 ON t1o2.id = t1.o"
   s" {'head':{'vars':['s','l','m']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'l':{'type':'uri','value':'urn:test:70'},'m':{'type':'literal','value':'B'}},{'s':{'type':'uri','value':'urn:test:42'},'l':{'type':'uri','value':'urn:test:70'},'m':{'type':'literal','value':'é'}},{'s':{'type':'uri','value':'urn:test:43'},'l':{'type':'uri','value':'urn:test:71'},'m':{'type':'literal','value':'b'}}]}}"
   [: TWO-LOOKUP-STORE ;] HOLDS-ON ;

\ One table by a unique subject: t:85's object k, t:86's the lookup's p by
\ lid: t:70 for 851, NULL for 852, no row for 853, a NULL lid for 854.
: KEPT-LOOKUP-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" {'bytes':1048576,'shapes':{'id':{'in':'sparql_test.id','out':'sparql_test.id_term','holds':'uri'}},'keys':{'facts':'bigint[]'},'sources':[{'from':'(SELECT * FROM (VALUES (851::bigint,1::bigint,700::bigint),(852,1,701),(853,1,702),(854,1,NULL)) t(id,k,lid))','graph':null,'s':{'col':'id','shape':'id','indexed':true,'unique':true},'p':{'term':{'type':'uri','value':'urn:test:85'}},'o':{'col':'k','shape':'id','indexed':true}},{'from':'(SELECT * FROM (VALUES (851::bigint,1::bigint,700::bigint),(852,1,701),(853,1,702),(854,1,NULL)) t(id,k,lid))','graph':null,'s':{'col':'id','shape':'id','indexed':true,'unique':true},'p':{'term':{'type':'uri','value':'urn:test:86'}},'o':{'col':'p','shape':'id','indexed':true,'key':{'col':'lid','set':'facts','lookup':{'from':'(SELECT * FROM (VALUES (700::bigint,70::bigint),(701,NULL)) t(pid,p))','on':'pid'}}}}]}"
   a UNQUOTE s" {'facts':{'urn:test:70':'{700}','urn:test:72':'{799}'}}" a UNQUOTE
   a STORE-TEXTS ;

: KEPT-LOOKUP-IN ( str str ^ARENA:arena -- )
   {: q:str w:str a:^ :}
   q a KEPT-LOOKUP-STORE a ANSWER-ON {: sql:^ doc:^ :}
   doc $ w a UNQUOTE $ a false SAME? dup TTRUE
   0= if doc $ type cr then ;

\ An OPTIONAL of the kept row's lookup slot binds ?l only where the lookup
\ holds a value, and a FILTER of ?l keeps no row where it is unbound.
: KEPT-LOOKUPS ( -- )
   s" SELECT ?s ?l WHERE { ?s t:85 ?m OPTIONAL { ?s t:86 ?l } }"
   s" {'head':{'vars':['s','l']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:851'},'l':{'type':'uri','value':'urn:test:70'}},{'s':{'type':'uri','value':'urn:test:852'}},{'s':{'type':'uri','value':'urn:test:853'}},{'s':{'type':'uri','value':'urn:test:854'}}]}}"
   [: KEPT-LOOKUP-IN ;] ARENA:WITH
   s" SELECT ?s ?l WHERE { ?s t:85 ?m OPTIONAL { ?s t:86 ?l } FILTER(?l != t:72) }"
   s" {'head':{'vars':['s','l']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:851'},'l':{'type':'uri','value':'urn:test:70'}}]}}"
   [: KEPT-LOOKUP-IN ;] ARENA:WITH ;


\ A `lookup` a fence joins on t:851's kept row is read in the fence alone:
\ t:851's and t:852's rows and three subjects with their joins make eight,
\ and past the OPTIONAL t:851's t:86 for ?c1 opens the fence that ?c0's joins.
: FENCE-KEYS ( -- )
   s" SELECT * WHERE { t:851 t:85 ?k . t:852 t:85 ?k2 . ?w0 t:86 ?c0 . ?w1 t:86 ?c1 . ?w2 t:86 ?c2 OPTIONAL { ?w0 t:85 ?z } t:851 t:86 ?c1 . t:851 t:86 ?c0 }"
   s" {'head':{'vars':['k','k2','w0','c0','w1','c1','w2','c2','z']},'results':{'bindings':[{'k':{'type':'uri','value':'urn:test:1'},'k2':{'type':'uri','value':'urn:test:1'},'w0':{'type':'uri','value':'urn:test:851'},'c0':{'type':'uri','value':'urn:test:70'},'w1':{'type':'uri','value':'urn:test:851'},'c1':{'type':'uri','value':'urn:test:70'},'w2':{'type':'uri','value':'urn:test:851'},'c2':{'type':'uri','value':'urn:test:70'},'z':{'type':'uri','value':'urn:test:1'}}]}}"
   [: KEPT-LOOKUP-IN ;] ARENA:WITH ;

\ A `lookup` a fence joins is joined again, the FROM item of a fence of its
\ own, where ?x's urn:a reads it past the fence: each fact's subject with
\ node 1 seven times.
: FENCE-LOOKUP ( -- )
   s" SELECT * WHERE { ?y0 <urn:t> ?c0 . ?y1 <urn:t> ?c1 . ?y2 <urn:t> ?c2 . ?y3 <urn:t> ?c3 . ?y4 <urn:t> ?c4 . ?y5 <urn:t> ?c5 . ?y6 <urn:t> ?c6 . ?x <urn:a> ?a OPTIONAL { ?y0 <urn:na> ?n } ?x <urn:a> ?a2 }"
   s" FROM sparql_test.predicate AS t10o WHERE t10o.pid = t11.c1 AND"
   s" {'head':{'vars':['y0','c0','y1','c1','y2','c2','y3','c3','y4','c4','y5','c5','y6','c6','x','a','n','a2']},'results':{'bindings':[{'y0':{'type':'uri','value':'urn:test:1'},'c0':{'type':'uri','value':'urn:test:10'},'y1':{'type':'uri','value':'urn:test:1'},'c1':{'type':'uri','value':'urn:test:10'},'y2':{'type':'uri','value':'urn:test:1'},'c2':{'type':'uri','value':'urn:test:10'},'y3':{'type':'uri','value':'urn:test:1'},'c3':{'type':'uri','value':'urn:test:10'},'y4':{'type':'uri','value':'urn:test:1'},'c4':{'type':'uri','value':'urn:test:10'},'y5':{'type':'uri','value':'urn:test:1'},'c5':{'type':'uri','value':'urn:test:10'},'y6':{'type':'uri','value':'urn:test:1'},'c6':{'type':'uri','value':'urn:test:10'},'x':{'type':'uri','value':'urn:test:40'},'a':{'type':'uri','value':'urn:test:70'},'a2':{'type':'uri','value':'urn:test:70'},'n':{'type':'literal','value':'Lathe'}},{'y0':{'type':'uri','value':'urn:test:1'},'c0':{'type':'uri','value':'urn:test:10'},'y1':{'type':'uri','value':'urn:test:1'},'c1':{'type':'uri','value':'urn:test:10'},'y2':{'type':'uri','value':'urn:test:1'},'c2':{'type':'uri','value':'urn:test:10'},'y3':{'type':'uri','value':'urn:test:1'},'c3':{'type':'uri','value':'urn:test:10'},'y4':{'type':'uri','value':'urn:test:1'},'c4':{'type':'uri','value':'urn:test:10'},'y5':{'type':'uri','value':'urn:test:1'},'c5':{'type':'uri','value':'urn:test:10'},'y6':{'type':'uri','value':'urn:test:1'},'c6':{'type':'uri','value':'urn:test:10'},'x':{'type':'uri','value':'urn:test:42'},'a':{'type':'uri','value':'urn:test:70'},'a2':{'type':'uri','value':'urn:test:70'},'n':{'type':'literal','value':'Lathe'}},{'y0':{'type':'uri','value':'urn:test:1'},'c0':{'type':'uri','value':'urn:test:10'},'y1':{'type':'uri','value':'urn:test:1'},'c1':{'type':'uri','value':'urn:test:10'},'y2':{'type':'uri','value':'urn:test:1'},'c2':{'type':'uri','value':'urn:test:10'},'y3':{'type':'uri','value':'urn:test:1'},'c3':{'type':'uri','value':'urn:test:10'},'y4':{'type':'uri','value':'urn:test:1'},'c4':{'type':'uri','value':'urn:test:10'},'y5':{'type':'uri','value':'urn:test:1'},'c5':{'type':'uri','value':'urn:test:10'},'y6':{'type':'uri','value':'urn:test:1'},'c6':{'type':'uri','value':'urn:test:10'},'x':{'type':'uri','value':'urn:test:43'},'a':{'type':'uri','value':'urn:test:71'},'a2':{'type':'uri','value':'urn:test:71'},'n':{'type':'literal','value':'Lathe'}}]}}"
   [: FENCE-LOOKUP-STORE ;] HOLDS-ON ;

\ Sources by a unique subject: of node 1, urn:t's its kind and urn:na's its
\ label; of the fact table, p predicate's p by pid and o node's label by o.
: FENCE-ROOM-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(jsonb_set(s,'{keys,nodes}','\"bigint[]\"'),'{sources}','[{\"from\":\"(SELECT * FROM sparql_test.node WHERE id = 1)\",\"graph\":null,\"s\":{\"col\":\"id\",\"shape\":\"id\",\"indexed\":true,\"unique\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:t\"}},\"o\":{\"col\":\"kind\",\"shape\":\"id\",\"indexed\":true}},{\"from\":\"(SELECT * FROM sparql_test.node WHERE id = 1)\",\"graph\":null,\"s\":{\"col\":\"id\",\"shape\":\"id\",\"indexed\":true,\"unique\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:na\"}},\"o\":{\"col\":\"label\",\"shape\":\"string\",\"indexed\":true}},{\"from\":\"sparql_test.fact\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id\",\"indexed\":true,\"unique\":true},\"p\":{\"col\":\"p\",\"shape\":\"id\",\"indexed\":true,\"key\":{\"col\":\"pid\",\"set\":\"predicates\",\"lookup\":{\"from\":\"sparql_test.predicate\",\"on\":\"pid\"}}},\"o\":{\"col\":\"label\",\"shape\":\"string\",\"indexed\":true,\"key\":{\"col\":\"o\",\"set\":\"nodes\",\"lookup\":{\"from\":\"sparql_test.node\",\"on\":\"id\"}}}}]')::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ Six subjects and ?x's row and two joins make nine, so a fence; past the
\ OPTIONAL r has room to join ?x's t:70 label, which facts 40 and 42 have.
: FENCE-ROOM ( -- )
   s" SELECT ?x ?p ?l ?n ?l2 WHERE { ?y0 <urn:t> ?c0 . ?y1 <urn:t> ?c1 . ?y2 <urn:t> ?c2 . ?y3 <urn:t> ?c3 . ?y4 <urn:t> ?c4 . ?y5 <urn:t> ?c5 . ?x ?p ?l FILTER(?p NOT IN (<urn:t>, <urn:na>)) OPTIONAL { ?y0 <urn:na> ?n } ?x <urn:test:70> ?l2 }"
   s" LEFT JOIN sparql_test.node AS t9o ON t9o.id = t10.c2"
   s" {'head':{'vars':['x','p','l','n','l2']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:40'},'p':{'type':'uri','value':'urn:test:70'},'l':{'type':'literal','value':'B'},'n':{'type':'literal','value':'Lathe'},'l2':{'type':'literal','value':'B'}},{'x':{'type':'uri','value':'urn:test:42'},'p':{'type':'uri','value':'urn:test:70'},'l':{'type':'literal','value':'é'},'n':{'type':'literal','value':'Lathe'},'l2':{'type':'literal','value':'é'}}]}}"
   [: FENCE-ROOM-STORE ;] HOLDS-ON ;

\ A constant IRI at a keyed slot or a constant subject reads the fact
\ source's F where c is true, the subject under an EXISTS on `from`, a
\ constant subject by it and c in a fence; else `from`.
: SCOPE-READS ( -- )
   s" SELECT ?s ?o WHERE { ?s t:70 ?o }"
   s" FROM t1 AS u WHERE u.ok AND u.pid = ANY("
   s" EXISTS"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'o':{'type':'uri','value':'urn:test:41'}},{'s':{'type':'uri','value':'urn:test:42'},'o':{'type':'uri','value':'urn:test:43'}}]}}"
   SCOPED
   s" SELECT ?p ?o WHERE { t:40 ?p ?o }"
   s" FROM LATERAL (SELECT * FROM t1 AS u WHERE u.ok AND u.s = sparql_test.id($1) OFFSET 0) AS u WHERE EXISTS (SELECT FROM (SELECT * FROM t1 AS u WHERE u.ok AND u.s = sparql_test.id($1) OFFSET 0) AS x WHERE x.scope)"
   s" FROM t1 AS u WHERE u.ok AND u.scope"
   s" {'head':{'vars':['p','o']},'results':{'bindings':[{'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'b'}},{'p':{'type':'uri','value':'http://www.w3.org/1999/02/22-rdf-syntax-ns#type'},'o':{'type':'uri','value':'urn:test:12'}},{'p':{'type':'uri','value':'urn:test:70'},'o':{'type':'uri','value':'urn:test:41'}},{'p':{'type':'uri','value':'urn:test:80'},'o':{'type':'uri','value':'urn:test:1'}}]}}"
   SCOPED
   s" SELECT ?p ?o WHERE { t:99 ?p ?o }"
   s" FROM LATERAL (SELECT * FROM t1 AS u WHERE u.ok AND u.s = sparql_test.id($1) OFFSET 0) AS u WHERE EXISTS (SELECT FROM (SELECT * FROM t1 AS u WHERE u.ok AND u.s = sparql_test.id($1) OFFSET 0) AS x WHERE x.scope)"
   s" FROM t1 AS u WHERE u.ok AND u.scope"
   s" {'head':{'vars':['p','o']},'results':{'bindings':[]}}"
   SCOPED
   s" SELECT ?s ?p WHERE { ?s ?p t:41 }"
   s" FROM t1 AS u WHERE u.ok AND " s" u.scope"
   s" {'head':{'vars':['s','p']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'p':{'type':'uri','value':'urn:test:70'}}]}}"
   SCOPED-EACH ;

\ Sources of one `rows` F whose c differ, a constant subject keying them,
\ read F apart, each by the subject and its own c, and once more in the
\ EXISTS of the subject that only one of them tests.
: SCOPE-TWO-C ( -- )
   s" SELECT ?p ?o WHERE { t:99 ?p ?o }" s" FROM t1 AS u" 3
   s" {'head':{'vars':['p','o']},'results':{'bindings':[{'p':{'type':'uri','value':'urn:test:90'},'o':{'type':'uri','value':'urn:test:40'}}]}}"
   SCOPE-TWO
   s" SELECT ?s ?p ?o WHERE { ?s ?p ?o FILTER (?s = t:99) }" s" FROM t1 AS u" 2
   s" {'head':{'vars':['s','p','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:99'},'p':{'type':'uri','value':'urn:test:90'},'o':{'type':'uri','value':'urn:test:40'}}]}}"
   SCOPE-TWO ;

\ Reads of F by key, one per source, each in a fence with its own c, answer
\ of each source the rows its c admits, and none of a row neither admits.
: TWO-WHERES-C ( -- )
   s" SELECT ?s ?p ?o WHERE { ?s ?p ?o FILTER(?s IN (t:97, t:98, t:99)) }"
   s" FROM t1 AS u" 2
   s" {'head':{'vars':['s','p','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:97'},'p':{'type':'uri','value':'urn:test:91'},'o':{'type':'uri','value':'urn:test:40'}},{'s':{'type':'uri','value':'urn:test:98'},'p':{'type':'uri','value':'urn:test:90'},'o':{'type':'uri','value':'urn:test:40'}}]}}"
   TWO-WHERES ;

: ROWS-ARM-IN ( ^ARENA:arena -- )
   {: a:^ :}
   s" SELECT ?s ?l ?p ?o WHERE { ?s rdfs:label ?l OPTIONAL { ?s ?p ?o } }"
   {: q:str :}
   a ROWS-STORE {: store:^ :}
   q store a ANSWER-ON {: sql:^ doc:^ :}
   q s" 1048576" a ANSWER nip {: want:^ :}
   doc $ want $ a false SAME? TTRUE
   sql $ s" CROSS JOIN LATERAL (VALUES " 0 OFFSET {: v:n :}
   sql $ s"  WHERE " v OFFSET {: e:n :}
   sql $ s"  UNION ALL " e OFFSET {: u:n :}
   u sql $ STR:LEN < TTRUE
   sql $ v e v - STR:SLICE s" u.ok" STR:COUNT-SUB 0 T=
   sql $ e u e - STR:SLICE s" u.ok" STR:COUNT-SUB 1 T=
   s" COSTS OFF" q store a PLAN-ON {: plan:^ :}
   plan $ s\" \"One-Time Filter\": \"false\"" STR:COUNT-SUB 7 T= ;

\ On ROWS-STORE a group arm's VALUES rows leave out the c their sources
\ share, its WHERE tests it once, so each F's part c excludes is pruned.
: ROWS-ARM ( -- ) [: ROWS-ARM-IN ;] ARENA:WITH ;

: ARM-NO-OK-IN ( ^ARENA:arena -- )
   {: a:^ :}
   s" SELECT ?s ?p ?o WHERE { ?s rdfs:label 'Bolt' OPTIONAL { ?s ?p ?o } }"
   a EDGE-PAIR-STORE a ANSWER-ON {: sql:^ doc:^ :}
   doc $ s" {'head':{'vars':['s','p','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:4'},'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'Bolt'}},{'s':{'type':'uri','value':'urn:test:4'},'p':{'type':'uri','value':'urn:test:90'},'o':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:4'},'p':{'type':'uri','value':'urn:test:91'},'o':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:4'},'p':{'type':'uri','value':'urn:test:90'},'o':{'type':'uri','value':'urn:test:4'}},{'s':{'type':'uri','value':'urn:test:4'},'p':{'type':'uri','value':'urn:test:91'},'o':{'type':'uri','value':'urn:test:4'}}]}}" a UNQUOTE $ a false SAME? TTRUE
   sql $ s" CROSS JOIN LATERAL (VALUES " STR:COUNT-SUB 1 T=
   sql $ s" (ok" STR:COUNT-SUB 0 T=
   s" SELECT ?s ?p ?o WHERE { ?s rdfs:label ?l . VALUES ?p { t:90 t:91 } ?s ?p ?o }"
   a EDGE-PAIR-STORE a ANSWER-ON {: sql2:^ doc2:^ :}
   doc2 $ s" {'head':{'vars':['s','p','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'p':{'type':'uri','value':'urn:test:90'},'o':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:1'},'p':{'type':'uri','value':'urn:test:91'},'o':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:3'},'p':{'type':'uri','value':'urn:test:90'},'o':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:3'},'p':{'type':'uri','value':'urn:test:91'},'o':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:4'},'p':{'type':'uri','value':'urn:test:90'},'o':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:4'},'p':{'type':'uri','value':'urn:test:91'},'o':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:4'},'p':{'type':'uri','value':'urn:test:90'},'o':{'type':'uri','value':'urn:test:4'}},{'s':{'type':'uri','value':'urn:test:4'},'p':{'type':'uri','value':'urn:test:91'},'o':{'type':'uri','value':'urn:test:4'}}]}}" a UNQUOTE $ a false SAME? TTRUE
   sql2 $ s" (ok" STR:COUNT-SUB 1 T= ;

\ On EDGE-PAIR-STORE the edge sources' group arm's VALUES rows carry no ok,
\ each testing only the arm's WHERE, unless ?p is bound first: each tests its p.
: ARM-NO-OK ( -- ) [: ARM-NO-OK-IN ;] ARENA:WITH ;

\ A walk's arms and its node test's EXISTS read the fact source's F bare,
\ its tests in their own WHERE: t:99 is a node only through the row outside
\ the scope.
: SCOPE-ARMS ( -- )
   s" SELECT ?o WHERE { BIND(t:99 AS ?s) ?s t:72* ?o }"
   s" EXISTS (SELECT 1 FROM t3 AS u WHERE u.ok AND u.scope AND "
   s" (SELECT * FROM t3 AS u"
   s" {'head':{'vars':['o']},'results':{'bindings':[]}}"
   SCOPED
   s" SELECT ?o WHERE { BIND(t:43 AS ?s) ?s t:71* ?o }"
   s" FROM t3 AS u WHERE u.ok AND u.pid = "
   s" (SELECT * FROM t3 AS u"
   s" {'head':{'vars':['o']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:43'}},{'o':{'type':'uri','value':'urn:test:40'}}]}}"
   SCOPED ;

\ A read of a subject a keyed read of a source with `scope` binds reads F
\ where c is true; a read of its object tests the scope unless its column is
\ one `follows` lists.
: SCOPE-JOINS ( -- )
   s" SELECT ?f ?l WHERE { ?f rdfs:label ?l ; t:70 ?o }"
   s" FROM t2 AS u WHERE u.ok) AS "
   s" FROM t2 AS u WHERE u.ok AND u.scope)"
   s" {'head':{'vars':['f','l']},'results':{'bindings':[{'f':{'type':'uri','value':'urn:test:40'},'l':{'type':'literal','value':'b'}},{'f':{'type':'uri','value':'urn:test:42'},'l':{'type':'literal','value':'a'}}]}}"
   SCOPE-JOINED
   s" SELECT ?x ?l WHERE { ?x t:70 ?f . ?f rdfs:label ?l }"
   s" FROM t4 AS u WHERE u.ok AND u.scope)"
   s" FROM t4 AS u WHERE u.ok) AS "
   s" {'head':{'vars':['x','l']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:40'},'l':{'type':'literal','value':'B'}},{'x':{'type':'uri','value':'urn:test:42'},'l':{'type':'literal','value':'é'}}]}}"
   SCOPE-JOINED
   s" SELECT ?x ?p ?o WHERE { ?x t:70 ?f . ?f ?p ?o }"
   s" (u.ok AND u.scope AND u.id IS NOT NULL"
   s" (u.ok AND u.id IS NOT NULL"
   s" {'head':{'vars':['x','p','o']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:40'},'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'B'}},{'x':{'type':'uri','value':'urn:test:42'},'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'é'}},{'x':{'type':'uri','value':'urn:test:42'},'p':{'type':'uri','value':'urn:test:71'},'o':{'type':'uri','value':'urn:test:40'}}]}}"
   SCOPE-JOIN-ON
   s" SELECT ?f ?p ?o WHERE { ?f rdfs:label ?l . ?f ?p ?o }"
   s" (u.ok AND u.id IS NOT NULL"
   s" (u.ok AND u.scope AND u.id IS NOT NULL"
   s" {'head':{'vars':['f','p','o']},'results':{'bindings':[{'f':{'type':'uri','value':'urn:test:1'},'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'Lathe'}},{'f':{'type':'uri','value':'urn:test:2'},'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'Mill'}},{'f':{'type':'uri','value':'urn:test:3'},'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'Spindle'}},{'f':{'type':'uri','value':'urn:test:4'},'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'Bolt'}},{'f':{'type':'uri','value':'urn:test:10'},'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'Machine'}},{'f':{'type':'uri','value':'urn:test:11'},'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'Part'}},{'f':{'type':'uri','value':'urn:test:20'},'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'part of'}},{'f':{'type':'uri','value':'urn:test:30'},'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'weight'}},{'f':{'type':'uri','value':'urn:test:40'},'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'b'}},{'f':{'type':'uri','value':'urn:test:41'},'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'B'}},{'f':{'type':'uri','value':'urn:test:42'},'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'a'}},{'f':{'type':'uri','value':'urn:test:43'},'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'é'}},{'f':{'type':'uri','value':'urn:test:40'},'p':{'type':'uri','value':'urn:test:70'},'o':{'type':'uri','value':'urn:test:41'}},{'f':{'type':'uri','value':'urn:test:42'},'p':{'type':'uri','value':'urn:test:70'},'o':{'type':'uri','value':'urn:test:43'}},{'f':{'type':'uri','value':'urn:test:43'},'p':{'type':'uri','value':'urn:test:71'},'o':{'type':'uri','value':'urn:test:40'}}]}}"
   SCOPE-JOIN-ON
   s" SELECT ?x ?p ?l WHERE { ?f rdfs:label ?l . ?x ?p ?f }"
   s" FROM t4 AS u WHERE u.ok)"
   s" FROM t4 AS u WHERE u.ok AND u.scope)"
   s" {'head':{'vars':['x','p','l']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:40'},'p':{'type':'uri','value':'urn:test:70'},'l':{'type':'literal','value':'B'}},{'x':{'type':'uri','value':'urn:test:42'},'p':{'type':'uri','value':'urn:test:70'},'l':{'type':'literal','value':'é'}},{'x':{'type':'uri','value':'urn:test:43'},'p':{'type':'uri','value':'urn:test:71'},'l':{'type':'literal','value':'b'}}]}}"
   FOLLOWS-JOINED
   s" SELECT ?x ?p ?l WHERE { ?f rdfs:label ?l . ?x ?p ?f }"
   s" FROM t4 AS u WHERE u.ok AND u.scope)"
   s" FROM t4 AS u WHERE u.ok)"
   s" {'head':{'vars':['x','p','l']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:40'},'p':{'type':'uri','value':'urn:test:70'},'l':{'type':'literal','value':'B'}},{'x':{'type':'uri','value':'urn:test:42'},'p':{'type':'uri','value':'urn:test:70'},'l':{'type':'literal','value':'é'}},{'x':{'type':'uri','value':'urn:test:43'},'p':{'type':'uri','value':'urn:test:71'},'l':{'type':'literal','value':'b'}}]}}"
   OBJECT-JOINED ;

\ A subject a constant subject slot binds proves no scope: the mark row of
\ t:3 outside it stays unseen.
: SCOPE-TERMS ( -- )
   s" SELECT ?o WHERE { GRAPH t:7 { ?s t:24 ?l . ?s t:23 ?o } }"
   s" FROM t4 AS u WHERE u.ok AND u.scope)" 1
   s" {'head':{'vars':['o']},'results':{'bindings':[]}}"
   SCOPE-TERM ;

\ A union of `rows` sources answers as their `from` does, false rows unseen,
\ with a variable predicate, in an OPTIONAL, an EXISTS and a MINUS.
: ROWS-READS ( -- )
   s" SELECT ?p ?o WHERE { t:2 ?p ?o }"
   s" {'head':{'vars':['p','o']},'results':{'bindings':[{'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'Mill'}},{'p':{'type':'uri','value':'http://www.w3.org/1999/02/22-rdf-syntax-ns#type'},'o':{'type':'uri','value':'urn:test:10'}},{'p':{'type':'uri','value':'urn:test:30'},'o':{'type':'literal','value':'950.5','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}}]}}"
   ROWS-ALIKE
   s" SELECT ?s ?p ?o WHERE { ?s rdfs:label 'Mill' OPTIONAL { ?s ?p ?o . ?o rdfs:label ?m } }"
   s" {'head':{'vars':['s','p','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:2'},'p':{'type':'uri','value':'http://www.w3.org/1999/02/22-rdf-syntax-ns#type'},'o':{'type':'uri','value':'urn:test:10'}}]}}"
   ROWS-ALIKE
   s" SELECT ?s WHERE { ?s a ?k FILTER EXISTS { ?s ?p t:1 } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:5'}},{'s':{'type':'uri','value':'urn:test:40'}}]}}"
   ROWS-ALIKE
   s" SELECT ?s WHERE { ?s a t:10 MINUS { ?s ?p t:1 } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:2'}}]}}"
   ROWS-ALIKE ;

\ A call's strings are parameters each read of it shares, typed by the call,
\ and PostgreSQL takes them where the statement ends without the call.
: CALL-STRINGS ( -- )
   s" SELECT ?a ?c WHERE { ?a t:70 ?b . ?c t:71 ?a }"
   s" sparql_test.fact_rows(kinds => $1, mark => $2::text)" 2
   s" {'head':{'vars':['a','c']},'results':{'bindings':[{'a':{'type':'uri','value':'urn:test:40'},'c':{'type':'uri','value':'urn:test:43'}}]}}"
   s" sparql_test.fact_rows(kinds => '{}', mark => '{}'::text)" CALL-TIMES
   s" SELECT ?a ?b ?c WHERE { ?a a t:99 ; t:70 ?b . OPTIONAL { ?a t:71 ?c } }"
   s" WHERE false" 1
   s" {'head':{'vars':['a','b','c']},'results':{'bindings':[]}}"
   s" sparql_test.fact_rows(kinds => '{}', mark => '{}'::text)" CALL-TIMES ;

\ A call holding a dollar-quoted argument is no call: the statement writes it
\ as it is.
: DOLLAR-CALLS ( -- )
   s" SELECT ?a ?b WHERE { ?a t:70 ?b }"
   s" sparql_test.fact_rows('{}', $$a,'b',c$$)" 1
   s" {'head':{'vars':['a','b']},'results':{'bindings':[]}}"
   s" sparql_test.fact_rows('{}', $$a,'b',c$$)" CALL-TIMES
   s" SELECT ?a ?b WHERE { ?a t:70 ?b }"
   s" sparql_test.fact_rows(mark => $t$a,'{}',b$t$, kinds => '{}'::bigint[])" 1
   s" {'head':{'vars':['a','b']},'results':{'bindings':[]}}"
   s" sparql_test.fact_rows(mark => $t$a,'{}',b$t$, kinds => '{}'::bigint[])" CALL-TIMES ;

\ A rows union's keyed branch matches a keyed IN list by its key.
: ROWS-KEYED ( -- )
   s" SELECT ?s ?o WHERE { ?s ?p ?o FILTER (?p IN (t:70, t:71)) }"
   s"  = ANY(" 1
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'o':{'type':'uri','value':'urn:test:41'}},{'s':{'type':'uri','value':'urn:test:42'},'o':{'type':'uri','value':'urn:test:43'}},{'s':{'type':'uri','value':'urn:test:43'},'o':{'type':'uri','value':'urn:test:40'}}]}}"
   ROWS-TIMES ;

\ Two rows unions on one subject answer as on the store, false rows unseen,
\ one union where their sources share the Fs, two where they share none.
: ROW-JOINS ( -- )
   s" SELECT ?s ?l ?k WHERE { ?s rdfs:label ?l . ?s a ?k }" {: q:str :}
   s" {'head':{'vars':['s','l','k']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'l':{'type':'literal','value':'Lathe'},'k':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:2'},'l':{'type':'literal','value':'Mill'},'k':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:3'},'l':{'type':'literal','value':'Spindle'},'k':{'type':'uri','value':'urn:test:11'}},{'s':{'type':'uri','value':'urn:test:4'},'l':{'type':'literal','value':'Bolt'},'k':{'type':'uri','value':'urn:test:11'}},{'s':{'type':'uri','value':'urn:test:40'},'l':{'type':'literal','value':'b'},'k':{'type':'uri','value':'urn:test:12'}},{'s':{'type':'uri','value':'urn:test:41'},'l':{'type':'literal','value':'B'},'k':{'type':'uri','value':'urn:test:12'}},{'s':{'type':'uri','value':'urn:test:42'},'l':{'type':'literal','value':'a'},'k':{'type':'uri','value':'urn:test:12'}},{'s':{'type':'uri','value':'urn:test:43'},'l':{'type':'literal','value':'é'},'k':{'type':'uri','value':'urn:test:12'}}]}}"
   {: w:str :}
   q w s" " 1 ROW-JOIN  q w s"  AS n" 2 ROW-JOIN ;

\ The store's label and type sources of node, each `rows` of one F where ok,
\ of scope d1 or d2: the nodes and a row of subject 6 whose `ok` is false.
: SCOPED-NODE-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(s,'{sources}',(select jsonb_agg((e-'from')||jsonb_build_object('rows',jsonb_build_object('from','(SELECT *, true AS ok, true AS d1, true AS d2 FROM sparql_test.node UNION ALL VALUES (6,''Ghost'',1,false,true,true))','where','ok','scope','d'||i)) order by i) from jsonb_path_query(s,'$.sources[0 to 1]') with ordinality x(e,i)))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

: SCOPED-COUNT-IN ( ^ARENA:arena -- )
   {: a:^ :}
   s" SELECT (COUNT(*) AS ?n) WHERE { ?s ?p ?o }" a SCOPED-NODE-STORE
   a ANSWER-ON {: sql:^ doc:^ :}
   sql $ s" u.ok" STR:COUNT-SUB 1 T=
   doc $ s" {'head':{'vars':['n']},'results':{'bindings':[{'n':{'type':'literal','value':'21','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   a UNQUOTE $ a false SAME? TTRUE ;

\ A count over SCOPED-NODE-STORE scans its F once and tests `ok` once, in
\ the WHERE: the 12 labels and 9 kinds of the nodes, the false row unseen.
: SCOPED-COUNT ( -- ) [: SCOPED-COUNT-IN ;] ARENA:WITH ;

\ Two triples of one constant subject, each its own FROM item of the mark
\ source, share one EXISTS, which drops the row outside the scope.
: ONE-EXISTS ( -- )
   s" SELECT ?a ?b WHERE { GRAPH t:7 { t:1 t:23 ?a . t:1 t:23 ?b } }"
   s" EXISTS (SELECT FROM" 1
   s" {'head':{'vars':['a','b']},'results':{'bindings':[{'a':{'type':'uri','value':'urn:test:7'},'b':{'type':'uri','value':'urn:test:7'}}]}}"
   SCOPE-MARK
   s" SELECT ?a ?b WHERE { GRAPH t:7 { t:3 t:23 ?a . t:3 t:23 ?b } }"
   s" EXISTS (SELECT FROM" 1
   s" {'head':{'vars':['a','b']},'results':{'bindings':[]}}"
   SCOPE-MARK ;

\ A slot over typed columns reads its table once; a constant or a join
\ reads only the columns that can hold it, any one of several.
: TYPED-COLUMNS ( -- )
   s" SELECT ?s ?o WHERE { ?s t:80 ?o }"
   s" sparql_test.typed"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'o':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:41'},'o':{'type':'literal','value':'a'}},{'s':{'type':'uri','value':'urn:test:42'},'o':{'type':'literal','value':'0.25','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}},{'s':{'type':'uri','value':'urn:test:43'},'o':{'type':'uri','value':'urn:test:10'}}]}}"
   ONCE
   s" SELECT ?s WHERE { ?s t:80 'a' }"
   s" o_text = $1::text" s"  OR "
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:41'}}]}}"
   ALONE
   s" SELECT ?x ?o WHERE { ?s t:80 ?o . ?x t:20 ?o }"
   s" o_kind" s" o_text"
   s" {'head':{'vars':['x','o']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:3'},'o':{'type':'uri','value':'urn:test:1'}},{'x':{'type':'uri','value':'urn:test:5'},'o':{'type':'uri','value':'urn:test:1'}}]}}"
   NEITHER
   s" SELECT ?s WHERE { ?s t:80 t:10 }"
   s" u.o_id = sparql_test.id($2)) OR (u.o_kind =" s" o_text"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:43'}}]}}"
   ALONE
   s" SELECT ?o ?l WHERE { ?s t:80 ?o . ?o rdfs:label ?l }"
   s" COALESCE(u.o_id,u.o_kind)" s" o_text"
   s" {'head':{'vars':['o','l']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:1'},'l':{'type':'literal','value':'Lathe'}},{'o':{'type':'uri','value':'urn:test:10'},'l':{'type':'literal','value':'Machine'}}]}}"
   ALONE ;

\ A union the solutions so far bind a variable of always joins them from
\ one CTE, an arm per FROM item and meet.
: DRIVEN ( -- )
   s" SELECT ?p ?o WHERE { ?s rdfs:label 'Lathe' . ?s ?p ?o }"
   6 LATHE HOISTED
   \ The second union's node branches are one arm on node's id, each
   \ row's ok opening with its test of the first's ?p.
   s" SELECT ?o ?w WHERE { ?s rdfs:label 'Lathe' . ?s ?p ?o . ?s ?p ?w }"
   s"  (E'" 2
   s" {'head':{'vars':['o','w']},'results':{'bindings':[{'o':{'type':'literal','value':'Lathe'},'w':{'type':'literal','value':'Lathe'}},{'o':{'type':'uri','value':'urn:test:10'},'w':{'type':'uri','value':'urn:test:10'}},{'o':{'type':'uri','value':'urn:test:2'},'w':{'type':'uri','value':'urn:test:2'}},{'o':{'type':'literal','value':'1200','datatype':'http://www.w3.org/2001/XMLSchema#integer'},'w':{'type':'literal','value':'1200','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'o':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'},'w':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   TIMES
   \ t:90's branch meets ?s on node's kind, node's others on its id.
   s" SELECT ?p ?o WHERE { ?s rdfs:label 'Machine' . ?s ?p ?o }"
   s" sparql_test.node AS u" 2
   s" {'head':{'vars':['p','o']},'results':{'bindings':[{'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'Machine'}},{'p':{'type':'uri','value':'urn:test:90'},'o':{'type':'uri','value':'urn:test:1'}},{'p':{'type':'uri','value':'urn:test:90'},'o':{'type':'uri','value':'urn:test:2'}}]}}"
   ON-MEMBERS
   s" SELECT ?p ?o WHERE { ?s ?p ?o . ?s rdfs:label 'Lathe' }"
   s" SELECT ?p ?o WHERE { ?s rdfs:label 'Lathe' . ?s ?p ?o }"
   LATHE ALIKE
   s" SELECT ?p ?o WHERE { ?s rdfs:label 'Lathe' { ?s ?p ?o } }"
   s" SELECT ?p ?o WHERE { ?s rdfs:label 'Lathe' . ?s ?p ?o }"
   LATHE ALIKE
   s" SELECT ?p ?o WHERE { VALUES ?p { rdfs:label <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> t:21 t:30 t:31 } t:1 ?p ?o }"
   s" .*, " LATHE WITHOUT
   s" SELECT ?p ?o WHERE { VALUES ?s { t:1 } ?s ?p ?o }"
   s" = sparql_test.id(t3.v0)" s" FROM t2 AS t3 CROSS JOIN " LATHE BOTH
   s" SELECT ?s ?o WHERE { VALUES ?p { t:21 } ?s ?p ?o }"
   s" edge AS u WHERE u.p = sparql_test.id(t3.v0)"
   s" value AS u WHERE u.p = sparql_test.id(t4.v0)"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:2'}}]}}"
   BOTH
   s" SELECT ?p WHERE { ?s rdfs:label 'Lathe' . ?o rdfs:label 'Mill' . ?s ?p ?o }"
   s"  AS NOT MATERIALIZED (" 1
   s" {'head':{'vars':['p']},'results':{'bindings':[{'p':{'type':'uri','value':'urn:test:21'}}]}}"
   TIMES
   s" SELECT ?p ?o WHERE { ?x rdfs:label 'Spindle' . ?x t:20 ?s . ?s ?p ?o . ?y rdfs:label 'Mill' }"
   s" .label = $1::text" 1 LATHE TIMES
   s" SELECT ?p ?o WHERE { ?x rdfs:label 'Spindle' . ?x t:20 ?s . ?s ?p ?o . ?y rdfs:label 'Mill' }"
   s" .label = $3::text" LATHE UNHOISTED
   s" SELECT (COUNT(*) AS ?n) WHERE { ?s rdfs:label 'Lathe' ; a t:10 ; t:31 2 . ?x rdfs:label 'Mill' . ?s ?p ?o . ?s ?q ?r . ?x ?t ?u . ?x ?v ?w }"
   s"  AS MATERIALIZED (" 4
   s" {'head':{'vars':['n']},'results':{'bindings':[{'n':{'type':'literal','value':'225','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   TIMES
   s" SELECT (COUNT(*) AS ?n) WHERE { ?x rdfs:label 'Spindle' . ?x t:20 ?s . ?s ?p ?o . ?x ?q ?r }"
   s" .label = $1::text" 1
   s" {'head':{'vars':['n']},'results':{'bindings':[{'n':{'type':'literal','value':'20','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   TIMES
   s" SELECT ?x WHERE { ?x rdfs:label 'Spindle' FILTER EXISTS { ?x t:20 ?s . ?s ?p ?o } }"
   s"  AS MATERIALIZED ("
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:3'}}]}}"
   WITHOUT
   \ The arm of node's branches writes VALUES rows of their ok alone:
   \ nothing after the union reads ?p or ?o.
   s" SELECT (COUNT(*) AS ?n) WHERE { ?m rdfs:label ?l . ?m ?p ?o }"
   s" (ok, "
   s" {'head':{'vars':['n']},'results':{'bindings':[{'n':{'type':'literal','value':'36','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   WITHOUT
   \ The CTE's rows carry the FILTER on the ?l they bind.
   s" SELECT ?p ?o WHERE { ?s rdfs:label ?l . ?s ?p ?o FILTER(?l IN ('Spindle', 'Bolt')) }"
   s" WITH " s" t1.label IN (sparql_test.string(" s" ) SELECT "
   s" {'head':{'vars':['p','o']},'results':{'bindings':[{'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'Spindle'}},{'p':{'type':'uri','value':'http://www.w3.org/1999/02/22-rdf-syntax-ns#type'},'o':{'type':'uri','value':'urn:test:11'}},{'p':{'type':'uri','value':'urn:test:20'},'o':{'type':'uri','value':'urn:test:1'}},{'p':{'type':'uri','value':'urn:test:30'},'o':{'type':'literal','value':'12','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'Bolt'}},{'p':{'type':'uri','value':'http://www.w3.org/1999/02/22-rdf-syntax-ns#type'},'o':{'type':'uri','value':'urn:test:11'}},{'p':{'type':'uri','value':'urn:test:20'},'o':{'type':'uri','value':'urn:test:2'}},{'p':{'type':'uri','value':'urn:test:22'},'o':{'type':'uri','value':'urn:test:4'}},{'p':{'type':'uri','value':'urn:test:30'},'o':{'type':'literal','value':'0.25','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}}]}}"
   BETWEEN
   \ The CTE's rows carry no FILTER that calls RAND.
   s" SELECT ?p ?o WHERE { ?s rdfs:label ?l . ?s ?p ?o FILTER(?l IN ('Spindle', 'Bolt')) FILTER(RAND() < 2) }"
   s" sparql.rand("
   s" {'head':{'vars':['p','o']},'results':{'bindings':[{'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'Spindle'}},{'p':{'type':'uri','value':'http://www.w3.org/1999/02/22-rdf-syntax-ns#type'},'o':{'type':'uri','value':'urn:test:11'}},{'p':{'type':'uri','value':'urn:test:20'},'o':{'type':'uri','value':'urn:test:1'}},{'p':{'type':'uri','value':'urn:test:30'},'o':{'type':'literal','value':'12','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'Bolt'}},{'p':{'type':'uri','value':'http://www.w3.org/1999/02/22-rdf-syntax-ns#type'},'o':{'type':'uri','value':'urn:test:11'}},{'p':{'type':'uri','value':'urn:test:20'},'o':{'type':'uri','value':'urn:test:2'}},{'p':{'type':'uri','value':'urn:test:22'},'o':{'type':'uri','value':'urn:test:4'}},{'p':{'type':'uri','value':'urn:test:30'},'o':{'type':'literal','value':'0.25','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}}]}}"
   UNHOISTED
   \ On the node sources the union's rows are one triple's scan, inlined
   \ though an OPTIONAL follows.
   s" SELECT (COUNT(*) AS ?n) WHERE { ?m rdfs:label ?l . ?m ?p ?o OPTIONAL { ?m rdfs:label ?t } }"
   s"  AS NOT MATERIALIZED (" 1
   s" {'head':{'vars':['n']},'results':{'bindings':[{'n':{'type':'literal','value':'20','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   ON-NODES ;

: JOINS ( -- )
   s" SELECT ?l WHERE { ?s rdfs:label ?l . ?s a t:10 }"
   s" {'head':{'vars':['l']},'results':{'bindings':[{'l':{'type':'literal','value':'Lathe'}},{'l':{'type':'literal','value':'Mill'}}]}}"
   EXPECT
   s" SELECT ?l WHERE { ?s rdfs:label ?l . ?l a ?k }"
   s" label" DEAD
   s" SELECT ?l WHERE { ?l a 'Machine' }"
   s" {'head':{'vars':['l']},'results':{'bindings':[]}}"
   EXPECT
   s" SELECT ?s WHERE { ?s ?p ?s }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:4'}}]}}"
   EXPECT
   \ A chain joins from its given end, whatever the written order.
   s" SELECT ?c WHERE { ?b t:25 ?c . ?a t:25 ?b . t:50 t:25 ?a }"
   s"  WHERE t1.s = sparql_test.id($1) AND t1.p = sparql_test.id($2) AND t2.p = sparql_test.id($2) AND t1.o = t2.s AND "
   s" {'head':{'vars':['c']},'results':{'bindings':[{'c':{'type':'uri','value':'urn:test:50'}}]}}"
   HOLDS
   s" SELECT ?l ?w WHERE { ?s rdfs:label ?l { ?s t:30 ?w FILTER(?w < 100) } }"
   s" {'head':{'vars':['l','w']},'results':{'bindings':[{'l':{'type':'literal','value':'Spindle'},'w':{'type':'literal','value':'12','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'l':{'type':'literal','value':'Bolt'},'w':{'type':'literal','value':'0.25','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}}]}}"
   EXPECT ;

\ A column that may hold NULL is tested IS NOT NULL once, unless a join's
\ `=` reads it, a union branch's, an arm's meet and a twice-read label too.
: NULL-TESTS ( -- )
   s" SELECT ?x ?m ?y WHERE { ?x t:20 ?m . GRAPH t:7 { ?m t:23 ?y } }"
   s" t1.o = t2.s" s" t1.o IS NOT NULL"
   s" {'head':{'vars':['x','m','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:3'},'m':{'type':'uri','value':'urn:test:1'},'y':{'type':'uri','value':'urn:test:7'}},{'x':{'type':'uri','value':'urn:test:5'},'m':{'type':'uri','value':'urn:test:1'},'y':{'type':'uri','value':'urn:test:7'}},{'x':{'type':'uri','value':'urn:test:4'},'m':{'type':'uri','value':'urn:test:2'},'y':{'type':'uri','value':'urn:test:8'}}]}}"
   ALONE
   s" SELECT ?x ?m WHERE { { ?x t:20 ?m } UNION { GRAPH t:7 { ?x t:23 ?m } } }"
   s" u.o IS NOT NULL" s" t1.s IS NOT NULL"
   s" {'head':{'vars':['x','m']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:3'},'m':{'type':'uri','value':'urn:test:1'}},{'x':{'type':'uri','value':'urn:test:4'},'m':{'type':'uri','value':'urn:test:2'}},{'x':{'type':'uri','value':'urn:test:5'},'m':{'type':'uri','value':'urn:test:1'}},{'x':{'type':'uri','value':'urn:test:1'},'m':{'type':'uri','value':'urn:test:7'}},{'x':{'type':'uri','value':'urn:test:2'},'m':{'type':'uri','value':'urn:test:8'}}]}}"
   BOTH
   s" SELECT ?s ?l WHERE { ?s rdfs:label ?l . ?s rdfs:label ?l . ?s a t:10 }"
   s" .label IS NOT NULL" 1
   s" {'head':{'vars':['s','l']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'l':{'type':'literal','value':'Lathe'}},{'s':{'type':'uri','value':'urn:test:2'},'l':{'type':'literal','value':'Mill'}}]}}"
   ON-NODES
   s" SELECT ?p ?o WHERE { ?s rdfs:label 'Lathe' . ?s ?p ?o }"
   s" t5.v0 = u.s" s" u.s IS NOT NULL" LATHE ALONE ;

\ The store with its rdfs:label source reading sparql_test.label, whose
\ `present` is labelled where with.
: LABELLED-STORE ( bool ^ARENA:arena -- ^texts )
   {: with:bool a:^ :}
   with if
      s\" select jsonb_set(jsonb_set(s,'{sources,0,from}','\"sparql_test.label\"'),'{sources,0,o,present}','\"labelled\"')::text from sparql_test.store($1::bigint) s"
   else
      s\" select jsonb_set(s,'{sources,0,from}','\"sparql_test.label\"')::text from sparql_test.store($1::bigint) s"
   then s" 1048576" a KEYED-STORE ;

: PRESENT-IN ( str n ^ARENA:arena -- )
   {: q:str n:n a:^ :}
   q false a LABELLED-STORE a ANSWER-ON {: psql:^ pdoc:^ :}
   q true a LABELLED-STORE a ANSWER-ON {: sql:^ doc:^ :}
   psql $ s" .label IS NOT NULL" STR:CONTAINS? TTRUE
   sql $ s" .label IS NOT NULL" STR:CONTAINS? TFALSE
   sql $ s" .labelled" STR:CONTAINS? TTRUE
   doc $ pdoc $ a false SAME? TTRUE
   doc $ JSON:PARSE a ROWS VEC:COUNT n T= ;

\ On a label column whose `present` column is stored, the query tests that
\ column and answers its n rows as it does testing the label IS NOT NULL.
: PRESENT ( str n -- ) [: PRESENT-IN ;] ARENA:WITH ;

\ A slot's `present` column replaces its IS NOT NULL test; node 5 has no
\ label.
: PRESENT-TESTS ( -- )
   s" SELECT ?s ?l WHERE { ?s rdfs:label ?l }" 12 PRESENT
   s" SELECT ?s ?l WHERE { ?s rdfs:label ?l . ?s a t:11 }" 2 PRESENT ;

\ NODE-STORE with a third source of node, `t:95` from a node to itself, its
\ object `notnull`.
: SELF-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(s,'{sources}',jsonb_path_query_array(s,'$.sources[0 to 1]')||jsonb_set(jsonb_set(s#>'{sources,0}','{p,term,value}','\"urn:test:95\"'),'{o}','{\"col\":\"id\",\"shape\":\"id\",\"indexed\":true,\"notnull\":true}'))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

: ON-SELF-IN ( str str n str ^ARENA:arena -- )
   {: a:^ :} a SELF-STORE a TIMES-ON ;

\ On SELF-STORE, the query answers the expected document and its statement
\ names node n times.
: ON-SELF ( str n str -- )
   {: q:str n:n w:str :}
   q s" sparql_test.node" n w [: ON-SELF-IN ;] ARENA:WITH ;

\ OPTIONALs that read a row no pattern before them does share one LEFT JOIN
\ of it. Node 5 has no label, 10 no kind, 99 no row.
: SHARED-ROWS ( -- )
   s" SELECT ?s ?l ?k WHERE { VALUES ?s { t:1 t:5 t:10 t:99 } OPTIONAL { ?s rdfs:label ?l } OPTIONAL { ?s a ?k } }" 1
   s" {'head':{'vars':['s','l','k']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'l':{'type':'literal','value':'Lathe'},'k':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:5'},'k':{'type':'uri','value':'urn:test:11'}},{'s':{'type':'uri','value':'urn:test:10'},'l':{'type':'literal','value':'Machine'}},{'s':{'type':'uri','value':'urn:test:99'}}]}}"
   NODES
   \ The unbound ?k errs where the IF tests it and the COALESCE goes on.
   s" SELECT ?s ?v WHERE { VALUES ?s { t:1 t:10 t:99 } OPTIONAL { ?s rdfs:label ?l } OPTIONAL { ?s a ?k } BIND(COALESCE(IF(?k = t:10, 'm', ?l), ?l, 'none') AS ?v) }" 1
   s" {'head':{'vars':['s','v']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'v':{'type':'literal','value':'m'}},{'s':{'type':'uri','value':'urn:test:10'},'v':{'type':'literal','value':'Machine'}},{'s':{'type':'uri','value':'urn:test:99'},'v':{'type':'literal','value':'none'}}]}}"
   NODES
   \ The joined triple reads a row of its own, which 99 does not have.
   s" SELECT ?s ?l ?k ?i WHERE { VALUES ?s { t:1 t:99 } OPTIONAL { ?s rdfs:label ?l } OPTIONAL { ?s a ?k } ?s t:95 ?i }" 2
   s" {'head':{'vars':['s','l','k','i']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'l':{'type':'literal','value':'Lathe'},'k':{'type':'uri','value':'urn:test:10'},'i':{'type':'uri','value':'urn:test:1'}}]}}"
   ON-SELF
   \ ?v is the kind where there is one, else the node: a copy each, the
   \ second OPTIONAL's in each branch of its lateral, which meets ?v.
   s" SELECT ?s ?v WHERE { VALUES ?s { t:5 t:10 t:99 } OPTIONAL { ?s a ?v } OPTIONAL { ?s t:95 ?v } }" 3
   s" {'head':{'vars':['s','v']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:5'},'v':{'type':'uri','value':'urn:test:11'}},{'s':{'type':'uri','value':'urn:test:10'},'v':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:99'}}]}}"
   ON-SELF
   \ Where ?s is unbound the first OPTIONAL binds it to each labelled node; each
   \ OPTIONAL meets the maybe ?s in a lateral reading its row in both branches.
   s" SELECT ?s ?l ?k WHERE { VALUES ?s { t:5 UNDEF } OPTIONAL { ?s rdfs:label ?l } OPTIONAL { ?s a ?k } FILTER(?s IN (t:1, t:5)) }" 4
   s" {'head':{'vars':['s','l','k']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:5'},'k':{'type':'uri','value':'urn:test:11'}},{'s':{'type':'uri','value':'urn:test:1'},'l':{'type':'literal','value':'Lathe'},'k':{'type':'uri','value':'urn:test:10'}}]}}"
   NODES
   \ Inside an EXISTS ?s is the outer row's.
   s" SELECT ?s WHERE { VALUES ?s { t:1 t:5 t:10 t:99 } FILTER EXISTS { OPTIONAL { ?s rdfs:label ?l } OPTIONAL { ?s a ?k } FILTER(!BOUND(?l) || !BOUND(?k)) } }" 1
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:5'}},{'s':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:99'}}]}}"
   NODES
   \ After the slice too, and before it where ORDER BY reads one of them.
   s" SELECT ?l ?k WHERE { VALUES ?s { t:1 t:5 t:10 } OPTIONAL { ?s rdfs:label ?l } OPTIONAL { ?s a ?k } } ORDER BY DESC(?s) LIMIT 2" 1
   s" {'head':{'vars':['l','k']},'results':{'bindings':[{'k':{'type':'uri','value':'urn:test:11'}},{'l':{'type':'literal','value':'Machine'}}]}}"
   NODES
   s" SELECT ?l ?k WHERE { VALUES ?s { t:1 t:5 t:10 } OPTIONAL { ?s rdfs:label ?l } OPTIONAL { ?s a ?k } } ORDER BY ?k LIMIT 2" 1
   s" {'head':{'vars':['l','k']},'results':{'bindings':[{'l':{'type':'literal','value':'Machine'}},{'l':{'type':'literal','value':'Lathe'},'k':{'type':'uri','value':'urn:test:10'}}]}}"
   NODES
   \ ORDER BY reads the one after the BIND: it joins before the slice.
   s" SELECT ?l ?m ?k WHERE { VALUES ?s { t:1 t:5 t:10 } OPTIONAL { ?s rdfs:label ?l } OPTIONAL { ?s a ?m } BIND(1 AS ?z) OPTIONAL { ?s a ?k } } ORDER BY ?k LIMIT 2" 2
   s" {'head':{'vars':['l','m','k']},'results':{'bindings':[{'l':{'type':'literal','value':'Machine'}},{'l':{'type':'literal','value':'Lathe'},'m':{'type':'uri','value':'urn:test:10'},'k':{'type':'uri','value':'urn:test:10'}}]}}"
   NODES ;

\ Three sources, each of one table: t:90 node's kind, t:91 its id and t:92
\ mark's object.
: SIBLING-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(s,'{sources}','[{\"from\":\"sparql_test.node\",\"graph\":null,\"s\":{\"col\":\"id\",\"shape\":\"id\",\"indexed\":true,\"unique\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:test:90\"}},\"o\":{\"col\":\"kind\",\"shape\":\"id\",\"indexed\":true}},{\"from\":\"sparql_test.node\",\"graph\":null,\"s\":{\"col\":\"id\",\"shape\":\"id\",\"indexed\":true,\"unique\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:test:91\"}},\"o\":{\"col\":\"id\",\"shape\":\"id\",\"indexed\":true,\"notnull\":true}},{\"from\":\"sparql_test.mark\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id\",\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:test:92\"}},\"o\":{\"col\":\"o\",\"shape\":\"id\",\"indexed\":true,\"notnull\":true}}]')::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

: ON-SIBLINGS-IN ( str str n str ^ARENA:arena -- )
   {: a:^ :} a SIBLING-STORE a TIMES-ON ;

\ On SIBLING-STORE, the query answers the expected document and its
\ statement names t n times.
: ON-SIBLINGS ( str str n str -- ) [: ON-SIBLINGS-IN ;] ARENA:WITH ;

\ Each row takes ?v from the first OPTIONAL that binds it, and a later one
\ of another value keeps the row; met again, ?v is a column of its own.
: MET-AGAIN ( -- )
   s" SELECT ?s ?v WHERE { VALUES ?s { t:1 t:3 t:10 t:99 } OPTIONAL { ?s t:92 ?v } OPTIONAL { ?s t:90 ?v } OPTIONAL { ?s t:91 ?v } OPTIONAL { ?s t:92 ?v } OPTIONAL { ?s t:90 ?v } OPTIONAL { ?s t:91 ?v } OPTIONAL { ?s t:92 ?v } OPTIONAL { ?s t:90 ?v } }"
   s" CROSS JOIN LATERAL (SELECT COALESCE("
   s" {'head':{'vars':['s','v']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'v':{'type':'uri','value':'urn:test:7'}},{'s':{'type':'uri','value':'urn:test:3'},'v':{'type':'uri','value':'urn:test:11'}},{'s':{'type':'uri','value':'urn:test:10'},'v':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:99'}}]}}"
   [: SIBLING-STORE ;] HOLDS-ON
   \ Joined groups drop a row where two bind ?v to two values.
   s" SELECT ?s ?v WHERE { { VALUES ?s { t:1 t:2 t:3 t:4 t:10 t:99 } OPTIONAL { ?s t:22 ?v } } { VALUES ?s { t:1 t:2 t:3 t:4 t:10 t:99 } OPTIONAL { ?s t:21 ?v } } { VALUES ?s { t:1 t:2 t:3 t:4 t:10 t:99 } OPTIONAL { ?s t:20 ?v } } { VALUES ?s { t:1 t:2 t:3 t:4 t:10 t:99 } OPTIONAL { ?s a ?v } } }"
   s" CROSS JOIN LATERAL (SELECT COALESCE("
   s" {'head':{'vars':['s','v']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:2'},'v':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:99'}}]}}"
   HOLDS
   \ The third OPTIONAL meets the first two's ?v through a stand. A BIND or a
   \ SELECT expression reading ?v twice reads the column its stand writes once.
   s" SELECT ?s ?y WHERE { VALUES ?s { t:1 t:3 t:10 t:99 } OPTIONAL { ?s t:92 ?v } OPTIONAL { ?s t:90 ?v } OPTIONAL { ?s t:91 ?v } BIND(CONCAT(STR(?v), STR(?v)) AS ?y) }"
   s" COALESCE(" 2
   s" {'head':{'vars':['s','y']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'y':{'type':'literal','value':'urn:test:7urn:test:7'}},{'s':{'type':'uri','value':'urn:test:3'},'y':{'type':'literal','value':'urn:test:11urn:test:11'}},{'s':{'type':'uri','value':'urn:test:10'},'y':{'type':'literal','value':'urn:test:10urn:test:10'}},{'s':{'type':'uri','value':'urn:test:99'}}]}}"
   ON-SIBLINGS
   s" SELECT ?s (CONCAT(STR(?v), STR(?v)) AS ?y) WHERE { VALUES ?s { t:1 t:3 t:10 t:99 } OPTIONAL { ?s t:92 ?v } OPTIONAL { ?s t:90 ?v } OPTIONAL { ?s t:91 ?v } }"
   s" COALESCE(" 2
   s" {'head':{'vars':['s','y']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'y':{'type':'literal','value':'urn:test:7urn:test:7'}},{'s':{'type':'uri','value':'urn:test:3'},'y':{'type':'literal','value':'urn:test:11urn:test:11'}},{'s':{'type':'uri','value':'urn:test:10'},'y':{'type':'literal','value':'urn:test:10urn:test:10'}},{'s':{'type':'uri','value':'urn:test:99'}}]}}"
   ON-SIBLINGS
   \ ?v, a COALESCE of two columns, is written at each read: a key, the
   \ projection, a BIND or a copy; descending, the slice drops the unbound ?v.
   s" SELECT ?s WHERE { VALUES ?s { t:1 t:3 t:10 t:99 } OPTIONAL { ?s t:92 ?v } OPTIONAL { ?s t:90 ?v } OPTIONAL { ?s t:91 ?v } } ORDER BY DESC(STR(?v)) STRLEN(STR(?v)) LIMIT 3"
   s" CROSS JOIN LATERAL (SELECT COALESCE("
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:10'}}]}}"
   [: SIBLING-STORE ;] HOLDS-ON
   s" SELECT ?s ?v WHERE { VALUES ?s { t:1 t:3 t:10 t:99 } OPTIONAL { ?s t:92 ?v } OPTIONAL { ?s t:90 ?v } OPTIONAL { ?s t:91 ?v } } ORDER BY DESC(STR(?v)) LIMIT 3"
   s" COALESCE(" 3
   s" {'head':{'vars':['s','v']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'v':{'type':'uri','value':'urn:test:7'}},{'s':{'type':'uri','value':'urn:test:3'},'v':{'type':'uri','value':'urn:test:11'}},{'s':{'type':'uri','value':'urn:test:10'},'v':{'type':'uri','value':'urn:test:10'}}]}}"
   ON-SIBLINGS
   s" SELECT ?s ?y WHERE { VALUES ?s { t:1 t:3 t:10 t:99 } OPTIONAL { ?s t:92 ?v } OPTIONAL { ?s t:90 ?v } OPTIONAL { ?s t:91 ?v } BIND(?v AS ?a) BIND(IF(BOUND(?a), ?v, ?s) AS ?y) }"
   s" COALESCE(" 3
   s" {'head':{'vars':['s','y']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'y':{'type':'uri','value':'urn:test:7'}},{'s':{'type':'uri','value':'urn:test:3'},'y':{'type':'uri','value':'urn:test:11'}},{'s':{'type':'uri','value':'urn:test:10'},'y':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:99'},'y':{'type':'uri','value':'urn:test:99'}}]}}"
   ON-SIBLINGS
   \ A copy of ?v bound after an expression that reads ?v reads it again.
   s" SELECT ?s (STR(?v) AS ?p) (?v AS ?a) WHERE { VALUES ?s { t:1 t:3 t:10 t:99 } OPTIONAL { ?s t:92 ?v } OPTIONAL { ?s t:90 ?v } OPTIONAL { ?s t:91 ?v } }"
   s" COALESCE(" 3
   s" {'head':{'vars':['s','p','a']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'p':{'type':'literal','value':'urn:test:7'},'a':{'type':'uri','value':'urn:test:7'}},{'s':{'type':'uri','value':'urn:test:3'},'p':{'type':'literal','value':'urn:test:11'},'a':{'type':'uri','value':'urn:test:11'}},{'s':{'type':'uri','value':'urn:test:10'},'p':{'type':'literal','value':'urn:test:10'},'a':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:99'}}]}}"
   ON-SIBLINGS
   s" SELECT ?s ?p ?a WHERE { VALUES ?s { t:1 t:3 t:10 t:99 } OPTIONAL { ?s t:92 ?v } OPTIONAL { ?s t:90 ?v } OPTIONAL { ?s t:91 ?v } BIND(STR(?v) AS ?p) BIND(?v AS ?a) FILTER(?a != t:11 && ?p != 'urn:test:3') }"
   s" COALESCE(" 5
   s" {'head':{'vars':['s','p','a']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'p':{'type':'literal','value':'urn:test:7'},'a':{'type':'uri','value':'urn:test:7'}},{'s':{'type':'uri','value':'urn:test:10'},'p':{'type':'literal','value':'urn:test:10'},'a':{'type':'uri','value':'urn:test:10'}}]}}"
   ON-SIBLINGS
   \ A FILTER after a BIND that reads ?v reads it a second time.
   s" SELECT ?s ?p WHERE { VALUES ?s { t:1 t:3 t:10 t:99 } OPTIONAL { ?s t:92 ?v } OPTIONAL { ?s t:90 ?v } OPTIONAL { ?s t:91 ?v } BIND(STR(?v) AS ?p) FILTER(?v != t:11) }"
   s" COALESCE(" 4
   s" {'head':{'vars':['s','p']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'p':{'type':'literal','value':'urn:test:7'}},{'s':{'type':'uri','value':'urn:test:10'},'p':{'type':'literal','value':'urn:test:10'}}]}}"
   ON-SIBLINGS
   \ ?a is read before its copy binds it, so the BIND alone reads ?v.
   s" SELECT ?s ?p WHERE { VALUES ?s { t:1 t:3 t:10 t:99 } OPTIONAL { ?s t:92 ?v } OPTIONAL { ?s t:90 ?v } OPTIONAL { ?s t:91 ?v } BIND(STR(?v) AS ?p) BIND(STR(?a) AS ?z) BIND(?v AS ?a) }"
   s" COALESCE(" 2
   s" {'head':{'vars':['s','p']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'p':{'type':'literal','value':'urn:test:7'}},{'s':{'type':'uri','value':'urn:test:3'},'p':{'type':'literal','value':'urn:test:11'}},{'s':{'type':'uri','value':'urn:test:10'},'p':{'type':'literal','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:99'}}]}}"
   ON-SIBLINGS
   \ The enclosing level's FILTER and projection read ?v after the BIND that
   \ reads it in the OPTIONAL.
   s" SELECT * WHERE { VALUES ?s { t:1 t:3 t:10 t:99 } OPTIONAL { ?s t:91 ?o OPTIONAL { ?o t:92 ?v } OPTIONAL { ?s t:90 ?v } OPTIONAL { ?o t:91 ?v } BIND(STR(?v) AS ?p) } FILTER(?v != t:11) }"
   s" COALESCE(" 5
   s" {'head':{'vars':['s','o','v','p']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:1'},'v':{'type':'uri','value':'urn:test:7'},'p':{'type':'literal','value':'urn:test:7'}},{'s':{'type':'uri','value':'urn:test:10'},'o':{'type':'uri','value':'urn:test:10'},'v':{'type':'uri','value':'urn:test:10'},'p':{'type':'literal','value':'urn:test:10'}}]}}"
   ON-SIBLINGS
   \ The projection reads ?v after the BIND that reads it.
   s" SELECT ?s ?p ?v WHERE { VALUES ?s { t:1 t:3 t:10 t:99 } OPTIONAL { ?s t:92 ?v } OPTIONAL { ?s t:90 ?v } OPTIONAL { ?s t:91 ?v } BIND(STR(?v) AS ?p) }"
   s" COALESCE(" 3
   s" {'head':{'vars':['s','p','v']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'p':{'type':'literal','value':'urn:test:7'},'v':{'type':'uri','value':'urn:test:7'}},{'s':{'type':'uri','value':'urn:test:3'},'p':{'type':'literal','value':'urn:test:11'},'v':{'type':'uri','value':'urn:test:11'}},{'s':{'type':'uri','value':'urn:test:10'},'p':{'type':'literal','value':'urn:test:10'},'v':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:99'}}]}}"
   ON-SIBLINGS
   \ A triple after the BIND meets ?v, a second read of it.
   s" SELECT ?s ?p ?y WHERE { VALUES ?s { t:1 t:3 t:10 } OPTIONAL { ?s t:92 ?v } OPTIONAL { ?s t:90 ?v } OPTIONAL { ?s t:91 ?v } BIND(STR(?v) AS ?p) ?v t:91 ?y }"
   s" COALESCE(" 3
   s" {'head':{'vars':['s','p','y']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'p':{'type':'literal','value':'urn:test:11'},'y':{'type':'uri','value':'urn:test:11'}},{'s':{'type':'uri','value':'urn:test:10'},'p':{'type':'literal','value':'urn:test:10'},'y':{'type':'uri','value':'urn:test:10'}}]}}"
   ON-SIBLINGS ;

\ A copy of a merged value reads its column: the 2 COALESCEs are the stand
\ of the first two OPTIONALs' ?x and ?x's.
: COPIED-ONCE ( -- )
   s" SELECT ?s ?y ?a WHERE { VALUES ?s { t:1 t:3 t:10 t:99 } OPTIONAL { ?s t:92 ?x } OPTIONAL { ?s t:90 ?x } OPTIONAL { ?s t:91 ?x } BIND(?x AS ?a) BIND(CONCAT(STR(?x),STR(?a)) AS ?y) }"
   s" COALESCE(" 2
   s" {'head':{'vars':['s','y','a']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'y':{'type':'literal','value':'urn:test:7urn:test:7'},'a':{'type':'uri','value':'urn:test:7'}},{'s':{'type':'uri','value':'urn:test:3'},'y':{'type':'literal','value':'urn:test:11urn:test:11'},'a':{'type':'uri','value':'urn:test:11'}},{'s':{'type':'uri','value':'urn:test:10'},'y':{'type':'literal','value':'urn:test:10urn:test:10'},'a':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:99'}}]}}"
   [: ON-SIBLINGS-IN ;] ARENA:WITH ;

\ Patterns of one subject read its row once where the source's subject
\ column is unique, while the FROM holds that row.
: SUBJECT-ROWS ( -- )
   s" SELECT ?s ?l WHERE { ?s rdfs:label ?l ; a t:11 }" 1
   s" {'head':{'vars':['s','l']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'l':{'type':'literal','value':'Spindle'}},{'s':{'type':'uri','value':'urn:test:4'},'l':{'type':'literal','value':'Bolt'}}]}}"
   NODES
   s" SELECT ?l ?k WHERE { t:1 rdfs:label ?l ; a ?k }" 1
   s" {'head':{'vars':['l','k']},'results':{'bindings':[{'l':{'type':'literal','value':'Lathe'},'k':{'type':'uri','value':'urn:test:10'}}]}}"
   NODES
   s" SELECT ?s WHERE { ?s rdfs:label 'Lathe', 'Mill' }" 1
   s" {'head':{'vars':['s']},'results':{'bindings':[]}}"
   NODES
   s" SELECT ?s ?x WHERE { ?s rdfs:label 'Lathe' ; a ?k . ?x a ?k ; rdfs:label 'Mill' }" 2
   s" {'head':{'vars':['s','x']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'x':{'type':'uri','value':'urn:test:2'}}]}}"
   NODES
   \ A subject of two rows: edge's column is not unique.
   s" SELECT ?s WHERE { ?s t:20 t:2 ; t:22 t:4 }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:4'}}]}}"
   EXPECT
   s" ASK { t:1 a ?k . t:2 a ?k }" 2 s" {'head':{},'boolean':true}" NODES
   s" SELECT ?l ?k WHERE { ?s rdfs:label 'Lathe' OPTIONAL { ?s rdfs:label ?l } ?s a ?k }" 1
   s" {'head':{'vars':['l','k']},'results':{'bindings':[{'l':{'type':'literal','value':'Lathe'},'k':{'type':'uri','value':'urn:test:10'}}]}}"
   NODES
   \ An OPTIONAL of a column of the row the group reads reads it there,
   \ with no second copy of node: ?k is unbound where the kind is NULL.
   s" SELECT ?s ?k WHERE { ?s rdfs:label ?l OPTIONAL { ?s a ?k } }" 1
   s" {'head':{'vars':['s','k']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'k':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:2'},'k':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:3'},'k':{'type':'uri','value':'urn:test:11'}},{'s':{'type':'uri','value':'urn:test:4'},'k':{'type':'uri','value':'urn:test:11'}},{'s':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:11'}},{'s':{'type':'uri','value':'urn:test:20'}},{'s':{'type':'uri','value':'urn:test:30'}},{'s':{'type':'uri','value':'urn:test:40'},'k':{'type':'uri','value':'urn:test:12'}},{'s':{'type':'uri','value':'urn:test:41'},'k':{'type':'uri','value':'urn:test:12'}},{'s':{'type':'uri','value':'urn:test:42'},'k':{'type':'uri','value':'urn:test:12'}},{'s':{'type':'uri','value':'urn:test:43'},'k':{'type':'uri','value':'urn:test:12'}}]}}"
   NODES
   s" SELECT ?x ?y ?w WHERE { ?x rdfs:label 'Lathe' . ?x t:21* ?y OPTIONAL { ?x t:30 ?w } ?x rdfs:label 'Lathe' }"
   s" {'head':{'vars':['x','y','w']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'},'y':{'type':'uri','value':'urn:test:1'},'w':{'type':'literal','value':'1200','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'x':{'type':'uri','value':'urn:test:1'},'y':{'type':'uri','value':'urn:test:2'},'w':{'type':'literal','value':'1200','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   EXPECT
   s" SELECT ?s WHERE { ?s a t:10 FILTER EXISTS { ?s rdfs:label 'Lathe' ; a t:10 } }" 2
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}}]}}"
   NODES ;

: FILTERS ( -- )
   s" SELECT ?s ?w WHERE { ?s t:30 ?w FILTER(?w > 100) }"
   s" {'head':{'vars':['s','w']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'w':{'type':'literal','value':'1200','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:2'},'w':{'type':'literal','value':'950.5','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}}]}}"
   EXPECT
   \ A datatype written with a prefix is the same IRI written in full.
   s" PREFIX x: <http://www.w3.org/2001/XMLSchema#> SELECT ?s WHERE { ?s t:30 '1200'^^x:integer }"
   s" SELECT ?s WHERE { ?s t:30 1200 }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}}]}}"
   ALIKE
   s" SELECT ?l WHERE { ?s rdfs:label ?l FILTER(STRSTARTS(?l, 'M')) }"
   s" {'head':{'vars':['l']},'results':{'bindings':[{'l':{'type':'literal','value':'Mill'}},{'l':{'type':'literal','value':'Machine'}}]}}"
   EXPECT ;

\ The store's two node sources, the rdfs:label one's object the constant
\ "Lathe" in place of label.
: LABEL-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(jsonb_set(s,'{sources}',jsonb_path_query_array(s,'$.sources[0 to 1]')),'{sources,0,o}',jsonb_build_object('term',jsonb_build_object('type','literal','value','Lathe')))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ The query of the pattern with the filter, negated when neg.
: FILTERED ( str str bool ^ARENA:arena -- ^VEC:vector<u8> )
   {: pat:str x:str neg:bool a:^ :}
   a TEXT-VEC {: out:^ :}
   s" SELECT * WHERE { " out VEC:APPEND  pat out VEC:APPEND
   s"  FILTER(" out VEC:APPEND
   neg if s" !(" out VEC:APPEND then
   x out VEC:APPEND
   neg if s" )" out VEC:APPEND then
   s" ) }" out VEC:APPEND out ;

\ On the node sources runtime.sql keeps the one row when keep, and on the
\ term store the compiler keeps the candidate reading node when keep; the
\ two answer alike.
: DECIDED ( str ^texts bool ^ARENA:arena -- )
   {: q:str store:^ keep:bool a:^ :}
   q a NODE-STORE a ANSWER-ON {: csql:^ cdoc:^ :}
   q store a ANSWER-ON {: tsql:^ tdoc:^ :}
   tdoc $ cdoc $ a false SAME? dup TTRUE
   0= if tdoc $ type cr cdoc $ type cr exit then
   cdoc $ JSON:PARSE a ROWS VEC:COUNT 0<> keep xor 0= TTRUE
   tsql $ s" sparql_test.node" STR:CONTAINS? keep xor 0= TTRUE ;

: DECIDES-ON ( str str bool bool ^texts ^ARENA:arena -- )
   {: pat:str x:str kx:bool kn:bool store:^ a:^ :}
   pat x false a FILTERED $ store kx a DECIDED
   pat x true a FILTERED $ store kn a DECIDED ;

: IRI-IN ( str bool bool ^ARENA:arena -- )
   {: x:str kx:bool kn:bool a:^ :}
   s" t:5 a ?k" x kx kn a CONSTANT-STORE a DECIDES-ON ;

: STRING-IN ( str bool bool ^ARENA:arena -- )
   {: x:str kx:bool kn:bool a:^ :}
   s" t:1 rdfs:label ?l" x kx kn a LABEL-STORE a DECIDES-ON ;

\ The filter over ?k, which is t:11 on t:5, decides as runtime.sql does:
\ the two flags say whether the filter and its negation keep the row
\ (true is true false, false is false true, an error is false false).
: IRI-DECIDED ( str bool bool -- ) [: IRI-IN ;] ARENA:WITH ;

\ The filter over ?l, which is "Lathe" on t:1, decides as IRI-DECIDED.
: STRING-DECIDED ( str bool bool -- ) [: STRING-IN ;] ARENA:WITH ;

: DECIDED-EQUALS ( -- )
   s" ?k = t:11" true false IRI-DECIDED
   s" ?k = t:10" false true IRI-DECIDED
   s" ?k = 'urn:test:11'" false true IRI-DECIDED
   s" ?k != t:11" false true IRI-DECIDED
   s" ?k != t:10" true false IRI-DECIDED
   s" ?l = 'Lathe'" true false STRING-DECIDED
   s" ?l = 'Mill'" false true STRING-DECIDED
   s" ?l = t:1" false true STRING-DECIDED
   s" ?l != 'Lathe'" false true STRING-DECIDED
   s" ?l != 'Mill'" true false STRING-DECIDED ;

: DECIDED-INS ( -- )
   s" ?k IN (t:10, t:11)" true false IRI-DECIDED
   s" ?k IN (t:10)" false true IRI-DECIDED
   s" ?k NOT IN (t:10)" true false IRI-DECIDED
   s" ?k NOT IN (t:11)" false true IRI-DECIDED
   s" ?l IN ('Mill', 'Lathe')" true false STRING-DECIDED
   s" ?l IN ('Mill')" false true STRING-DECIDED
   s" ?l NOT IN ('Mill')" true false STRING-DECIDED
   s" ?l NOT IN ('Lathe')" false true STRING-DECIDED ;

: DECIDED-SAMETERMS ( -- )
   s" sameTerm(?k, t:11)" true false IRI-DECIDED
   s" sameTerm(?k, 'urn:test:11')" false true IRI-DECIDED
   s" sameTerm(?l, 'Lathe')" true false STRING-DECIDED
   s" sameTerm(?l, t:1)" false true STRING-DECIDED ;

: DECIDED-KINDS ( -- )
   s" isIRI(?k)" true false IRI-DECIDED
   s" isURI(?k)" true false IRI-DECIDED
   s" isLiteral(?k)" false true IRI-DECIDED
   s" isBlank(?k)" false true IRI-DECIDED
   s" isIRI(?l)" false true STRING-DECIDED
   s" isLiteral(?l)" true false STRING-DECIDED
   s" isBlank(?l)" false true STRING-DECIDED ;

: DECIDED-STRS ( -- )
   s" STR(?k) = 'urn:test:11'" true false IRI-DECIDED
   s" STR(?k) = 'urn:test:1'" false true IRI-DECIDED
   s" STR(?l) = 'Lathe'" true false STRING-DECIDED
   s" STR(?l) = 'Mill'" false true STRING-DECIDED ;

: DECIDED-STARTS ( -- )
   s" STRSTARTS(STR(?k), 'urn:')" true false IRI-DECIDED
   s" STRSTARTS(STR(?k), 'tender:')" false true IRI-DECIDED
   s" STRSTARTS(?k, 'urn:')" false false IRI-DECIDED
   s" STRSTARTS(?l, 'La')" true false STRING-DECIDED
   s" STRSTARTS(?l, 'Mi')" false true STRING-DECIDED
   s" STRSTARTS(?l, t:1)" false false STRING-DECIDED ;

: DECIDED-ENDS ( -- )
   s" STRENDS(STR(?k), ':11')" true false IRI-DECIDED
   s" STRENDS(STR(?k), ':10')" false true IRI-DECIDED
   s" STRENDS(?k, '11')" false false IRI-DECIDED
   s" STRENDS(?l, 'he')" true false STRING-DECIDED
   s" STRENDS(?l, 'x')" false true STRING-DECIDED
   s" STRENDS(?l, t:1)" false false STRING-DECIDED ;

: DECIDED-CONTAINS ( -- )
   s" CONTAINS(STR(?k), 'test')" true false IRI-DECIDED
   s" CONTAINS(STR(?k), 'x')" false true IRI-DECIDED
   s" CONTAINS(?k, 'test')" false false IRI-DECIDED
   s" CONTAINS(?l, 'ath')" true false STRING-DECIDED
   s" CONTAINS(?l, '')" true false STRING-DECIDED
   s" CONTAINS(?l, 'z')" false true STRING-DECIDED
   s" CONTAINS(?l, t:1)" false false STRING-DECIDED ;

\ `&&`, `||` and `!` are three-valued, an error as SQL's NULL.
: DECIDED-LOGIC ( -- )
   s" isIRI(?k) && STRSTARTS(?k, 'u')" false false IRI-DECIDED
   s" isLiteral(?k) && STRSTARTS(?k, 'u')" false true IRI-DECIDED
   s" isIRI(?k) || STRSTARTS(?k, 'u')" true false IRI-DECIDED
   s" isLiteral(?k) || STRSTARTS(?k, 'u')" false false IRI-DECIDED
   s" isLiteral(?k) || isBlank(?k)" false true IRI-DECIDED
   s" ?l = 'Lathe' || ?l = 'Mill'" true false STRING-DECIDED
   s" ?l = 'Mill' || STRSTARTS(?l, t:1)" false false STRING-DECIDED ;

\ isIRI, isURI, isBlank, isLiteral, isNumeric, DATATYPE, LANG and DATATYPE
\ = or != an IRI of an id column, bound and unbound, in BIND, FILTER and
\ an OPTIONAL's FILTER.
: ID-KINDS ( -- )
   s" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?i ?u ?b ?l ?n ?d ?g ?e ?f WHERE { GRAPH t:7 { t:1 t:23 ?v } BIND(isIRI(?v) AS ?i) BIND(isURI(?v) AS ?u) BIND(isBlank(?v) AS ?b) BIND(isLiteral(?v) AS ?l) BIND(isNumeric(?v) AS ?n) BIND(DATATYPE(?v) AS ?d) BIND(LANG(?v) AS ?g) BIND(DATATYPE(?v) = xsd:string AS ?e) BIND(xsd:string != DATATYPE(?v) AS ?f) }"
   s" sparql.isiri("
   s" {'head':{'vars':['i','u','b','l','n','d','g','e','f']},'results':{'bindings':[{'b':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'i':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'l':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'n':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'u':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'}}]}}"
   WITHOUT
   s" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?s ?i ?u ?b ?l ?n ?d ?g ?e ?f WHERE { VALUES ?s { t:1 t:3 } OPTIONAL { GRAPH t:7 { ?s t:23 ?v } } BIND(isIRI(?v) AS ?i) BIND(isURI(?v) AS ?u) BIND(isBlank(?v) AS ?b) BIND(isLiteral(?v) AS ?l) BIND(isNumeric(?v) AS ?n) BIND(DATATYPE(?v) AS ?d) BIND(LANG(?v) AS ?g) BIND(DATATYPE(?v) = xsd:string AS ?e) BIND(xsd:string != DATATYPE(?v) AS ?f) }"
   s" sparql.isiri("
   s" {'head':{'vars':['s','i','u','b','l','n','d','g','e','f']},'results':{'bindings':[{'b':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'i':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'l':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'n':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'s':{'type':'uri','value':'urn:test:1'},'u':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'}},{'s':{'type':'uri','value':'urn:test:3'}}]}}"
   WITHOUT
   s" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?s WHERE { GRAPH t:7 { ?s t:23 ?v } FILTER(isIRI(?v) && isURI(?v) && !isBlank(?v) && !isLiteral(?v) && !isNumeric(?v)) }"
   s" sparql.isiri("
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:2'}}]}}"
   WITHOUT
   s" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?s WHERE { GRAPH t:7 { ?s t:23 ?v } FILTER(!(DATATYPE(?v) = xsd:string) || !(xsd:string != DATATYPE(?v)) || !isIRI(?v)) }"
   s" sparql.datatype("
   s" {'head':{'vars':['s']},'results':{'bindings':[]}}"
   WITHOUT
   s" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?s WHERE { VALUES ?s { t:1 t:3 } OPTIONAL { GRAPH t:7 { ?s t:23 ?v } } FILTER(isIRI(?v) || !isIRI(?v) || isURI(?v) || !isURI(?v) || isBlank(?v) || !isBlank(?v) || isLiteral(?v) || !isLiteral(?v) || isNumeric(?v) || !isNumeric(?v) || DATATYPE(?v) = xsd:string || DATATYPE(?v) != xsd:string || LANG(?v) = '' || LANG(?v) != '') }"
   s" sparql.isiri("
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}}]}}"
   WITHOUT
   s" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?s ?v WHERE { VALUES ?s { t:1 t:3 } OPTIONAL { GRAPH t:7 { ?s t:23 ?v } FILTER(isIRI(?v) && isURI(?v) && !isBlank(?v) && !isLiteral(?v) && !isNumeric(?v)) } }"
   s" sparql.isiri("
   s" {'head':{'vars':['s','v']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'v':{'type':'uri','value':'urn:test:7'}},{'s':{'type':'uri','value':'urn:test:3'}}]}}"
   WITHOUT
   s" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?s ?w WHERE { VALUES ?s { t:1 t:3 } OPTIONAL { GRAPH t:7 { ?s t:23 ?v } } OPTIONAL { ?s rdfs:label ?w FILTER(isIRI(?v) || !isIRI(?v) || isURI(?v) || !isURI(?v) || isBlank(?v) || !isBlank(?v) || isLiteral(?v) || !isLiteral(?v) || isNumeric(?v) || !isNumeric(?v) || DATATYPE(?v) = xsd:string || DATATYPE(?v) != xsd:string || LANG(?v) = '' || LANG(?v) != '') } }"
   s" sparql.isiri("
   s" {'head':{'vars':['s','w']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'w':{'type':'literal','value':'Lathe'}},{'s':{'type':'uri','value':'urn:test:3'}}]}}"
   WITHOUT ;

\ isIRI, isURI, isBlank, isLiteral, isNumeric, DATATYPE, LANG and DATATYPE
\ = or != an IRI of a text column, bound and unbound, in BIND, FILTER and
\ an OPTIONAL's FILTER.
: TEXT-KINDS ( -- )
   s" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?i ?u ?b ?l ?n ?d ?g ?e ?f WHERE { GRAPH t:notes { t:3 rdfs:comment ?v } BIND(isIRI(?v) AS ?i) BIND(isURI(?v) AS ?u) BIND(isBlank(?v) AS ?b) BIND(isLiteral(?v) AS ?l) BIND(isNumeric(?v) AS ?n) BIND(DATATYPE(?v) AS ?d) BIND(LANG(?v) AS ?g) BIND(DATATYPE(?v) = xsd:string AS ?e) BIND(xsd:string != DATATYPE(?v) AS ?f) }"
   s" sparql.isliteral("
   s" {'head':{'vars':['i','u','b','l','n','d','g','e','f']},'results':{'bindings':[{'b':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'d':{'type':'uri','value':'http://www.w3.org/2001/XMLSchema#string'},'e':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'f':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'g':{'type':'literal','value':''},'i':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'l':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'n':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'u':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'}}]}}"
   WITHOUT
   s" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?s ?i ?u ?b ?l ?n ?d ?g ?e ?f WHERE { VALUES ?s { t:3 t:5 } OPTIONAL { GRAPH t:notes { ?s rdfs:comment ?v } } BIND(isIRI(?v) AS ?i) BIND(isURI(?v) AS ?u) BIND(isBlank(?v) AS ?b) BIND(isLiteral(?v) AS ?l) BIND(isNumeric(?v) AS ?n) BIND(DATATYPE(?v) AS ?d) BIND(LANG(?v) AS ?g) BIND(DATATYPE(?v) = xsd:string AS ?e) BIND(xsd:string != DATATYPE(?v) AS ?f) }"
   s" sparql.isliteral("
   s" {'head':{'vars':['s','i','u','b','l','n','d','g','e','f']},'results':{'bindings':[{'b':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'d':{'type':'uri','value':'http://www.w3.org/2001/XMLSchema#string'},'e':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'f':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'g':{'type':'literal','value':''},'i':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'l':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'n':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'s':{'type':'uri','value':'urn:test:3'},'u':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'}},{'s':{'type':'uri','value':'urn:test:5'}}]}}"
   WITHOUT
   s" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?s WHERE { GRAPH t:notes { ?s rdfs:comment ?v } FILTER(isLiteral(?v) && !isIRI(?v) && !isURI(?v) && !isBlank(?v) && !isNumeric(?v)) }"
   s" sparql.isliteral("
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:3'}}]}}"
   WITHOUT
   s" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?s WHERE { GRAPH t:notes { ?s rdfs:comment ?v } FILTER(DATATYPE(?v) = xsd:string && !(xsd:string != DATATYPE(?v)) && sameTerm(DATATYPE(?v), xsd:string) && LANG(?v) = '') }"
   s" sparql.datatype("
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:3'}}]}}"
   WITHOUT
   s" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?s WHERE { VALUES ?s { t:3 t:5 } OPTIONAL { GRAPH t:notes { ?s rdfs:comment ?v } } FILTER(isIRI(?v) || !isIRI(?v) || isURI(?v) || !isURI(?v) || isBlank(?v) || !isBlank(?v) || isLiteral(?v) || !isLiteral(?v) || isNumeric(?v) || !isNumeric(?v) || DATATYPE(?v) = xsd:string || DATATYPE(?v) != xsd:string || LANG(?v) = '' || LANG(?v) != '') }"
   s" sparql.isliteral("
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}}]}}"
   WITHOUT
   s" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?s ?v WHERE { VALUES ?s { t:3 t:5 } OPTIONAL { GRAPH t:notes { ?s rdfs:comment ?v } FILTER(isLiteral(?v) && !isIRI(?v) && !isURI(?v) && !isBlank(?v) && !isNumeric(?v)) } }"
   s" sparql.isliteral("
   s" {'head':{'vars':['s','v']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'v':{'type':'literal','value':'worn'}},{'s':{'type':'uri','value':'urn:test:5'}}]}}"
   WITHOUT
   s" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?s ?w WHERE { VALUES ?s { t:3 t:5 } OPTIONAL { GRAPH t:notes { ?s rdfs:comment ?v } } OPTIONAL { ?s a ?w FILTER(isIRI(?v) || !isIRI(?v) || isURI(?v) || !isURI(?v) || isBlank(?v) || !isBlank(?v) || isLiteral(?v) || !isLiteral(?v) || isNumeric(?v) || !isNumeric(?v) || DATATYPE(?v) = xsd:string || DATATYPE(?v) != xsd:string || LANG(?v) = '' || LANG(?v) != '') } }"
   s" sparql.isliteral("
   s" {'head':{'vars':['s','w']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'w':{'type':'uri','value':'urn:test:11'}},{'s':{'type':'uri','value':'urn:test:5'}}]}}"
   WITHOUT ;

\ isIRI, isURI, isBlank, isLiteral, isNumeric, DATATYPE, LANG and DATATYPE
\ = or != an IRI of a number column, bound and unbound, in BIND, FILTER and
\ an OPTIONAL's FILTER.
: NUMBER-KINDS ( -- )
   s" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?i ?u ?b ?l ?n ?d ?g ?e ?f WHERE { GRAPH <urn:test:values> { t:3 t:30 ?v } BIND(isIRI(?v) AS ?i) BIND(isURI(?v) AS ?u) BIND(isBlank(?v) AS ?b) BIND(isLiteral(?v) AS ?l) BIND(isNumeric(?v) AS ?n) BIND(DATATYPE(?v) AS ?d) BIND(LANG(?v) AS ?g) BIND(DATATYPE(?v) = xsd:string AS ?e) BIND(xsd:string != DATATYPE(?v) AS ?f) }"
   s" sparql.isnumeric("
   s" {'head':{'vars':['i','u','b','l','n','d','g','e','f']},'results':{'bindings':[{'b':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'d':{'type':'uri','value':'http://www.w3.org/2001/XMLSchema#integer'},'e':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'f':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'g':{'type':'literal','value':''},'i':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'l':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'n':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'u':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'}}]}}"
   VALUE-WITHOUT
   s" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?s ?i ?u ?b ?l ?n ?d ?g ?e ?f WHERE { VALUES ?s { t:3 t:10 } OPTIONAL { GRAPH <urn:test:values> { ?s t:30 ?v } } BIND(isIRI(?v) AS ?i) BIND(isURI(?v) AS ?u) BIND(isBlank(?v) AS ?b) BIND(isLiteral(?v) AS ?l) BIND(isNumeric(?v) AS ?n) BIND(DATATYPE(?v) AS ?d) BIND(LANG(?v) AS ?g) BIND(DATATYPE(?v) = xsd:string AS ?e) BIND(xsd:string != DATATYPE(?v) AS ?f) }"
   s" sparql.isnumeric("
   s" {'head':{'vars':['s','i','u','b','l','n','d','g','e','f']},'results':{'bindings':[{'b':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'d':{'type':'uri','value':'http://www.w3.org/2001/XMLSchema#integer'},'e':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'f':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'g':{'type':'literal','value':''},'i':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'l':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'n':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'s':{'type':'uri','value':'urn:test:3'},'u':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'}},{'s':{'type':'uri','value':'urn:test:10'}}]}}"
   VALUE-WITHOUT
   s" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?s WHERE { GRAPH <urn:test:values> { ?s t:30 ?v } FILTER(isLiteral(?v) && isNumeric(?v) && !isIRI(?v) && !isURI(?v) && !isBlank(?v)) }"
   s" sparql.isnumeric("
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:4'}}]}}"
   VALUE-WITHOUT
   s" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?s WHERE { GRAPH <urn:test:values> { ?s t:30 ?v } FILTER(DATATYPE(?v) != xsd:string && !(xsd:string = DATATYPE(?v)) && LANG(?v) = '') }"
   s" sparql.datatype("
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:4'}}]}}"
   VALUE-WITHOUT
   s" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?s WHERE { VALUES ?s { t:3 t:10 } OPTIONAL { GRAPH <urn:test:values> { ?s t:30 ?v } } FILTER(isIRI(?v) || !isIRI(?v) || isURI(?v) || !isURI(?v) || isBlank(?v) || !isBlank(?v) || isLiteral(?v) || !isLiteral(?v) || isNumeric(?v) || !isNumeric(?v) || DATATYPE(?v) = xsd:string || DATATYPE(?v) != xsd:string || LANG(?v) = '' || LANG(?v) != '') }"
   s" sparql.isnumeric("
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}}]}}"
   VALUE-WITHOUT
   s" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?s ?v WHERE { VALUES ?s { t:3 t:10 } OPTIONAL { GRAPH <urn:test:values> { ?s t:30 ?v } FILTER(isLiteral(?v) && isNumeric(?v) && !isIRI(?v) && !isURI(?v) && !isBlank(?v)) } }"
   s" sparql.isnumeric("
   s" {'head':{'vars':['s','v']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'v':{'type':'literal','value':'12','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:10'}}]}}"
   VALUE-WITHOUT
   s" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?s ?w WHERE { VALUES ?s { t:3 t:10 } OPTIONAL { GRAPH <urn:test:values> { ?s t:30 ?v } } OPTIONAL { ?s rdfs:label ?w FILTER(isIRI(?v) || !isIRI(?v) || isURI(?v) || !isURI(?v) || isBlank(?v) || !isBlank(?v) || isLiteral(?v) || !isLiteral(?v) || isNumeric(?v) || !isNumeric(?v) || DATATYPE(?v) = xsd:string || DATATYPE(?v) != xsd:string || LANG(?v) = '' || LANG(?v) != '') } }"
   s" sparql.isnumeric("
   s" {'head':{'vars':['s','w']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'w':{'type':'literal','value':'Spindle'}},{'s':{'type':'uri','value':'urn:test:10'}}]}}"
   VALUE-WITHOUT ;

: FILTER-EQUALITIES ( -- )
   \ An equality conjunct becomes the native equality it implies.
   s" SELECT ?l WHERE { ?s rdfs:label ?l FILTER(?s = t:1) }"
   s" t1.v0 = sparql_test.id("
   s" {'head':{'vars':['l']},'results':{'bindings':[{'l':{'type':'literal','value':'Lathe'}}]}}"
   HOLDS
   s" SELECT ?l WHERE { ?s rdfs:label ?l FILTER(t:1 = ?s) }"
   s" t1.id = sparql_test.id(" 1
   s" {'head':{'vars':['l']},'results':{'bindings':[{'l':{'type':'literal','value':'Lathe'}}]}}"
   ON-NODES
   \ A string `=` or IN on a text column lowers to the comparison alone.
   s" SELECT ?s WHERE { ?s rdfs:label ?l FILTER(?l = 'Lathe') }"
   s" t1.label = sparql_test.string(" 1
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}}]}}"
   ON-NODES
   s" SELECT ?s WHERE { ?s rdfs:label ?l FILTER(?l IN ('Lathe', 'Mill')) }"
   s" t1.label = sparql_test.string(" 0
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:2'}}]}}"
   ON-NODES
   \ A native comparison drops a NULL of its column: no null test beside it.
   s" SELECT ?s WHERE { ?s rdfs:label ?l FILTER(?l IN ('Lathe', 'Mill')) }"
   s" label IS NOT NULL" 0
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:2'}}]}}"
   ON-NODES
   s" SELECT ?s ?w WHERE { ?s t:30 ?w FILTER(?w > 100) }"
   s" .v IS NOT NULL" 0
   s" {'head':{'vars':['s','w']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'w':{'type':'literal','value':'1200','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:2'},'w':{'type':'literal','value':'950.5','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}}]}}"
   ON-VALUES
   s" SELECT ?s WHERE { ?s t:30 ?w FILTER(sameTerm(?w, 12)) }"
   s"  AND t1.v = $3::numeric" 1
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}}]}}"
   ON-VALUES
   s" SELECT ?s WHERE { ?s t:30 ?w FILTER(sameTerm(0.25, ?w)) }"
   s"  AND t1.v = sparql_test.number(" 1
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:4'}}]}}"
   ON-VALUES
   s" SELECT ?l WHERE { ?s rdfs:label ?l FILTER(?s IN (t:1, t:2)) }"
   s" sparql_test.id(" 2
   s" {'head':{'vars':['l']},'results':{'bindings':[{'l':{'type':'literal','value':'Lathe'}},{'l':{'type':'literal','value':'Mill'}}]}}"
   ON-NODES
   s" SELECT ?l WHERE { ?s rdfs:label ?l FILTER(STRLEN(?l) < 6 && (?s = t:1 && ?l != 'Mill')) }"
   s"  AND t1.id = sparql_test.id(" 1
   s" {'head':{'vars':['l']},'results':{'bindings':[{'l':{'type':'literal','value':'Lathe'}}]}}"
   ON-NODES
   s" SELECT ?l ?m WHERE { ?s a t:10 ; rdfs:label ?l OPTIONAL { ?s rdfs:label ?m FILTER(?s = t:1) } }"
   s"  AND t2.id = sparql_test.id(" 1
   s" {'head':{'vars':['l','m']},'results':{'bindings':[{'l':{'type':'literal','value':'Lathe'},'m':{'type':'literal','value':'Lathe'}},{'l':{'type':'literal','value':'Mill'}}]}}"
   ON-NODES
   s" SELECT ?l WHERE { ?s rdfs:label ?l OPTIONAL { { SELECT ?s ?k WHERE { ?s a ?k } } } FILTER(?k = t:10) }"
   s" t3.v4 = sparql_test.id(" 1
   s" {'head':{'vars':['l']},'results':{'bindings':[{'l':{'type':'literal','value':'Lathe'}},{'l':{'type':'literal','value':'Mill'}}]}}"
   ON-NODES
   s" SELECT ?l WHERE { ?s rdfs:label ?l FILTER EXISTS { ?s a ?k FILTER(?s = t:1) } }"
   s"  AND t1.id = sparql_test.id(" 1
   s" {'head':{'vars':['l']},'results':{'bindings':[{'l':{'type':'literal','value':'Lathe'}}]}}"
   ON-NODES
   s" SELECT ?k (COUNT(*) AS ?n) WHERE { ?s a ?k } GROUP BY ?k HAVING(?k = t:10)"
   s" t2.v1 = sparql_test.id(" 1
   s" {'head':{'vars':['k','n']},'results':{'bindings':[{'k':{'type':'uri','value':'urn:test:10'},'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   ON-NODES
   \ Dropping a repeated key, or merging calls that differ only in DISTINCT or
   \ the separator, changes these answers.
   s" SELECT (COUNT(?s) AS ?n) (COUNT(?s) AS ?m) WHERE { ?s t:20 ?o } GROUP BY STR(?o) STR(?o) ORDER BY DESC(COUNT(?s)) DESC(COUNT(?s))"
   s" {'head':{'vars':['n','m']},'results':{'bindings':[{'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'},'m':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'},'m':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   ORDERED
   s" SELECT (COUNT(?o) AS ?n) (COUNT(DISTINCT ?o) AS ?d) (STRLEN(GROUP_CONCAT(?o; SEPARATOR=',')) AS ?a) (STRLEN(GROUP_CONCAT(?o; SEPARATOR='||')) AS ?b) WHERE { ?s t:20 ?o }"
   s" {'head':{'vars':['n','d','a','b']},'results':{'bindings':[{'n':{'type':'literal','value':'3','datatype':'http://www.w3.org/2001/XMLSchema#integer'},'d':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'},'a':{'type':'literal','value':'32','datatype':'http://www.w3.org/2001/XMLSchema#integer'},'b':{'type':'literal','value':'34','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   EXPECT
   \ No column holds the constant.
   s" SELECT ?l WHERE { ?s rdfs:label ?l FILTER(?l = 'Lathe'@en) }"
   s" WHERE false" 1
   s" {'head':{'vars':['l']},'results':{'bindings':[]}}"
   ON-NODES
   s" SELECT ?l WHERE { ?s rdfs:label ?l FILTER(?l = t:1) }"
   s" WHERE false" 1
   s" {'head':{'vars':['l']},'results':{'bindings':[]}}"
   ON-NODES
   \ `=` of a number is true of other terms, and a disjunct or a negation
   \ implies no equality.
   s" SELECT ?s WHERE { ?s t:30 ?w FILTER(?w = 12.0) }"
   s" sparql_test.number(" 0
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}}]}}"
   ON-VALUES
   s" SELECT ?s WHERE { ?s t:30 ?w FILTER(?w IN (t:1, 12.0)) }"
   s" sparql_test.number(" 0
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}}]}}"
   ON-VALUES
   s" SELECT ?l WHERE { ?s rdfs:label ?l FILTER(?s = t:1 || ?s = t:2) }"
   s"  t1.id = sparql_test.id(" 0
   s" {'head':{'vars':['l']},'results':{'bindings':[{'l':{'type':'literal','value':'Lathe'}},{'l':{'type':'literal','value':'Mill'}}]}}"
   ON-NODES
   s" SELECT ?l WHERE { ?s a t:10 ; rdfs:label ?l FILTER(?s NOT IN (t:1, t:3)) }"
   s" t1.id = sparql_test.id(" 0
   s" {'head':{'vars':['l']},'results':{'bindings':[{'l':{'type':'literal','value':'Mill'}}]}}"
   ON-NODES
   s" SELECT ?l WHERE { ?s a t:10 ; rdfs:label ?l FILTER(!(?s = t:1)) }"
   s"  t1.id = sparql_test.id(" 0
   s" {'head':{'vars':['l']},'results':{'bindings':[{'l':{'type':'literal','value':'Mill'}}]}}"
   ON-NODES
   s" SELECT ?l WHERE { ?s rdfs:label ?l FILTER(?s IN ()) }"
   s" t1.id = sparql_test.id(" 0
   s" {'head':{'vars':['l']},'results':{'bindings':[]}}"
   ON-NODES ;

: ON-SHARED-IN ( str str ^ARENA:arena -- )
   {: q:str w:str a:^ :}
   q a SHARED-GRAPH-STORE a ANSWER-ON nip $ w a UNQUOTE $ a false SAME? TTRUE ;

\ On SHARED-GRAPH-STORE the query answers the expected document.
: ON-SHARED ( str str -- ) [: ON-SHARED-IN ;] ARENA:WITH ;

: GRAPHS ( -- )
   s" SELECT * WHERE { GRAPH <urn:test:notes> { t:1 rdfs:comment ?c } }"
   s" {'head':{'vars':['c']},'results':{'bindings':[{'c':{'type':'literal','value':'oiled'}}]}}"
   EXPECT
   \ A value computed once meets the digest column; one that errs, no row.
   s" SELECT ?s WHERE { GRAPH <urn:test:notes> { ?s rdfs:comment ?c } FILTER(?c = LCASE('OILED')) }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}}]}}"
   EXPECT
   s" SELECT ?s WHERE { GRAPH <urn:test:notes> { ?s rdfs:comment ?c } FILTER(?c = LCASE('AB')) }"
   s" {'head':{'vars':['s']},'results':{'bindings':[]}}"
   EXPECT
   s" SELECT ?s WHERE { GRAPH <urn:test:notes> { ?s rdfs:comment ?c } FILTER(?c = IF(1/0 > 1, 'oiled', 'worn')) }"
   s" {'head':{'vars':['s']},'results':{'bindings':[]}}"
   EXPECT
   s" SELECT ?g ?c WHERE { GRAPH ?g { t:3 ?p ?c } }"
   s" {'head':{'vars':['g','c']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'},'c':{'type':'literal','value':'worn'}}]}}"
   EXPECT
   s" SELECT ?g ?s ?c WHERE { GRAPH ?g { ?s rdfs:comment ?c } }"
   s" {'head':{'vars':['g','s','c']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'},'s':{'type':'uri','value':'urn:test:1'},'c':{'type':'literal','value':'oiled'}},{'g':{'type':'uri','value':'urn:test:notes'},'s':{'type':'uri','value':'urn:test:3'},'c':{'type':'literal','value':'worn'}}]}}"
   EXPECT
   s" SELECT ?g WHERE { GRAPH ?g { ?s rdfs:label ?l } }"
   s" {'head':{'vars':['g']},'results':{'bindings':[]}}"
   EXPECT
   \ An outer triple binds the subject each graph reads.
   s" SELECT ?g ?s ?p ?o WHERE { ?s a t:10 . GRAPH ?g { ?s ?p ?o } }"
   s" {'head':{'vars':['g','s','p','o']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'},'s':{'type':'uri','value':'urn:test:1'},'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#comment'},'o':{'type':'literal','value':'oiled'}},{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:1'},'p':{'type':'uri','value':'urn:test:23'},'o':{'type':'uri','value':'urn:test:7'}},{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:2'},'p':{'type':'uri','value':'urn:test:23'},'o':{'type':'uri','value':'urn:test:8'}}]}}"
   EXPECT
   s" SELECT ?g ?s ?o WHERE { ?s a t:10 ; rdfs:label ?l GRAPH ?g { ?s ?p ?o FILTER(!BOUND(?l)) } }"
   s" {'head':{'vars':['g','s','o']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'},'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'literal','value':'oiled'}},{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:7'}},{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:2'},'o':{'type':'uri','value':'urn:test:8'}}]}}"
   EXPECT
   s" SELECT ?g ?s WHERE { ?s a t:10 . GRAPH ?g { ?s t:23 ?g } }"
   s" {'head':{'vars':['g','s']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:1'}}]}}"
   EXPECT
   \ A union's branch that is a GRAPH, and a GRAPH whose group is a union,
   \ join the bindings so far by arms and answer as the other spelling.
   s" SELECT ?s ?o WHERE { ?s a t:10 . { ?s t:21 ?o } UNION { GRAPH t:7 { { ?s t:23 ?o } UNION { ?s t:23 ?o } } } UNION { GRAPH <urn:test:notes> { ?s rdfs:comment ?o } } }"
   s" SELECT ?s ?o WHERE { ?s a t:10 . { ?s t:21 ?o } UNION { GRAPH t:7 { ?s t:23 ?o } } UNION { GRAPH t:7 { ?s t:23 ?o } } UNION { GRAPH <urn:test:notes> { ?s rdfs:comment ?o } } }"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:7'}},{'s':{'type':'uri','value':'urn:test:2'},'o':{'type':'uri','value':'urn:test:8'}},{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:7'}},{'s':{'type':'uri','value':'urn:test:2'},'o':{'type':'uri','value':'urn:test:8'}},{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'literal','value':'oiled'}}]}}"
   BOTH-EXPECT
   s" SELECT ?g ?s ?o WHERE { ?s a t:10 . GRAPH ?g { { ?s t:23 ?o } UNION { ?s rdfs:comment ?o } } }"
   s" SELECT ?g ?s ?o WHERE { ?s a t:10 . { GRAPH ?g { ?s t:23 ?o } } UNION { GRAPH ?g { ?s rdfs:comment ?o } } }"
   s" {'head':{'vars':['g','s','o']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:7'}},{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:2'},'o':{'type':'uri','value':'urn:test:8'}},{'g':{'type':'uri','value':'urn:test:notes'},'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'literal','value':'oiled'}}]}}"
   BOTH-EXPECT
   \ Only the second branch's triple names ?g, which meets the graph: t:1 t:23 t:7.
   s" SELECT ?g ?s ?o WHERE { ?s a t:10 . GRAPH ?g { { ?s t:23 ?o } UNION { ?s t:23 ?g } } }"
   s" SELECT ?g ?s ?o WHERE { ?s a t:10 . { GRAPH ?g { ?s t:23 ?o } } UNION { GRAPH ?g { ?s t:23 ?g } } }"
   s" {'head':{'vars':['g','s','o']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:7'}},{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:2'},'o':{'type':'uri','value':'urn:test:8'}},{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:1'}}]}}"
   BOTH-EXPECT
   \ So does a GRAPH of a union one of whose branches the bindings so far
   \ cannot meet, a branch that is a GRAPH of a graph the store lacks, of each
   \ graph or in a GRAPH, and a GRAPH's variable bound twice.
   s" SELECT ?g ?s ?o WHERE { ?s a t:10 . GRAPH ?g { { ?s t:23 ?o } UNION { ?o t:23 ?s } } }"
   s" SELECT ?g ?s ?o WHERE { ?s a t:10 . { GRAPH ?g { ?s t:23 ?o } } UNION { GRAPH ?g { ?o t:23 ?s } } }"
   s" {'head':{'vars':['g','s','o']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:7'}},{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:2'},'o':{'type':'uri','value':'urn:test:8'}}]}}"
   BOTH-EXPECT
   s" SELECT ?s ?o WHERE { ?s a t:10 . { ?s t:21 ?o } UNION { GRAPH t:9 { { ?s t:23 ?o } UNION { ?s t:23 ?x } } } }"
   s" SELECT ?s ?o WHERE { ?s a t:10 . { ?s t:21 ?o } UNION { GRAPH t:9 { ?s t:23 ?o } } UNION { GRAPH t:9 { ?s t:23 ?x } } }"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:2'}}]}}"
   BOTH-EXPECT
   s" SELECT ?g ?s ?o WHERE { ?s a t:10 . { ?s t:21 ?o } UNION { GRAPH ?g { { ?s t:23 ?o } UNION { ?s rdfs:comment ?o } } } }"
   s" SELECT ?g ?s ?o WHERE { ?s a t:10 . { ?s t:21 ?o } UNION { GRAPH ?g { ?s t:23 ?o } } UNION { GRAPH ?g { ?s rdfs:comment ?o } } }"
   s" {'head':{'vars':['g','s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:2'}},{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:7'}},{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:2'},'o':{'type':'uri','value':'urn:test:8'}},{'g':{'type':'uri','value':'urn:test:notes'},'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'literal','value':'oiled'}}]}}"
   BOTH-EXPECT
   s" SELECT ?s ?o WHERE { ?s a t:10 . { ?s t:21 ?o } UNION { GRAPH <urn:test:notes> { GRAPH t:7 { ?s t:23 ?o } } } }"
   s" SELECT ?s ?o WHERE { ?s a t:10 . { ?s t:21 ?o } UNION { GRAPH t:7 { ?s t:23 ?o } } }"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:7'}},{'s':{'type':'uri','value':'urn:test:2'},'o':{'type':'uri','value':'urn:test:8'}}]}}"
   BOTH-EXPECT
   s" SELECT ?g ?h ?s WHERE { ?s a t:10 . GRAPH ?g { GRAPH ?h { ?s t:23 ?h } } }"
   s" SELECT ?g ?h ?s WHERE { ?s a t:10 . GRAPH ?g {} GRAPH ?h { ?s t:23 ?h } }"
   s" {'head':{'vars':['g','h','s']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'},'h':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:1'}},{'g':{'type':'uri','value':'urn:test:7'},'h':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:1'}}]}}"
   BOTH-EXPECT
   s" SELECT ?g ?s ?o WHERE { ?s a t:10 . GRAPH ?g { GRAPH ?g { ?s t:23 ?o } } }"
   s" SELECT ?g ?s ?o WHERE { ?s a t:10 . GRAPH ?g { ?s t:23 ?o } }"
   s" {'head':{'vars':['g','s','o']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:7'}},{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:2'},'o':{'type':'uri','value':'urn:test:8'}}]}}"
   BOTH-EXPECT
   \ A GRAPH nest beside another member answers as its innermost GRAPH joined to
   \ the outer ones' other members, in each outer graph the store has, else none.
   s" SELECT ?s ?o WHERE { ?s a t:10 . { ?s t:21 ?o } UNION { ?s a t:10 . GRAPH <urn:test:notes> { GRAPH t:7 { ?s t:23 ?o } } } }"
   s" SELECT ?s ?o WHERE { ?s a t:10 . { ?s t:21 ?o } UNION { ?s a t:10 . GRAPH t:7 { ?s t:23 ?o } } }"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:7'}},{'s':{'type':'uri','value':'urn:test:2'},'o':{'type':'uri','value':'urn:test:8'}}]}}"
   BOTH-EXPECT
   s" SELECT ?s ?o WHERE { ?s a t:10 . { ?s t:21 ?o } UNION { ?s a t:10 . GRAPH t:7 { GRAPH <urn:test:notes> { ?s t:23 ?o } } } }"
   s" SELECT ?s ?o WHERE { ?s a t:10 . { ?s t:21 ?o } UNION { ?s a t:10 . GRAPH <urn:test:notes> { ?s t:23 ?o } } }"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:2'}}]}}"
   BOTH-EXPECT
   s" SELECT ?s ?o WHERE { ?s a t:10 . { ?s t:21 ?o } UNION { ?s a t:10 . GRAPH t:9 { GRAPH t:7 { ?s t:23 ?o } } } }"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   s" SELECT ?g ?s ?o WHERE { ?s a t:10 . { ?s t:21 ?o } UNION { ?s a t:10 . GRAPH ?g { GRAPH t:7 { ?s t:23 ?o } } } }"
   s" SELECT ?g ?s ?o WHERE { ?s a t:10 . { ?s t:21 ?o } UNION { ?s a t:10 . GRAPH ?g {} GRAPH t:7 { ?s t:23 ?o } } }"
   s" {'head':{'vars':['g','s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:2'}},{'g':{'type':'uri','value':'urn:test:notes'},'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:7'}},{'g':{'type':'uri','value':'urn:test:notes'},'s':{'type':'uri','value':'urn:test:2'},'o':{'type':'uri','value':'urn:test:8'}},{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:7'}},{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:2'},'o':{'type':'uri','value':'urn:test:8'}}]}}"
   BOTH-EXPECT
   s" SELECT ?g ?s ?o WHERE { ?s a t:10 . { ?s t:21 ?o } UNION { ?s a t:10 . GRAPH ?g { ?s t:23 ?x . GRAPH t:7 { ?s t:23 ?o FILTER(?o != t:8) } } } }"
   s" SELECT ?g ?s ?o WHERE { ?s a t:10 . { ?s t:21 ?o } UNION { ?s a t:10 . GRAPH ?g { ?s t:23 ?x } GRAPH t:7 { ?s t:23 ?o FILTER(?o != t:8) } } }"
   s" {'head':{'vars':['g','s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:2'}},{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:7'}}]}}"
   BOTH-EXPECT
   s" SELECT ?s ?o WHERE { ?s a t:10 . { ?s t:21 ?o } UNION { ?s a t:10 . GRAPH <urn:test:notes> { GRAPH t:7 { ?s t:23 ?o } FILTER(?o != t:8) } } }"
   s" SELECT ?s ?o WHERE { ?s a t:10 . { ?s t:21 ?o } UNION { ?s a t:10 . GRAPH t:7 { ?s t:23 ?o } FILTER(?o != t:8) } }"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:7'}}]}}"
   BOTH-EXPECT
   \ The GRAPH's FILTER reads its own ?o.
   s" SELECT ?s ?o WHERE { ?s a t:10 ; rdfs:label ?l { ?s t:21 ?o } UNION { GRAPH t:7 { ?s t:23 ?o FILTER(?o != t:8) } } }"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:7'}}]}}"
   EXPECT
   \ A graph of two sources answers every row of each.
   s" SELECT ?g ?s ?p ?o WHERE { ?s a t:10 . GRAPH ?g { ?s ?p ?o } }"
   s" {'head':{'vars':['g','s','p','o']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'},'s':{'type':'uri','value':'urn:test:1'},'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#comment'},'o':{'type':'literal','value':'oiled'}},{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:1'},'p':{'type':'uri','value':'urn:test:23'},'o':{'type':'uri','value':'urn:test:7'}},{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:2'},'p':{'type':'uri','value':'urn:test:23'},'o':{'type':'uri','value':'urn:test:8'}},{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:1'},'p':{'type':'uri','value':'urn:test:30'},'o':{'type':'literal','value':'1200','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:2'},'p':{'type':'uri','value':'urn:test:30'},'o':{'type':'literal','value':'950.5','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}},{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:1'},'p':{'type':'uri','value':'urn:test:31'},'o':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   ON-SHARED
   \ Its group binding the graph meets it in each source: t:1 t:23 t:7 alone.
   s" SELECT ?g ?s ?p WHERE { ?s a t:10 . GRAPH ?g { ?s ?p ?g } }"
   s" {'head':{'vars':['g','s','p']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:1'},'p':{'type':'uri','value':'urn:test:23'}}]}}"
   ON-SHARED
   \ A GRAPH folded by arms early is joined once, its mark source read once.
   s" SELECT ?v5 ?v3 ?v0 ?v4 ?x WHERE { t:4 t:22 ?v5 . ?v3 a ?v0 . ?v3 t:21 t:2 . ?v4 a ?v0 . ?v5 t:20 ?v4 . GRAPH t:7 { ?v3 t:23 ?x . FILTER(BOUND(?v3)) } }"
   s" sparql_test.mark" 1
   s" {'head':{'vars':['v5','v3','v0','v4','x']},'results':{'bindings':[{'v5':{'type':'uri','value':'urn:test:4'},'v3':{'type':'uri','value':'urn:test:1'},'v0':{'type':'uri','value':'urn:test:10'},'v4':{'type':'uri','value':'urn:test:2'},'x':{'type':'uri','value':'urn:test:7'}}]}}"
   ON-TYPE-EDGES ;

\ GRAPH ?g { P } is P in each named graph, ?g bound after P to that graph.
: NAMED-GRAPHS ( -- )
   s" SELECT * WHERE { GRAPH ?g {} }"
   s" {'head':{'vars':['g']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'}},{'g':{'type':'uri','value':'urn:test:7'}}]}}"
   EXPECT
   s" SELECT * WHERE { GRAPH ?g { FILTER(true) } }"
   s" {'head':{'vars':['g']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'}},{'g':{'type':'uri','value':'urn:test:7'}}]}}"
   EXPECT
   s" SELECT ?g ?c WHERE { GRAPH ?g { GRAPH <urn:test:notes> { t:1 rdfs:comment ?c } } }"
   s" {'head':{'vars':['g','c']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'},'c':{'type':'literal','value':'oiled'}},{'g':{'type':'uri','value':'urn:test:7'},'c':{'type':'literal','value':'oiled'}}]}}"
   EXPECT
   \ The OPTIONAL reads the active graph; its ?g then meets that graph.
   s" SELECT ?g ?s WHERE { GRAPH ?g { ?s ?p ?o OPTIONAL { ?s t:23 ?g } } }"
   s" {'head':{'vars':['g','s']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'},'s':{'type':'uri','value':'urn:test:1'}},{'g':{'type':'uri','value':'urn:test:notes'},'s':{'type':'uri','value':'urn:test:3'}},{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:1'}}]}}"
   EXPECT
   \ The MINUS shares no variable with its left side: it removes nothing.
   s" SELECT ?g ?s WHERE { GRAPH ?g { ?s ?p ?o MINUS { ?x t:23 ?y } } }"
   s" {'head':{'vars':['g','s']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'},'s':{'type':'uri','value':'urn:test:1'}},{'g':{'type':'uri','value':'urn:test:notes'},'s':{'type':'uri','value':'urn:test:3'}},{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:1'}},{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   s" SELECT * WHERE { GRAPH <urn:test:unknown> {} }"
   s" {'head':{'vars':[]},'results':{'bindings':[]}}"
   EXPECT ;

\ A VALUES of graphs a GRAPH of its variable meets reads only the graphs
\ it lists; one with two variables or a typed term stays joined, reading
\ every graph, and answers the same.
: PICKED-GRAPHS ( -- )
   s" SELECT ?g ?s WHERE { VALUES ?g { <urn:test:notes> } GRAPH ?g { ?s ?p ?o } }"
   s" sparql_test.mark" 0
   s" {'head':{'vars':['g','s']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'},'s':{'type':'uri','value':'urn:test:1'}},{'g':{'type':'uri','value':'urn:test:notes'},'s':{'type':'uri','value':'urn:test:3'}}]}}"
   TIMES
   s" SELECT ?g ?s WHERE { GRAPH ?g { ?s ?p ?o } VALUES ?g { <urn:test:notes> <urn:test:none> } }"
   s" sparql_test.mark" 0
   s" {'head':{'vars':['g','s']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'},'s':{'type':'uri','value':'urn:test:1'}},{'g':{'type':'uri','value':'urn:test:notes'},'s':{'type':'uri','value':'urn:test:3'}}]}}"
   TIMES
   s" SELECT ?g ?s WHERE { VALUES ?g { <urn:test:none> } GRAPH ?g { ?s ?p ?o } }"
   s" sparql_test." 0
   s" {'head':{'vars':['g','s']},'results':{'bindings':[]}}"
   TIMES
   s" SELECT ?g ?s WHERE { VALUES (?g ?z) { (<urn:test:notes> UNDEF) } GRAPH ?g { ?s ?p ?o } }"
   s" sparql_test.mark" 1
   s" {'head':{'vars':['g','s']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'},'s':{'type':'uri','value':'urn:test:1'}},{'g':{'type':'uri','value':'urn:test:notes'},'s':{'type':'uri','value':'urn:test:3'}}]}}"
   TIMES
   s" SELECT ?g ?s WHERE { VALUES ?g { <urn:test:notes> 1 } GRAPH ?g { ?s ?p ?o } }"
   s" sparql_test.mark" 1
   s" {'head':{'vars':['g','s']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'},'s':{'type':'uri','value':'urn:test:1'}},{'g':{'type':'uri','value':'urn:test:notes'},'s':{'type':'uri','value':'urn:test:3'}}]}}"
   TIMES
   s" SELECT ?g (COUNT(*) AS ?n) WHERE { VALUES ?g { <urn:test:notes> <urn:test:7> } GRAPH ?g { ?s ?p ?o } } GROUP BY ?g"
   s" FROM (VALUES" 0
   s" {'head':{'vars':['g','n']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'},'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'g':{'type':'uri','value':'urn:test:7'},'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   TIMES
   s" SELECT ?g ?s WHERE { VALUES ?g { <urn:test:notes> <urn:test:7> } VALUES ?g { <urn:test:7> } GRAPH ?g { ?s ?p ?o } }"
   s" {'head':{'vars':['g','s']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:1'}},{'g':{'type':'uri','value':'urn:test:7'},'s':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   s" SELECT ?g ?s ?p ?o WHERE { VALUES ?s { <urn:test:3> } GRAPH ?g { ?s ?p ?o } }"
   s" {'head':{'vars':['g','s','p','o']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'},'s':{'type':'uri','value':'urn:test:3'},'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#comment'},'o':{'type':'literal','value':'worn'}}]}}"
   EXPECT ;

\ A constant an OPTIONAL binds, nested in another or not, is unbound on the
\ rows its group leaves unmatched: written behind a CASE on a column of the
\ group, no lateral.
: GUARDED-CONSTANTS-IN ( ^ARENA:arena -- )
   {: a:^ :}
   s" SELECT ?s ?f ?k ?x ?j WHERE { ?s t:30 ?w OPTIONAL { ?f t:20 ?s BIND(t:9 AS ?k) OPTIONAL { ?f t:22 ?x BIND(t:8 AS ?j) } } }"
   s" 1048576" a ANSWER {: sql:^ doc:^ :}
   sql $ s"  LATERAL (SELECT " STR:CONTAINS? TFALSE
   sql $ s"  IS NOT NULL THEN " STR:COUNT-SUB 2 T=
   doc $ s" {'head':{'vars':['s','f','k','x','j']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'f':{'type':'uri','value':'urn:test:3'},'k':{'type':'uri','value':'urn:test:9'}},{'s':{'type':'uri','value':'urn:test:1'},'f':{'type':'uri','value':'urn:test:5'},'k':{'type':'uri','value':'urn:test:9'}},{'s':{'type':'uri','value':'urn:test:2'},'f':{'type':'uri','value':'urn:test:4'},'k':{'type':'uri','value':'urn:test:9'},'x':{'type':'uri','value':'urn:test:4'},'j':{'type':'uri','value':'urn:test:8'}},{'s':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:4'}}]}}"
   a UNQUOTE $ a false SAME? dup TTRUE 0= if doc $ type cr then
   \ A copy of the nested constant is NULL where it is: read as it is, with
   \ or without a column of the enclosing group to guard it.
   s" SELECT ?s ?f ?x ?z WHERE { ?s t:30 ?w OPTIONAL { ?f t:20 ?s OPTIONAL { ?f t:22 ?x BIND(t:8 AS ?j) } BIND(?j AS ?z) } }"
   s" 1048576" a ANSWER {: sql2:^ doc2:^ :}
   sql2 $ s"  LATERAL (SELECT " STR:CONTAINS? TFALSE
   sql2 $ s"  IS NOT NULL THEN " STR:COUNT-SUB 1 T=
   doc2 $ s" {'head':{'vars':['s','f','x','z']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'f':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:1'},'f':{'type':'uri','value':'urn:test:5'}},{'s':{'type':'uri','value':'urn:test:2'},'f':{'type':'uri','value':'urn:test:4'},'x':{'type':'uri','value':'urn:test:4'},'z':{'type':'uri','value':'urn:test:8'}},{'s':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:4'}}]}}"
   a UNQUOTE $ a false SAME? dup TTRUE 0= if doc2 $ type cr then
   s" SELECT ?s ?x ?z WHERE { ?s t:30 ?w OPTIONAL { OPTIONAL { ?s t:22 ?x BIND(t:8 AS ?j) } BIND(?j AS ?z) } }"
   s" 1048576" a ANSWER {: sql3:^ doc3:^ :}
   sql3 $ s"  LATERAL (SELECT " STR:CONTAINS? TFALSE
   sql3 $ s"  IS NOT NULL THEN " STR:COUNT-SUB 1 T=
   doc3 $ s" {'head':{'vars':['s','x','z']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:4'},'x':{'type':'uri','value':'urn:test:4'},'z':{'type':'uri','value':'urn:test:8'}}]}}"
   a UNQUOTE $ a false SAME? dup TTRUE 0= if doc3 $ type cr then ;

: GUARDED-CONSTANTS ( -- ) [: GUARDED-CONSTANTS-IN ;] ARENA:WITH ;

: OPTIONALS ( -- )
   \ No source matches the OPTIONAL, so the 'Gone' its nested group wrote is
   \ a parameter nothing in the statement reads.
   s" SELECT ?l WHERE { t:1 rdfs:label ?l OPTIONAL { ?s a 'Machine' { ?s rdfs:label 'Gone' OPTIONAL { ?s t:30 ?w } } } }"
   s" {'head':{'vars':['l']},'results':{'bindings':[{'l':{'type':'literal','value':'Lathe'}}]}}"
   EXPECT
   \ Each group's FILTER drops a row by a variable only an outer group binds.
   s" SELECT ?s ?a ?k ?c WHERE { ?s t:20 ?a OPTIONAL { ?s a ?k FILTER(?a != t:2) OPTIONAL { ?k rdfs:label ?c FILTER(?s != t:5) } } }"
   s" {'head':{'vars':['s','a','k','c']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'a':{'type':'uri','value':'urn:test:1'},'k':{'type':'uri','value':'urn:test:11'},'c':{'type':'literal','value':'Part'}},{'s':{'type':'uri','value':'urn:test:4'},'a':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:5'},'a':{'type':'uri','value':'urn:test:1'},'k':{'type':'uri','value':'urn:test:11'}}]}}"
   EXPECT
   \ Both node sources of ?s ?p ?o join the left side in one arm, under the
   \ FILTER, which alone reads ?o: 5 has no literal, so it stays alone.
   s" SELECT ?s ?p WHERE { ?s t:20 t:1 OPTIONAL { ?s ?p ?o FILTER(isLiteral(?o)) } }"
   s" {'head':{'vars':['s','p']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'}},{'s':{'type':'uri','value':'urn:test:3'},'p':{'type':'uri','value':'urn:test:30'}},{'s':{'type':'uri','value':'urn:test:5'}}]}}"
   EXPECT
   \ The nested OPTIONAL's left side is empty: the group is its matches.
   s" SELECT ?s ?b WHERE { ?s a t:11 OPTIONAL { OPTIONAL { ?s t:30 ?b } } }"
   s" {'head':{'vars':['s','b']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'b':{'type':'literal','value':'12','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:4'},'b':{'type':'literal','value':'0.25','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}},{'s':{'type':'uri','value':'urn:test:5'}}]}}"
   EXPECT
   \ The inner ?a meets only the outermost ?a: 5 has no weight, so no row.
   s" SELECT ?a ?x ?c WHERE { ?a a t:11 OPTIONAL { ?x t:21 ?b OPTIONAL { ?a t:30 ?c } } }"
   s" {'head':{'vars':['a','x','c']},'results':{'bindings':[{'a':{'type':'uri','value':'urn:test:3'},'x':{'type':'uri','value':'urn:test:1'},'c':{'type':'literal','value':'12','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'a':{'type':'uri','value':'urn:test:4'},'x':{'type':'uri','value':'urn:test:1'},'c':{'type':'literal','value':'0.25','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}},{'a':{'type':'uri','value':'urn:test:5'}}]}}"
   EXPECT
   \ The second OPTIONAL binds ?w only where the group left it unbound.
   s" SELECT ?s ?m ?n ?w WHERE { ?s a t:11 OPTIONAL { ?s t:20 ?m . ?m t:21 ?n OPTIONAL { ?n t:30 ?w } } OPTIONAL { ?s t:30 ?w } }"
   s" {'head':{'vars':['s','m','n','w']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'m':{'type':'uri','value':'urn:test:1'},'n':{'type':'uri','value':'urn:test:2'},'w':{'type':'literal','value':'950.5','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}},{'s':{'type':'uri','value':'urn:test:4'},'w':{'type':'literal','value':'0.25','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}},{'s':{'type':'uri','value':'urn:test:5'},'m':{'type':'uri','value':'urn:test:1'},'n':{'type':'uri','value':'urn:test:2'},'w':{'type':'literal','value':'950.5','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}}]}}"
   EXPECT
   \ The walks from 3 and 5 end at 1, next to 2: the FILTER drops them.
   s" SELECT ?s ?e WHERE { ?s a t:11 OPTIONAL { ?s t:20+ ?e OPTIONAL { ?e t:21 ?c } FILTER(!BOUND(?c)) } }"
   s" {'head':{'vars':['s','e']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:4'},'e':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:5'}}]}}"
   EXPECT
   s" SELECT ?s ?w WHERE { ?s a t:11 OPTIONAL { ?s t:30 ?w } }"
   s" {'head':{'vars':['s','w']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'w':{'type':'literal','value':'12','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:4'},'w':{'type':'literal','value':'0.25','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}},{'s':{'type':'uri','value':'urn:test:5'}}]}}"
   EXPECT
   \ The FILTER reads ?l, which only the left side binds.
   s" SELECT ?l ?w WHERE { ?s a t:10 ; rdfs:label ?l OPTIONAL { ?s t:30 ?w FILTER(STRSTARTS(?l, 'M')) } }"
   s" {'head':{'vars':['l','w']},'results':{'bindings':[{'l':{'type':'literal','value':'Lathe'}},{'l':{'type':'literal','value':'Mill'},'w':{'type':'literal','value':'950.5','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}}]}}"
   EXPECT
   \ ?m is maybe bound when the second OPTIONAL meets it.
   s" SELECT ?s ?m ?n WHERE { ?s t:30 ?w OPTIONAL { ?s t:20 ?m } OPTIONAL { ?m t:21 ?n } }"
   s" {'head':{'vars':['s','m','n']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'m':{'type':'uri','value':'urn:test:1'},'n':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:2'},'m':{'type':'uri','value':'urn:test:1'},'n':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:3'},'m':{'type':'uri','value':'urn:test:1'},'n':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:4'},'m':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   s" SELECT ?s ?m ?n WHERE { ?s t:30 ?w OPTIONAL { ?s t:20 ?m } ?m t:21 ?n }"
   s" {'head':{'vars':['s','m','n']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'m':{'type':'uri','value':'urn:test:1'},'n':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:2'},'m':{'type':'uri','value':'urn:test:1'},'n':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:3'},'m':{'type':'uri','value':'urn:test:1'},'n':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   \ STR of a variable bound always is always bound where no shape holds
   \ a blank node: the OPTIONAL meets ?k as equal.
   s" SELECT ?s ?l WHERE { ?s t:20 ?o BIND(STR(?o) AS ?k) OPTIONAL { ?x rdfs:label ?l BIND(STR(?x) AS ?k) } }"
   s"  IS NULL OR "
   s" {'head':{'vars':['s','l']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'l':{'type':'literal','value':'Lathe'}},{'s':{'type':'uri','value':'urn:test:4'},'l':{'type':'literal','value':'Mill'}},{'s':{'type':'uri','value':'urn:test:5'},'l':{'type':'literal','value':'Lathe'}}]}}"
   WITHOUT
   \ Where a shape may hold a blank node, whose STR is NULL, it meets ?k as
   \ maybe unbound.
   s" SELECT ?s ?l WHERE { ?s t:20 ?o BIND(STR(?o) AS ?k) OPTIONAL { ?x rdfs:label ?l BIND(STR(?x) AS ?k) } }"
   s"  IS NULL OR "
   s" {'head':{'vars':['s','l']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'l':{'type':'literal','value':'Lathe'}},{'s':{'type':'uri','value':'urn:test:4'},'l':{'type':'literal','value':'Mill'}},{'s':{'type':'uri','value':'urn:test:5'},'l':{'type':'literal','value':'Lathe'}}]}}"
   BLANK
   \ IF(BOUND(?o), ?o, ?s) is always bound: 1 is next to 2, 2 to none.
   s" SELECT ?s ?l WHERE { ?s a t:10 OPTIONAL { ?s t:21 ?o } BIND(IF(BOUND(?o), ?o, ?s) AS ?k) OPTIONAL { ?k rdfs:label ?l } }"
   s"  IS NULL OR "
   s" {'head':{'vars':['s','l']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'l':{'type':'literal','value':'Mill'}},{'s':{'type':'uri','value':'urn:test:2'},'l':{'type':'literal','value':'Mill'}}]}}"
   WITHOUT
   \ A BIND in an OPTIONAL binds only where its group matched: 1 is next to
   \ 2, 2 to none, so 2 leaves ?k unbound whatever the BIND's value.
   s" SELECT ?s ?k WHERE { ?s a t:10 OPTIONAL { ?s t:21 ?o BIND('c' AS ?k) } }"
   s" {'head':{'vars':['s','k']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'k':{'type':'literal','value':'c'}},{'s':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   s" SELECT ?s ?k WHERE { ?s a t:10 OPTIONAL { ?s t:21 ?o BIND(COALESCE(?o, 'c') AS ?k) } }"
   s" {'head':{'vars':['s','k']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'k':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   s" SELECT ?s ?k WHERE { ?s a t:10 OPTIONAL { ?s t:21 ?o BIND(BOUND(?o) AS ?k) } }"
   s" {'head':{'vars':['s','k']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'k':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'}},{'s':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   s" SELECT ?s ?k WHERE { ?s a t:10 OPTIONAL { ?s t:21 ?o BIND(IF(BOUND(?o), ?o, 'c') AS ?k) } }"
   s" {'head':{'vars':['s','k']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'k':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   \ ?k copies ?v before a later triple gives ?v a column: t:11, the store's
   \ constant, which only 11's own label meets, so 1 leaves ?k unbound.
   s" SELECT ?s ?k WHERE { ?s rdfs:label ?l FILTER(?l IN ('Lathe', 'Part')) OPTIONAL { ?s a ?v BIND(?v AS ?k) ?v rdfs:label ?l } }"
   s" sparql_test.node" 3
   s" {'head':{'vars':['s','k']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:11'},'k':{'type':'uri','value':'urn:test:11'}}]}}"
   ON-CONSTANT
   \ And the outer ?v: of 3, 4 and 5 only 4's, 2, is next to none, so 4
   \ leaves ?k unbound.
   s" SELECT ?s WHERE { ?s a t:11 OPTIONAL { ?s t:20 ?v } FILTER EXISTS { ?s a ?c OPTIONAL { ?s a ?c BIND(?v AS ?k) ?v t:21 ?x } FILTER(!BOUND(?k)) } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:4'}}]}}"
   EXPECT
   \ And a copy of that copy: ?k is the outer ?v as well.
   s" SELECT ?s WHERE { ?s a t:11 OPTIONAL { ?s t:20 ?v } FILTER EXISTS { ?s a ?c OPTIONAL { ?s a ?c BIND(?v AS ?j) BIND(?j AS ?k) ?v t:21 ?x } FILTER(!BOUND(?k)) } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:4'}}]}}"
   EXPECT
   \ And an outer ?v of two columns: no ?x is a subject of t:94, so each row
   \ leaves ?k unbound.
   s" SELECT ?s ?v WHERE { ?s t:90 ?v FILTER EXISTS { ?s t:90 ?x OPTIONAL { ?x t:94 ?y BIND(?v AS ?k) } FILTER(!BOUND(?k)) } }"
   s" {'head':{'vars':['s','v']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'v':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:1'},'v':{'type':'literal','value':'5','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:10'},'v':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:10'},'v':{'type':'literal','value':'5','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   SPELLED
   \ A union each of whose branches binds always a variable the left side
   \ binds always: 1 and 3 meet both branches, 4 the first alone, 5 the
   \ second alone, 2 neither.
   s" SELECT ?s ?c ?w ?l WHERE { ?s a ?c FILTER(?c IN (t:10, t:11)) OPTIONAL { { ?s t:30 ?w } UNION { ?c rdfs:label ?l } FILTER(?s != t:2 && (!BOUND(?l) || ?s != t:4)) } }"
   s" {'head':{'vars':['s','c','w','l']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'c':{'type':'uri','value':'urn:test:10'},'w':{'type':'literal','value':'1200','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:1'},'c':{'type':'uri','value':'urn:test:10'},'l':{'type':'literal','value':'Machine'}},{'s':{'type':'uri','value':'urn:test:2'},'c':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:3'},'c':{'type':'uri','value':'urn:test:11'},'w':{'type':'literal','value':'12','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:3'},'c':{'type':'uri','value':'urn:test:11'},'l':{'type':'literal','value':'Part'}},{'s':{'type':'uri','value':'urn:test:4'},'c':{'type':'uri','value':'urn:test:11'},'w':{'type':'literal','value':'0.25','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}},{'s':{'type':'uri','value':'urn:test:5'},'c':{'type':'uri','value':'urn:test:11'},'l':{'type':'literal','value':'Part'}}]}}"
   EXPECT
   \ The same inside an EXISTS, whose left side reads the outer ?s: only 2
   \ meets no branch.
   s" SELECT ?s WHERE { ?s a ?c FILTER(?c IN (t:10, t:11)) FILTER EXISTS { ?s a ?k OPTIONAL { { ?k rdfs:label ?w FILTER(?w = 'Machine') } UNION { ?k rdfs:label ?l FILTER(?l = 'Part') } FILTER(?s != t:2) } FILTER(!BOUND(?w) && !BOUND(?l)) } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   \ ?m, maybe bound on the left, is an IRI as the subject of `a` or from the
   \ BIND, a literal from rdfs:label or t:30; 4 keeps its own ?m in each query.
   s" SELECT ?s ?m WHERE { ?s a t:11 OPTIONAL { ?s t:22 ?m } OPTIONAL { { ?s t:20 ?m . ?m a ?k } UNION { ?s rdfs:label ?m } FILTER(isLiteral(?m)) } }"
   s" {'head':{'vars':['s','m']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'m':{'type':'literal','value':'Spindle'}},{'s':{'type':'uri','value':'urn:test:4'},'m':{'type':'uri','value':'urn:test:4'}},{'s':{'type':'uri','value':'urn:test:5'}}]}}"
   EXPECT
   s" SELECT ?s ?m WHERE { ?s a t:11 OPTIONAL { ?s t:22 ?m } OPTIONAL { { ?s t:30 ?m } UNION { ?s t:20 ?x BIND(t:9 AS ?m) } FILTER(isLiteral(?m)) } }"
   s" {'head':{'vars':['s','m']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'m':{'type':'literal','value':'12','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:4'},'m':{'type':'uri','value':'urn:test:4'}},{'s':{'type':'uri','value':'urn:test:5'}}]}}"
   EXPECT
   s" SELECT ?s ?m WHERE { ?s a t:11 OPTIONAL { ?s t:22 ?m } OPTIONAL { { ?s t:20 ?m . ?m a ?k } UNION { ?s a ?k BIND(t:9 AS ?m) } FILTER(isLiteral(?m)) } }"
   s" {'head':{'vars':['s','m']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:4'},'m':{'type':'uri','value':'urn:test:4'}},{'s':{'type':'uri','value':'urn:test:5'}}]}}"
   EXPECT
   \ The label, one row by node's unique id, joins after the slice: 5 has
   \ none.
   s" SELECT ?l WHERE { ?s t:20 ?o OPTIONAL { ?s rdfs:label ?l } } ORDER BY DESC(?s) LIMIT 2"
   s" {'head':{'vars':['l']},'results':{'bindings':[{},{'l':{'type':'literal','value':'Bolt'}}]}}"
   ORDERED
   \ The FILTER reads ?l before the slice, which takes 5 alone.
   s" SELECT ?s ?l WHERE { ?s t:20 ?o OPTIONAL { ?s rdfs:label ?l } FILTER(!BOUND(?l)) } ORDER BY ?s LIMIT 1"
   s" {'head':{'vars':['s','l']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:5'}}]}}"
   ORDERED
   \ ?s ?p ?w reads several sources, which give 1 more than two rows, so
   \ the slice takes two of 1's.
   s" SELECT ?s WHERE { ?s a t:10 OPTIONAL { ?s ?p ?w } } ORDER BY ?s LIMIT 2"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:1'}}]}}"
   EXPECT ;

: UNIONS ( -- )
   s" SELECT ?a ?b WHERE { { t:1 t:21 ?a } UNION { t:4 t:22 ?b } }"
   s" {'head':{'vars':['a','b']},'results':{'bindings':[{'a':{'type':'uri','value':'urn:test:2'}},{'b':{'type':'uri','value':'urn:test:4'}}]}}"
   EXPECT
   s" SELECT ?x WHERE { { t:1 rdfs:label ?x } UNION { t:1 t:30 ?x } }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'literal','value':'Lathe'}},{'x':{'type':'literal','value':'1200','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   EXPECT
   \ 3 and 5 leave ?o unbound, so each joins every row of the union, which
   \ 4's ?o meets by `=` in the union's own FROM item.
   s" SELECT ?s ?o ?l WHERE { ?s a t:11 OPTIONAL { ?s t:22 ?o } { ?o t:20 ?l } UNION { ?o t:21 ?l } }"
   s"  IS NULL AND ("
   s" {'head':{'vars':['s','o','l']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:4'},'o':{'type':'uri','value':'urn:test:4'},'l':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:3'},'o':{'type':'uri','value':'urn:test:3'},'l':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:3'},'o':{'type':'uri','value':'urn:test:4'},'l':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:3'},'o':{'type':'uri','value':'urn:test:5'},'l':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:3'},'o':{'type':'uri','value':'urn:test:1'},'l':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:5'},'o':{'type':'uri','value':'urn:test:3'},'l':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:5'},'o':{'type':'uri','value':'urn:test:4'},'l':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:5'},'o':{'type':'uri','value':'urn:test:5'},'l':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:5'},'o':{'type':'uri','value':'urn:test:1'},'l':{'type':'uri','value':'urn:test:2'}}]}}"
   HOLDS
   \ Each NULL column's text takes two pieces of the statement; the last
   \ branch writes all three columns as NULLs, the one before it two.
   s" SELECT ?a ?b ?c WHERE { { t:1 rdfs:label ?a, ?b, ?c } UNION { t:2 rdfs:label ?b } UNION { t:5 a t:11 } }"
   s" string(NULL::jsonb), "
   s" {'head':{'vars':['a','b','c']},'results':{'bindings':[{'a':{'type':'literal','value':'Lathe'},'b':{'type':'literal','value':'Lathe'},'c':{'type':'literal','value':'Lathe'}},{'b':{'type':'literal','value':'Mill'}},{}]}}"
   [: LONG-FROM-STORE ;] HOLDS-ON
   \ Joined by arms, its FILTER reading variables the union binds first.
   s" SELECT ?q ?o WHERE { ?p a t:10 . ?p t:21 ?k { ?p ?q ?o } UNION { ?o ?q ?p FILTER(?o != ?q && ?o != t:3) } }"
   s" {'head':{'vars':['q','o']},'results':{'bindings':[{'q':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'},'o':{'type':'literal','value':'Lathe'}},{'q':{'type':'uri','value':'http://www.w3.org/1999/02/22-rdf-syntax-ns#type'},'o':{'type':'uri','value':'urn:test:10'}},{'q':{'type':'uri','value':'urn:test:21'},'o':{'type':'uri','value':'urn:test:2'}},{'q':{'type':'uri','value':'urn:test:30'},'o':{'type':'literal','value':'1200','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'q':{'type':'uri','value':'urn:test:31'},'o':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'q':{'type':'uri','value':'urn:test:20'},'o':{'type':'uri','value':'urn:test:5'}},{'q':{'type':'uri','value':'urn:test:80'},'o':{'type':'uri','value':'urn:test:40'}}]}}"
   EXPECT
   \ A path alternative over two sources of one graph answers as the
   \ written union of its triples.
   s" SELECT ?p ?o WHERE { ?p a t:10 . ?p (t:21|t:30) ?o }"
   s" {'head':{'vars':['p','o']},'results':{'bindings':[{'p':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:2'}},{'p':{'type':'uri','value':'urn:test:1'},'o':{'type':'literal','value':'1200','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'p':{'type':'uri','value':'urn:test:2'},'o':{'type':'literal','value':'950.5','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}}]}}"
   EXPECT
   \ A union that is a union's branch answers as its branches written in its
   \ place, in a GRAPH, whose graph the next branch does not read, in an
   \ OPTIONAL and in a NOT EXISTS.
   s" SELECT ?s ?o WHERE { { ?s t:21 ?o } UNION { GRAPH t:7 { { ?s t:23 ?o } UNION { ?o t:23 ?s } } } UNION { ?s t:20 ?o } }"
   s" SELECT ?s ?o WHERE { { ?s t:21 ?o } UNION { GRAPH t:7 { ?s t:23 ?o } } UNION { GRAPH t:7 { ?o t:23 ?s } } UNION { ?s t:20 ?o } }"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:7'}},{'s':{'type':'uri','value':'urn:test:2'},'o':{'type':'uri','value':'urn:test:8'}},{'s':{'type':'uri','value':'urn:test:7'},'o':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:8'},'o':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:3'},'o':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:4'},'o':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:5'},'o':{'type':'uri','value':'urn:test:1'}}]}}"
   BOTH-EXPECT
   s" SELECT ?s ?o WHERE { ?s a t:10 OPTIONAL { { ?s t:21 ?o } UNION { { ?s t:31 ?o } UNION { ?s t:22 ?o } } } }"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:1'},'o':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   s" SELECT ?s WHERE { ?s t:30 ?w FILTER NOT EXISTS { { ?s t:22 ?o } UNION { { ?s t:31 ?o } UNION { ?s t:20 t:1 } } } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   \ Joined by arms, each BIND meeting the ?k bound so far and STRUUID
   \ giving each row of its branch a value of its own.
   s" SELECT (COUNT(*) AS ?n) (COUNT(DISTINCT ?u) AS ?d) WHERE { ?p a t:10 . ?p t:21 ?k { ?p ?q ?o BIND(?o AS ?k) BIND(STRUUID() AS ?u) } UNION { ?o ?q ?p BIND(t:2 AS ?k) BIND(STRUUID() AS ?u) } }"
   s"  CROSS JOIN (WITH t3 AS MATERIALIZED ("
   s" {'head':{'vars':['n','d']},'results':{'bindings':[{'n':{'type':'literal','value':'4','datatype':'http://www.w3.org/2001/XMLSchema#integer'},'d':{'type':'literal','value':'4','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   HOLDS
   \ ?k, bound always before the union, meets the Mill branch's kind by `=`
   \ in its WHERE; the Spindle branch, ?k unbound, removes 3, of another kind.
   s" SELECT ?m WHERE { ?m rdfs:label ?l FILTER NOT EXISTS { ?m a ?k . { ?s a ?k ; rdfs:label 'Mill' FILTER(?s != ?m) } UNION { ?s rdfs:label 'Spindle' FILTER(?s = ?m) } } }"
   s" t2.kind = t4.kind UNION ALL " 1
   s" {'head':{'vars':['m']},'results':{'bindings':[{'m':{'type':'uri','value':'urn:test:2'}},{'m':{'type':'uri','value':'urn:test:4'}},{'m':{'type':'uri','value':'urn:test:10'}},{'m':{'type':'uri','value':'urn:test:11'}},{'m':{'type':'uri','value':'urn:test:20'}},{'m':{'type':'uri','value':'urn:test:30'}},{'m':{'type':'uri','value':'urn:test:40'}},{'m':{'type':'uri','value':'urn:test:41'}},{'m':{'type':'uri','value':'urn:test:42'}},{'m':{'type':'uri','value':'urn:test:43'}}]}}"
   ON-NODES
   \ A branch binding ?k maybe, through a union of its own, meets it by `IS
   \ NULL OR` in its WHERE: its Bolt row, ?k unbound, removes 1-3 and 40-43.
   s" SELECT ?m WHERE { ?m rdfs:label ?l FILTER NOT EXISTS { ?m a ?k . { { ?s a ?k ; rdfs:label 'Mill' } UNION { ?s rdfs:label 'Bolt' } FILTER(?s != ?m) } UNION { ?s rdfs:label 'Spindle' FILTER(?s = ?m) } } }"
   s" (t4.v2 IS NULL OR t4.v2 = t6.kind) UNION ALL " 1
   s" {'head':{'vars':['m']},'results':{'bindings':[{'m':{'type':'uri','value':'urn:test:4'}},{'m':{'type':'uri','value':'urn:test:10'}},{'m':{'type':'uri','value':'urn:test:11'}},{'m':{'type':'uri','value':'urn:test:20'}},{'m':{'type':'uri','value':'urn:test:30'}}]}}"
   ON-NODES
   \ A row-free union is pushed too: ?k meets the joined branch's kind by `=`
   \ in the lateral, the Spindle branch, ?k unbound, a CTE read last in it.
   s" SELECT ?m ?s WHERE { VALUES ?m { t:1 t:4 } ?m a ?k { ?s a ?k . ?k rdfs:label ?n } UNION { ?s rdfs:label 'Spindle' OPTIONAL { ?s a ?c } } }"
   s"  UNION ALL SELECT * FROM t5) AS t6 " 1
   s" {'head':{'vars':['m','s']},'results':{'bindings':[{'m':{'type':'uri','value':'urn:test:1'},'s':{'type':'uri','value':'urn:test:1'}},{'m':{'type':'uri','value':'urn:test:1'},'s':{'type':'uri','value':'urn:test:2'}},{'m':{'type':'uri','value':'urn:test:4'},'s':{'type':'uri','value':'urn:test:3'}},{'m':{'type':'uri','value':'urn:test:4'},'s':{'type':'uri','value':'urn:test:4'}},{'m':{'type':'uri','value':'urn:test:4'},'s':{'type':'uri','value':'urn:test:5'}},{'m':{'type':'uri','value':'urn:test:1'},'s':{'type':'uri','value':'urn:test:3'}},{'m':{'type':'uri','value':'urn:test:4'},'s':{'type':'uri','value':'urn:test:3'}}]}}"
   ON-NODES ;

: SETTING ( str ^ARENA:arena -- )
   {: sql:str a:^ :}
   a TEXT-VEC {: out:^ :} sql out RUN TFALSE out VEC:COUNT 0 T= ;

\ The store's description with its node kinds, its typed objects and
\ sparql_test.event's instants as t:89's objects, a root of their own.
: EVENT-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(s,'{sources}',jsonb_build_array(s#>'{sources,1}',s#>'{sources,7}','{\"from\":\"sparql_test.event\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id\",\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:test:89\"}},\"o\":{\"col\":\"at\",\"shape\":\"instant\",\"indexed\":true}}'::jsonb))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ EVENT-STORE whose number shape states no `type`.
: UNTYPED-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select (jsonb_set(s,'{sources}',jsonb_build_array(s#>'{sources,1}',s#>'{sources,7}','{\"from\":\"sparql_test.event\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id\",\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:test:89\"}},\"o\":{\"col\":\"at\",\"shape\":\"instant\",\"indexed\":true}}'::jsonb)) #- '{shapes,number,type}')::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ The typed objects, t:80, beside held's statements of t:84, a number or a
\ text.
: HELD-TYPED-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(s,'{sources}',jsonb_build_array(s#>'{sources,7}','{\"from\":\"sparql_test.held\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"thing\",\"indexed\":true},\"p\":{\"col\":\"p\",\"shape\":\"id\",\"indexed\":true},\"o\":{\"cols\":[{\"col\":\"o_num\",\"shape\":\"number\",\"indexed\":true},{\"col\":\"o_text\",\"shape\":\"string\",\"indexed\":true}]}}'::jsonb))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ On the store the quotation describes the query answers the expected
\ document and its statement names t where named, else not.
: EVENT-HOLDS-IN ( str str bool str [ ^ARENA:arena -- ^texts ] ^ARENA:arena
      -- )
   dup >r swap execute r>
   {: q:str t:str named:bool w:str store:^ a:^ :}
   q store a ANSWER-ON {: sql:^ doc:^ :}
   sql $ t STR:CONTAINS? named xor TFALSE
   doc $ w a UNQUOTE $ a false SAME? TTRUE ;

: EVENT-HOLDS ( str str bool str [ ^ARENA:arena -- ^texts ] -- )
   [: EVENT-HOLDS-IN ;] ARENA:WITH ;

\ With the typed source's numbers of a domain over numeric, PostgreSQL
\ flattens q's UNION ALL on the store the quotation describes: no branch
\ is a `*SELECT* n` scan.
: DOMAIN-PLAN-IN ( str [ ^ARENA:arena -- ^texts ] ^ARENA:arena -- )
   dup >r swap execute r>
   {: q:str store:^ a:^ :}
   s" begin" a SETTING
   s" create domain sparql_test.amount as numeric" a SETTING
   s" alter table sparql_test.typed alter column o_num type sparql_test.amount"
   a SETTING
   s" COSTS OFF" q store a PLAN-ON {: plan:^ :}
   plan $ s\" \"Node Type\": \"Append\"" STR:CONTAINS? TTRUE
   plan $ s" *SELECT*" STR:CONTAINS? TFALSE
   s" rollback" a SETTING ;

: SPREAD-MEETS ( -- )
   \ A native of a root of its own meets a spread of other roots in a spread:
   \ the typed objects' three parts, then the instant's, by root.
   s" SELECT ?v WHERE { { t:2 t:89 ?v } UNION { ?s t:80 ?v } }"
   s"  AS v0_3" true
   s" {'head':{'vars':['v']},'results':{'bindings':[{'v':{'type':'literal','value':'2020-06-01T12:00:00Z','datatype':'http://www.w3.org/2001/XMLSchema#dateTime'}},{'v':{'type':'uri','value':'urn:test:1'}},{'v':{'type':'literal','value':'a'}},{'v':{'type':'literal','value':'0.25','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}},{'v':{'type':'uri','value':'urn:test:10'}}]}}"
   [: EVENT-STORE ;] EVENT-HOLDS
   \ Its parts' types are all stated, so each part's value is cast; where the
   \ number shape states none, the column is a term.
   s" SELECT ?v WHERE { { t:2 t:89 ?v } UNION { ?s t:80 ?v } }"
   s" )::timestamptz" true
   s" {'head':{'vars':['v']},'results':{'bindings':[{'v':{'type':'literal','value':'2020-06-01T12:00:00Z','datatype':'http://www.w3.org/2001/XMLSchema#dateTime'}},{'v':{'type':'uri','value':'urn:test:1'}},{'v':{'type':'literal','value':'a'}},{'v':{'type':'literal','value':'0.25','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}},{'v':{'type':'uri','value':'urn:test:10'}}]}}"
   [: EVENT-STORE ;] EVENT-HOLDS
   s" SELECT ?v WHERE { { t:2 t:89 ?v } UNION { ?s t:80 ?v } }"
   s"  AS v0_" false
   s" {'head':{'vars':['v']},'results':{'bindings':[{'v':{'type':'literal','value':'2020-06-01T12:00:00Z','datatype':'http://www.w3.org/2001/XMLSchema#dateTime'}},{'v':{'type':'uri','value':'urn:test:1'}},{'v':{'type':'literal','value':'a'}},{'v':{'type':'literal','value':'0.25','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}},{'v':{'type':'uri','value':'urn:test:10'}}]}}"
   [: UNTYPED-STORE ;] EVENT-HOLDS
   \ The same where the spread comes first and the native meets it.
   s" SELECT ?v WHERE { { ?s t:80 ?v } UNION { t:2 t:89 ?v } }"
   s"  AS v1_" true
   s" {'head':{'vars':['v']},'results':{'bindings':[{'v':{'type':'literal','value':'2020-06-01T12:00:00Z','datatype':'http://www.w3.org/2001/XMLSchema#dateTime'}},{'v':{'type':'uri','value':'urn:test:1'}},{'v':{'type':'literal','value':'a'}},{'v':{'type':'literal','value':'0.25','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}},{'v':{'type':'uri','value':'urn:test:10'}}]}}"
   [: EVENT-STORE ;] EVENT-HOLDS
   s" SELECT ?v WHERE { { ?s t:80 ?v } UNION { t:2 t:89 ?v } }"
   s"  AS v1_" false
   s" {'head':{'vars':['v']},'results':{'bindings':[{'v':{'type':'literal','value':'2020-06-01T12:00:00Z','datatype':'http://www.w3.org/2001/XMLSchema#dateTime'}},{'v':{'type':'uri','value':'urn:test:1'}},{'v':{'type':'literal','value':'a'}},{'v':{'type':'literal','value':'0.25','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}},{'v':{'type':'uri','value':'urn:test:10'}}]}}"
   [: UNTYPED-STORE ;] EVENT-HOLDS
   \ A branch binding none before the spread leaves the column a term.
   s" SELECT ?v WHERE { { t:2 t:89 ?v } UNION { t:5 a t:11 } UNION { ?s t:80 ?v } }"
   s"  AS v0_" false
   s" {'head':{'vars':['v']},'results':{'bindings':[{'v':{'type':'literal','value':'2020-06-01T12:00:00Z','datatype':'http://www.w3.org/2001/XMLSchema#dateTime'}},{},{'v':{'type':'uri','value':'urn:test:1'}},{'v':{'type':'literal','value':'a'}},{'v':{'type':'literal','value':'0.25','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}},{'v':{'type':'uri','value':'urn:test:10'}}]}}"
   [: EVENT-STORE ;] EVENT-HOLDS
   \ t:84's spread meets t:80's, of other roots, in a spread of the roots of
   \ both: t:80's id, then number and text.
   s" SELECT ?v WHERE { { ?s t:84 ?v } UNION { ?s t:80 ?v } }"
   s" NULL::bigint AS v1_0" true
   s" {'head':{'vars':['v']},'results':{'bindings':[{'v':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'v':{'type':'literal','value':'d'}},{'v':{'type':'uri','value':'urn:test:1'}},{'v':{'type':'literal','value':'a'}},{'v':{'type':'literal','value':'0.25','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}},{'v':{'type':'uri','value':'urn:test:10'}}]}}"
   [: HELD-TYPED-STORE ;] EVENT-HOLDS
   \ t:80's branch, a union of its two sources, lists its parts in the
   \ order t:84's branch begins, so PostgreSQL flattens it.
   s" SELECT ?v WHERE { { ?s t:84 ?v } UNION { ?s t:80 ?v } }"
   [: HELD-TYPED-STORE ;] [: DOMAIN-PLAN-IN ;] ARENA:WITH
   \ The parts' types differ from the typed source's numbers, of a domain.
   s" SELECT ?v WHERE { { t:2 t:89 ?v } UNION { ?s t:80 ?v } }"
   [: EVENT-STORE ;] [: DOMAIN-PLAN-IN ;] ARENA:WITH
   \ A sub-select's cast parts meet a spread of the same roots, whose parts
   \ are then cast too.
   s" SELECT ?v WHERE { { ?s t:80 ?v } UNION { SELECT ?s ?v WHERE { { ?s t:80 ?v } UNION { ?s a ?v } } } }"
   [: EVENT-STORE ;] [: DOMAIN-PLAN-IN ;] ARENA:WITH
   s" SELECT ?v WHERE { { ?s t:80 ?v } UNION { SELECT ?s ?v WHERE { { ?s t:80 ?v } UNION { ?s a ?v } } } }"
   s" )::numeric AS v1_1" true
   s" {'head':{'vars':['v']},'results':{'bindings':[{'v':{'type':'uri','value':'urn:test:1'}},{'v':{'type':'literal','value':'a'}},{'v':{'type':'literal','value':'0.25','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}},{'v':{'type':'uri','value':'urn:test:10'}},{'v':{'type':'uri','value':'urn:test:1'}},{'v':{'type':'literal','value':'a'}},{'v':{'type':'literal','value':'0.25','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}},{'v':{'type':'uri','value':'urn:test:10'}},{'v':{'type':'uri','value':'urn:test:10'}},{'v':{'type':'uri','value':'urn:test:10'}},{'v':{'type':'uri','value':'urn:test:11'}},{'v':{'type':'uri','value':'urn:test:11'}},{'v':{'type':'uri','value':'urn:test:11'}},{'v':{'type':'uri','value':'urn:test:12'}},{'v':{'type':'uri','value':'urn:test:12'}},{'v':{'type':'uri','value':'urn:test:12'}},{'v':{'type':'uri','value':'urn:test:12'}}]}}"
   [: EVENT-STORE ;] EVENT-HOLDS
   \ The same where the sub-select is the union's first branch.
   s" SELECT ?v WHERE { { SELECT ?s ?v WHERE { { ?s t:80 ?v } UNION { ?s a ?v } } } UNION { ?s t:80 ?v } }"
   [: EVENT-STORE ;] [: DOMAIN-PLAN-IN ;] ARENA:WITH
   s" SELECT ?v WHERE { { SELECT ?s ?v WHERE { { ?s t:80 ?v } UNION { ?s a ?v } } } UNION { ?s t:80 ?v } }"
   s" )::numeric AS v3_1" true
   s" {'head':{'vars':['v']},'results':{'bindings':[{'v':{'type':'uri','value':'urn:test:1'}},{'v':{'type':'literal','value':'a'}},{'v':{'type':'literal','value':'0.25','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}},{'v':{'type':'uri','value':'urn:test:10'}},{'v':{'type':'uri','value':'urn:test:10'}},{'v':{'type':'uri','value':'urn:test:10'}},{'v':{'type':'uri','value':'urn:test:11'}},{'v':{'type':'uri','value':'urn:test:11'}},{'v':{'type':'uri','value':'urn:test:11'}},{'v':{'type':'uri','value':'urn:test:12'}},{'v':{'type':'uri','value':'urn:test:12'}},{'v':{'type':'uri','value':'urn:test:12'}},{'v':{'type':'uri','value':'urn:test:12'}},{'v':{'type':'uri','value':'urn:test:1'}},{'v':{'type':'literal','value':'a'}},{'v':{'type':'literal','value':'0.25','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}},{'v':{'type':'uri','value':'urn:test:10'}}]}}"
   [: EVENT-STORE ;] EVENT-HOLDS ;

: MINUSES ( -- )
   s" SELECT ?s WHERE { ?s a t:11 MINUS { ?s t:30 ?w } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:5'}}]}}"
   EXPECT
   \ No shared variable: MINUS removes nothing.
   s" SELECT ?s WHERE { ?s a t:10 MINUS { ?x t:21 ?y } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   \ t:4's weight meets 42's typed object, whose number part is the only one
   \ not NULL.
   s" SELECT ?m WHERE { VALUES ?m { t:1 t:2 t:3 t:4 } MINUS { ?m t:30 ?v FILTER EXISTS { ?x t:80 ?v } } }"
   s" {'head':{'vars':['m']},'results':{'bindings':[{'m':{'type':'uri','value':'urn:test:1'}},{'m':{'type':'uri','value':'urn:test:2'}},{'m':{'type':'uri','value':'urn:test:3'}}]}}"
   EXPECT ;

: FILTER-EXISTS ( -- )
   s" SELECT ?s WHERE { ?s a t:11 FILTER EXISTS { ?s t:20 t:1 } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:5'}}]}}"
   EXPECT
   s" SELECT ?s WHERE { ?s a t:11 FILTER NOT EXISTS { ?s t:20 t:1 } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:4'}}]}}"
   EXPECT
   \ The group reads the outer ?n at two slots, which meet each other.
   s" SELECT ?n WHERE { VALUES ?n { t:1 t:2 t:3 t:4 } FILTER NOT EXISTS { ?h t:20 ?n . ?n a t:10 } }"
   s" {'head':{'vars':['n']},'results':{'bindings':[{'n':{'type':'uri','value':'urn:test:3'}},{'n':{'type':'uri','value':'urn:test:4'}}]}}"
   EXPECT
   s" SELECT ?n WHERE { VALUES ?n { t:1 t:2 t:3 t:4 } FILTER EXISTS { ?h t:20 ?n . ?n a t:10 } }"
   s" {'head':{'vars':['n']},'results':{'bindings':[{'n':{'type':'uri','value':'urn:test:1'}},{'n':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   \ The nested EXISTS reads, through the lateral, ?x of the outer OPTIONAL
   \ where it binds, else the level's: t:1's t:2 and t:4's have no t:21.
   s" SELECT ?s ?x WHERE { ?s t:30 ?w OPTIONAL { ?s t:20 ?x } FILTER EXISTS { ?s a ?k OPTIONAL { ?s t:21 ?x } FILTER EXISTS { ?x t:21 ?z } } }"
   s"  CROSS JOIN LATERAL (SELECT COALESCE("
   s" {'head':{'vars':['s','x']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:3'},'x':{'type':'uri','value':'urn:test:1'}}]}}"
   HOLDS ;

\ The query answers the expected document on EDGE-ONLY-STORE.
: EXPECT-EDGES ( str str ^ARENA:arena -- )
   {: q:str w:str a:^ :}
   q a EDGE-ONLY-STORE a ANSWER-ON {: sql:^ doc:^ :}
   doc $ w a UNQUOTE $ a false SAME? TTRUE ;

\ A group a kept EXISTS looks up by ?m answers as one joined, where ?m is
\ read under a MINUS, in an OPTIONAL, a nested group's FILTER or a BIND.
: JOINED-READS ( -- )
   s" SELECT ?o0 WHERE { ?o0 t:20 ?w FILTER (EXISTS { ?o0 t:22 ?m . { ?m t:20 ?x MINUS { ?m t:22 ?y } } } || ?o0 = t:3) }"
   s" {'head':{'vars':['o0']},'results':{'bindings':[{'o0':{'type':'uri','value':'urn:test:3'}}]}}"
   [: EXPECT-EDGES ;] ARENA:WITH
   s" SELECT ?o0 WHERE { ?o0 t:20 ?w FILTER (EXISTS { ?o0 t:20 ?m . { ?k t:25 ?x OPTIONAL { ?x t:25 ?m } ?m t:21 ?z } } || ?o0 = t:4) }"
   s" {'head':{'vars':['o0']},'results':{'bindings':[{'o0':{'type':'uri','value':'urn:test:4'}}]}}"
   [: EXPECT-EDGES ;] ARENA:WITH
   s" SELECT ?o0 WHERE { ?o0 t:20 ?w FILTER (EXISTS { ?o0 t:22 ?m OPTIONAL { ?m t:20 ?x MINUS { ?m t:22 ?y } } FILTER (!bound(?x)) } || ?o0 = t:3) }"
   s" {'head':{'vars':['o0']},'results':{'bindings':[{'o0':{'type':'uri','value':'urn:test:3'}},{'o0':{'type':'uri','value':'urn:test:4'}}]}}"
   [: EXPECT-EDGES ;] ARENA:WITH
   s" SELECT ?o0 WHERE { ?o0 t:25 ?w FILTER (EXISTS { ?o0 t:25 ?m . { ?m t:25 ?x . { ?x t:25 ?y FILTER (?m != t:9) } FILTER (?y != t:9) } } || ?o0 = t:50) }"
   s" {'head':{'vars':['o0']},'results':{'bindings':[{'o0':{'type':'uri','value':'urn:test:50'}}]}}"
   [: EXPECT-EDGES ;] ARENA:WITH
   s" SELECT ?o0 WHERE { ?o0 t:20 ?w FILTER (EXISTS { ?o0 t:20 ?m . { BIND(?m AS ?c) ?m t:21 ?x FILTER (bound(?c)) } } || ?o0 = t:4) }"
   s" {'head':{'vars':['o0']},'results':{'bindings':[{'o0':{'type':'uri','value':'urn:test:4'}}]}}"
   [: EXPECT-EDGES ;] ARENA:WITH
   s" SELECT ?o0 WHERE { ?o0 t:20 ?w FILTER (EXISTS { ?o0 t:20 ?m OPTIONAL { ?k t:25 ?x OPTIONAL { ?x t:25 ?m } ?m t:21 ?z } FILTER (!bound(?z)) } || ?o0 = t:4) }"
   s" {'head':{'vars':['o0']},'results':{'bindings':[{'o0':{'type':'uri','value':'urn:test:3'}},{'o0':{'type':'uri','value':'urn:test:4'}},{'o0':{'type':'uri','value':'urn:test:5'}}]}}"
   [: EXPECT-EDGES ;] ARENA:WITH ;

\ An OPTIONAL a kept EXISTS looks up by ?w meets a side naming ?z, which the
\ scope binds maybe, for its FILTER: t:51's and t:52's ?z fail it.
: SIDE-LOOKUP ( -- )
   s" SELECT ?s WHERE { ?s t:25 ?o FILTER (EXISTS { ?o t:25 ?w OPTIONAL { ?w t:26 ?z } OPTIONAL { ?w t:21 ?z } OPTIONAL { ?w t:25 ?v . ?v t:25 ?y OPTIONAL { ?y t:25 ?z } FILTER (?z != t:50 && ?z != t:51) } FILTER (bound(?v) && bound(?z)) } || ?s = t:3) }"
   s" .* FROM ((SELECT "
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:50'}}]}}"
   [: EDGE-ONLY-STORE ;] HOLDS-ON
   \ Gating on ?y: 51's is unbound, 50's equal, 52's unequal and kept out.
   s" SELECT ?s WHERE { ?s t:25 ?o FILTER (EXISTS { ?o t:25 ?w OPTIONAL { ?w t:26 ?z } OPTIONAL { ?w t:21 ?z } OPTIONAL { ?y t:25 ?w FILTER (?y = t:51) } OPTIONAL { ?w t:25 ?y FILTER (?y = t:52) } OPTIONAL { ?w t:25 ?v . ?v t:25 ?y . { ?y t:25 ?z } UNION { ?y t:26 ?x } FILTER (?z != t:3 && ?z != t:4) } FILTER (bound(?v)) } || ?s = t:3) }"
   s" .* FROM ((SELECT "
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:50'}},{'s':{'type':'uri','value':'urn:test:51'}}]}}"
   [: EDGE-ONLY-STORE ;] HOLDS-ON ;

\ On the node sources, an EXISTS or NOT EXISTS whose triple meets maybe
\ bound outer values splits by the first a row binds; rows bind each, both
\ or none, where it holds and where not. A meet in an ON or a derived table
\ does not split.
: MAYBE-MEETS ( -- )
   s" SELECT ?y ?m WHERE { VALUES (?y ?m) { (t:10 'Lathe') (t:10 'Bolt') (t:11 UNDEF) (t:13 UNDEF) (UNDEF 'Bolt') (UNDEF 'Machine') (UNDEF UNDEF) } FILTER EXISTS { ?w a ?y ; rdfs:label ?m } }"
   s" IS NOT NULL THEN EXISTS (" 2
   s" {'head':{'vars':['y','m']},'results':{'bindings':[{'y':{'type':'uri','value':'urn:test:10'},'m':{'type':'literal','value':'Lathe'}},{'y':{'type':'uri','value':'urn:test:11'}},{'m':{'type':'literal','value':'Bolt'}},{}]}}"
   ON-NODES
   s" SELECT ?y ?m WHERE { VALUES (?y ?m) { (t:10 'Lathe') (t:10 'Bolt') (t:11 UNDEF) (t:13 UNDEF) (UNDEF 'Bolt') (UNDEF 'Machine') (UNDEF UNDEF) } FILTER NOT EXISTS { ?w a ?y ; rdfs:label ?m } }"
   s" IS NOT NULL THEN EXISTS (" 2
   s" {'head':{'vars':['y','m']},'results':{'bindings':[{'y':{'type':'uri','value':'urn:test:10'},'m':{'type':'literal','value':'Bolt'}},{'y':{'type':'uri','value':'urn:test:13'}},{'m':{'type':'literal','value':'Machine'}}]}}"
   ON-NODES
   \ One outer variable met twice: 11 and the unbound row meet Bolt's kind.
   s" SELECT ?y WHERE { VALUES ?y { t:10 t:11 t:13 UNDEF } FILTER EXISTS { ?w a ?y . ?v a ?y ; rdfs:label 'Bolt' } }"
   s" IS NOT NULL THEN EXISTS (" 1
   s" {'head':{'vars':['y']},'results':{'bindings':[{'y':{'type':'uri','value':'urn:test:11'}},{}]}}"
   ON-NODES
   s" SELECT ?y WHERE { VALUES ?y { t:10 t:11 t:13 UNDEF } FILTER NOT EXISTS { ?w a ?y . ?v a ?y ; rdfs:label 'Bolt' } }"
   s" IS NOT NULL THEN EXISTS (" 1
   s" {'head':{'vars':['y']},'results':{'bindings':[{'y':{'type':'uri','value':'urn:test:10'}},{'y':{'type':'uri','value':'urn:test:13'}}]}}"
   ON-NODES
   \ A value two OPTIONALs bind, 10 or 12, merged outside the EXISTS.
   s" SELECT ?x ?y WHERE { ?x rdfs:label ?l OPTIONAL { ?x a ?y FILTER(?y = t:10) } OPTIONAL { ?x a ?y FILTER(?y = t:12) } FILTER EXISTS { ?w a ?y ; rdfs:label 'b' } }"
   s" IS NOT NULL THEN EXISTS (" 1
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:3'}},{'x':{'type':'uri','value':'urn:test:4'}},{'x':{'type':'uri','value':'urn:test:10'}},{'x':{'type':'uri','value':'urn:test:11'}},{'x':{'type':'uri','value':'urn:test:20'}},{'x':{'type':'uri','value':'urn:test:30'}},{'x':{'type':'uri','value':'urn:test:40'},'y':{'type':'uri','value':'urn:test:12'}},{'x':{'type':'uri','value':'urn:test:41'},'y':{'type':'uri','value':'urn:test:12'}},{'x':{'type':'uri','value':'urn:test:42'},'y':{'type':'uri','value':'urn:test:12'}},{'x':{'type':'uri','value':'urn:test:43'},'y':{'type':'uri','value':'urn:test:12'}}]}}"
   ON-NODES
   s" SELECT ?x ?y WHERE { ?x rdfs:label ?l OPTIONAL { ?x a ?y FILTER(?y = t:10) } OPTIONAL { ?x a ?y FILTER(?y = t:12) } FILTER NOT EXISTS { ?w a ?y ; rdfs:label 'b' } }"
   s" IS NOT NULL THEN EXISTS (" 1
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'},'y':{'type':'uri','value':'urn:test:10'}},{'x':{'type':'uri','value':'urn:test:2'},'y':{'type':'uri','value':'urn:test:10'}}]}}"
   ON-NODES
   \ An EXISTS nested in an EXISTS meets the outermost ?y: Mill is of 10.
   s" SELECT ?x ?y WHERE { ?x rdfs:label ?l OPTIONAL { ?x a ?y } FILTER EXISTS { ?v rdfs:label 'Bolt' FILTER EXISTS { ?w a ?y ; rdfs:label 'Mill' } } }"
   s" IS NOT NULL THEN EXISTS (" 1
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'},'y':{'type':'uri','value':'urn:test:10'}},{'x':{'type':'uri','value':'urn:test:2'},'y':{'type':'uri','value':'urn:test:10'}},{'x':{'type':'uri','value':'urn:test:10'}},{'x':{'type':'uri','value':'urn:test:11'}},{'x':{'type':'uri','value':'urn:test:20'}},{'x':{'type':'uri','value':'urn:test:30'}}]}}"
   ON-NODES
   s" SELECT ?x ?y WHERE { ?x rdfs:label ?l OPTIONAL { ?x a ?y } FILTER EXISTS { ?v rdfs:label 'Bolt' FILTER NOT EXISTS { ?w a ?y ; rdfs:label 'Mill' } } }"
   s" IS NOT NULL THEN EXISTS (" 1
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:3'},'y':{'type':'uri','value':'urn:test:11'}},{'x':{'type':'uri','value':'urn:test:4'},'y':{'type':'uri','value':'urn:test:11'}},{'x':{'type':'uri','value':'urn:test:40'},'y':{'type':'uri','value':'urn:test:12'}},{'x':{'type':'uri','value':'urn:test:41'},'y':{'type':'uri','value':'urn:test:12'}},{'x':{'type':'uri','value':'urn:test:42'},'y':{'type':'uri','value':'urn:test:12'}},{'x':{'type':'uri','value':'urn:test:43'},'y':{'type':'uri','value':'urn:test:12'}}]}}"
   ON-NODES
   \ A meet in an OPTIONAL's ON inside the EXISTS stays as it is.
   s" SELECT ?x ?y WHERE { ?x rdfs:label ?l OPTIONAL { ?x a ?y } FILTER EXISTS { ?v rdfs:label 'Bolt' OPTIONAL { ?w a ?y ; rdfs:label 'Mill' } FILTER(BOUND(?w)) } }"
   s" (CASE WHEN" 0
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'},'y':{'type':'uri','value':'urn:test:10'}},{'x':{'type':'uri','value':'urn:test:2'},'y':{'type':'uri','value':'urn:test:10'}},{'x':{'type':'uri','value':'urn:test:10'}},{'x':{'type':'uri','value':'urn:test:11'}},{'x':{'type':'uri','value':'urn:test:20'}},{'x':{'type':'uri','value':'urn:test:30'}}]}}"
   ON-NODES
   s" SELECT ?x ?y WHERE { ?x rdfs:label ?l OPTIONAL { ?x a ?y } FILTER NOT EXISTS { ?v rdfs:label 'Bolt' OPTIONAL { ?w a ?y ; rdfs:label 'Mill' } FILTER(BOUND(?w)) } }"
   s" (CASE WHEN" 0
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:3'},'y':{'type':'uri','value':'urn:test:11'}},{'x':{'type':'uri','value':'urn:test:4'},'y':{'type':'uri','value':'urn:test:11'}},{'x':{'type':'uri','value':'urn:test:40'},'y':{'type':'uri','value':'urn:test:12'}},{'x':{'type':'uri','value':'urn:test:41'},'y':{'type':'uri','value':'urn:test:12'}},{'x':{'type':'uri','value':'urn:test:42'},'y':{'type':'uri','value':'urn:test:12'}},{'x':{'type':'uri','value':'urn:test:43'},'y':{'type':'uri','value':'urn:test:12'}}]}}"
   ON-NODES
   \ A meet of a derived table's column inside the EXISTS.
   s" SELECT ?x ?y WHERE { ?x rdfs:label ?l OPTIONAL { ?x a ?y } FILTER EXISTS { { SELECT ?w ?y WHERE { ?w a ?y } } ?w rdfs:label 'Mill' } }"
   s" (CASE WHEN" 0
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'},'y':{'type':'uri','value':'urn:test:10'}},{'x':{'type':'uri','value':'urn:test:2'},'y':{'type':'uri','value':'urn:test:10'}},{'x':{'type':'uri','value':'urn:test:10'}},{'x':{'type':'uri','value':'urn:test:11'}},{'x':{'type':'uri','value':'urn:test:20'}},{'x':{'type':'uri','value':'urn:test:30'}}]}}"
   ON-NODES
   s" SELECT ?x ?y WHERE { ?x rdfs:label ?l OPTIONAL { ?x a ?y } FILTER NOT EXISTS { { SELECT ?w ?y WHERE { ?w a ?y } } ?w rdfs:label 'Mill' } }"
   s" (CASE WHEN" 0
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:3'},'y':{'type':'uri','value':'urn:test:11'}},{'x':{'type':'uri','value':'urn:test:4'},'y':{'type':'uri','value':'urn:test:11'}},{'x':{'type':'uri','value':'urn:test:40'},'y':{'type':'uri','value':'urn:test:12'}},{'x':{'type':'uri','value':'urn:test:41'},'y':{'type':'uri','value':'urn:test:12'}},{'x':{'type':'uri','value':'urn:test:42'},'y':{'type':'uri','value':'urn:test:12'}},{'x':{'type':'uri','value':'urn:test:43'},'y':{'type':'uri','value':'urn:test:12'}}]}}"
   ON-NODES ;

\ On the node sources, a MINUS sharing maybe bound values its group binds
\ always splits by the first a row binds; rows bind each, both or none, and
\ are removed or kept. One sharing an always, a maybe P or an outer value
\ keeps an ELSE that reads its group.
: MAYBE-MINUSES ( -- )
   \ One shared ?y: Mill is of 10.
   s" SELECT ?x ?y WHERE { ?x rdfs:label ?l OPTIONAL { ?x a ?y } MINUS { ?w a ?y ; rdfs:label 'Mill' } }"
   s" IS NULL OR" 0
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:3'},'y':{'type':'uri','value':'urn:test:11'}},{'x':{'type':'uri','value':'urn:test:4'},'y':{'type':'uri','value':'urn:test:11'}},{'x':{'type':'uri','value':'urn:test:10'}},{'x':{'type':'uri','value':'urn:test:11'}},{'x':{'type':'uri','value':'urn:test:20'}},{'x':{'type':'uri','value':'urn:test:30'}},{'x':{'type':'uri','value':'urn:test:40'},'y':{'type':'uri','value':'urn:test:12'}},{'x':{'type':'uri','value':'urn:test:41'},'y':{'type':'uri','value':'urn:test:12'}},{'x':{'type':'uri','value':'urn:test:42'},'y':{'type':'uri','value':'urn:test:12'}},{'x':{'type':'uri','value':'urn:test:43'},'y':{'type':'uri','value':'urn:test:12'}}]}}"
   ON-NODES
   s" SELECT ?y ?m WHERE { VALUES (?y ?m) { (t:10 'Lathe') (t:10 'Bolt') (t:11 UNDEF) (t:13 UNDEF) (UNDEF 'Bolt') (UNDEF 'Machine') (UNDEF UNDEF) } MINUS { ?w a ?y ; rdfs:label ?m } }"
   s" IS NOT NULL THEN EXISTS (" 2
   s" {'head':{'vars':['y','m']},'results':{'bindings':[{'y':{'type':'uri','value':'urn:test:10'},'m':{'type':'literal','value':'Bolt'}},{'y':{'type':'uri','value':'urn:test:13'}},{'m':{'type':'literal','value':'Machine'}},{}]}}"
   ON-NODES
   \ ?x is bound always on both sides: Part is not in the group.
   s" SELECT ?x ?y WHERE { ?x rdfs:label ?l OPTIONAL { ?x a ?y } MINUS { ?x rdfs:label ?n . ?w a ?y ; rdfs:label 'Bolt' FILTER(?n != 'Part') } }"
   s" ELSE EXISTS (" 1
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'},'y':{'type':'uri','value':'urn:test:10'}},{'x':{'type':'uri','value':'urn:test:2'},'y':{'type':'uri','value':'urn:test:10'}},{'x':{'type':'uri','value':'urn:test:11'}},{'x':{'type':'uri','value':'urn:test:40'},'y':{'type':'uri','value':'urn:test:12'}},{'x':{'type':'uri','value':'urn:test:41'},'y':{'type':'uri','value':'urn:test:12'}},{'x':{'type':'uri','value':'urn:test:42'},'y':{'type':'uri','value':'urn:test:12'}},{'x':{'type':'uri','value':'urn:test:43'},'y':{'type':'uri','value':'urn:test:12'}}]}}"
   ON-NODES
   \ The group binds ?y maybe: Machine, of no kind, meets the unbound row.
   s" SELECT ?y ?m WHERE { VALUES (?y ?m) { (t:10 'Lathe') (t:10 'Bolt') (t:11 UNDEF) (t:13 UNDEF) (UNDEF 'Bolt') (UNDEF 'Machine') (UNDEF UNDEF) } MINUS { ?w rdfs:label ?m OPTIONAL { ?w a ?y } } }"
   s" ELSE EXISTS (" 1
   s" {'head':{'vars':['y','m']},'results':{'bindings':[{'y':{'type':'uri','value':'urn:test:10'},'m':{'type':'literal','value':'Bolt'}},{'y':{'type':'uri','value':'urn:test:13'}},{}]}}"
   ON-NODES
   \ Inside an EXISTS the MINUS shares the outer ?y and takes no split; a
   \ bound ?y is a constant there, so the MINUS removes nothing.
   s" SELECT ?x ?y WHERE { ?x rdfs:label ?l OPTIONAL { ?x a ?y } FILTER EXISTS { ?v a ?y MINUS { ?w a ?y ; rdfs:label 'Mill' } } }"
   s" NOT (CASE" 0
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'},'y':{'type':'uri','value':'urn:test:10'}},{'x':{'type':'uri','value':'urn:test:2'},'y':{'type':'uri','value':'urn:test:10'}},{'x':{'type':'uri','value':'urn:test:3'},'y':{'type':'uri','value':'urn:test:11'}},{'x':{'type':'uri','value':'urn:test:4'},'y':{'type':'uri','value':'urn:test:11'}},{'x':{'type':'uri','value':'urn:test:10'}},{'x':{'type':'uri','value':'urn:test:11'}},{'x':{'type':'uri','value':'urn:test:20'}},{'x':{'type':'uri','value':'urn:test:30'}},{'x':{'type':'uri','value':'urn:test:40'},'y':{'type':'uri','value':'urn:test:12'}},{'x':{'type':'uri','value':'urn:test:41'},'y':{'type':'uri','value':'urn:test:12'}},{'x':{'type':'uri','value':'urn:test:42'},'y':{'type':'uri','value':'urn:test:12'}},{'x':{'type':'uri','value':'urn:test:43'},'y':{'type':'uri','value':'urn:test:12'}}]}}"
   ON-NODES ;

\ EXISTS substitutes the outer solution in its whole pattern.
: SUBSTITUTIONS ( -- )
   \ A nested group's FILTER reads the outer ?w.
   s" SELECT ?s WHERE { ?s t:30 ?w FILTER EXISTS { ?s rdfs:label ?l { FILTER(?w > 100) } } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   \ The OPTIONAL's triple meets the outer ?m, so a part of another
   \ machine still exists.
   s" SELECT ?s ?m WHERE { ?s a t:11 . ?m a t:10 FILTER EXISTS { ?s rdfs:label ?l OPTIONAL { ?s t:20 ?m } } }"
   s" {'head':{'vars':['s','m']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'m':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:3'},'m':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:4'},'m':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:4'},'m':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   \ Substituted, the MINUS shares no variable and removes nothing.
   s" SELECT ?s WHERE { ?s t:30 ?w FILTER NOT EXISTS { ?s t:20 ?o MINUS { ?s t:30 ?v } } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   \ ?m is maybe bound: substituted where bound, the pattern's where not.
   s" SELECT ?s ?m WHERE { ?s t:30 ?w OPTIONAL { ?s t:20 ?m } FILTER EXISTS { ?m t:21 ?n { FILTER(!BOUND(?m)) } } }"
   s" {'head':{'vars':['s','m']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   \ Where ?m is bound the MINUS shares no variable and keeps t:1 t:21 t:2,
   \ so t:3 goes; where unbound it removes ?m t:1, so t:1 and t:2 stay.
   s" SELECT ?s ?m WHERE { ?s t:30 ?w OPTIONAL { ?s t:20 ?m } FILTER NOT EXISTS { ?m t:21 ?o MINUS { ?m t:30 ?v } } }"
   s" {'head':{'vars':['s','m']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:4'},'m':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   \ GRAPH's ?g, a VALUES column, a subquery's column and BIND's variable
   \ each meet the outer binding.
   s" SELECT ?g WHERE { VALUES ?g { <urn:test:notes> t:7 } FILTER EXISTS { GRAPH ?g { t:3 ?p ?o } } }"
   s" {'head':{'vars':['g']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'}}]}}"
   EXPECT
   s" SELECT ?s WHERE { ?s t:30 ?w FILTER EXISTS { VALUES ?s { t:2 t:3 } } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:3'}}]}}"
   EXPECT
   s" SELECT ?s WHERE { ?s t:30 ?w FILTER EXISTS { SELECT ?s WHERE { ?s a t:10 } } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   s" SELECT ?s WHERE { ?s t:30 ?w FILTER EXISTS { BIND(12 AS ?w) } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}}]}}"
   EXPECT
   s" SELECT ?l WHERE { VALUES ?l { 'a' 'B' } FILTER EXISTS { SELECT (UCASE('b') AS ?l) WHERE {} } }"
   s" {'head':{'vars':['l']},'results':{'bindings':[{'l':{'type':'literal','value':'B'}}]}}"
   EXPECT
   s" SELECT ?s WHERE { ?s t:30 ?w FILTER EXISTS { SELECT (12 AS ?w) WHERE {} } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}}]}}"
   EXPECT
   \ BIND's expression reads the outer ?l, as does an EXISTS in it.
   s" SELECT ?s WHERE { ?s rdfs:label ?l FILTER EXISTS { ?s a ?k BIND(?l AS ?x) FILTER(?x = 'Lathe') } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}}]}}"
   EXPECT
   s" SELECT ?s WHERE { ?s rdfs:label ?l FILTER EXISTS { ?s a ?k BIND(EXISTS { ?s t:30 ?w FILTER(?l = 'Lathe') } AS ?b) FILTER(?b) } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}}]}}"
   EXPECT
   \ BIND ?d reads ?o, a lateral's column merged with the outer maybe bound
   \ ?o. ?f is unbound, so all rows stay: t:20's objects t:1 t:2 t:1, and {}.
   s" SELECT ?o WHERE { { ?s t:20 ?o } UNION { } FILTER NOT EXISTS { ?x t:80 ?y BIND(IF(?g, ?h, ?y) AS ?o) BIND(IF(BOUND(?o), STR(?o), '9') AS ?d) FILTER(?d < ?f) } }"
   s" {'head':{'vars':['o']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:1'}},{'o':{'type':'uri','value':'urn:test:2'}},{'o':{'type':'uri','value':'urn:test:1'}},{}]}}"
   EXPECT ;

: V+ ( ^VEC:vector<u8> n -- )
   {: v:^ k:n :}
   s" v" v VEC:APPEND k FMT:INT$ v VEC:APPEND ;

\ SELECT * of t:1's label as v0, then pre, vK and post for each K under n.
: WIDE-QUERY ( str str n ^VEC:vector<u8> -- )
   {: pre:str post:str n:n v:^ :}
   s" SELECT * WHERE { t:1 rdfs:label ?v0" v VEC:APPEND
   n 1 ?do
      pre v VEC:APPEND s" ?" v VEC:APPEND v i V+
      post v VEC:APPEND
   loop s"  }" v VEC:APPEND ;

\ The results of one row, its n first variables 'Lathe'.
: WIDE-DOC ( n ^VEC:vector<u8> -- )
   {: n:n v:^ :}
   s" {'results':{'bindings':[{" v VEC:APPEND
   n 0 ?do
      i 0<> if s" ," v VEC:APPEND then
      s" '" v VEC:APPEND v i V+
      s" ':{'type':'literal','value':'Lathe'}" v VEC:APPEND
   loop
   s" }]}}" v VEC:APPEND ;

: WIDE-IN ( str str n n ^ARENA:arena -- )
   {: pre:str post:str n:n bound:n a:^ :}
   a TEXT-VEC {: q:^ :} pre post n q WIDE-QUERY
   a TEXT-VEC {: w:^ :} bound w WIDE-DOC
   q $ a NODE-STORE a ANSWER-ON {: sql:^ doc:^ :}
   doc $ s" {" STR:STARTS-WITH? dup TTRUE 0= if doc $ type cr exit then
   w $ a UNQUOTE $ JSON:PARSE a ROWS
   doc $ JSON:PARSE a ROWS SAME-ROWS? TTRUE ;

\ A VALUES of 2481 distinct IRIs, the most a query of 16,384 characters
\ holds here, restricts as one keyed IN.
: DISTINCT-CONSTANTS-IN ( ^ARENA:arena -- )
   {: a:^ :}
   a TEXT-VEC {: q:^ :}
   PREFIXES q VEC:APPEND s" SELECT ?n WHERE { VALUES ?n {" q VEC:APPEND
   2481 0 do s"  t:" q VEC:APPEND i FMT:INT$ q VEC:APPEND loop
   s"  } t:42 ?n t:43 }" q VEC:APPEND
   s" a VALUES of 2481 distinct terms compiles" T-LABEL
   q $ a FACT-STORE a COMPILED {: sql:^ ok:bool :}
   ok TTRUE
   sql $ s" = ANY(E'" STR:CONTAINS? TTRUE ;

: DISTINCT-CONSTANTS ( -- ) [: DISTINCT-CONSTANTS-IN ;] ARENA:WITH ;

\ More variables than one call takes, all bound or all but the first not; a
\ `*` fixes no order. The node sources alone keep each pattern to one read.
: WIDE ( -- )
   s" ," s" " 51 51 [: WIDE-IN ;] ARENA:WITH
   s"  OPTIONAL { t:5 rdfs:label " s"  }" 101 1 [: WIDE-IN ;] ARENA:WITH ;

: FORMS ( -- )
   s" ASK { t:3 t:20 t:1 }" s" {'head':{},'boolean':true}" EXPECT
   s" ASK { t:3 t:20 t:2 }" s" {'head':{},'boolean':false}" EXPECT
   s" SELECT ?k WHERE { ?s a ?k FILTER(?k = t:11) } LIMIT 2 OFFSET 2"
   s" {'head':{'vars':['k']},'results':{'bindings':[{'k':{'type':'uri','value':'urn:test:11'}}]}}"
   EXPECT
   s" SELECT ?l WHERE { ?s rdfs:label ?l }" LIMITED
   s" SELECT ?l WHERE { t:999 rdfs:label ?l }" LIMITED
   s" ASK { t:3 t:20 t:1 }" LIMITED
   s\" SELECT ?s WHERE { ?s rdfs:label ?l FILTER(REGEX(?l, '^\\\\p{Lu}')) }"
   s\" 0A000: expected an XPath escape PostgreSQL has, found `\\p`" FAILS
   \ A pattern built from constants fails while planning, over no row:
   \ 20,000 nested groups pass 4 MiB.
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REGEX(?l, CONCAT('.', REPLACE('xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx', 'x', '(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:'), 'a', REPLACE('xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx', 'x', '))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))')))) }"
   s" 0A000: expected a pattern PostgreSQL compiles in 4 MiB, found one whose compile can take 20217 KiB: `.(?:(?:(?:(?:(?:(?:(`" FAILS
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REPLACE(?l, CONCAT(REPLACE('xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx', 'x', '(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:'), 'a', REPLACE('xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx', 'x', '))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))')), 'b') = 'x') }"
   s" 0A000: expected a pattern PostgreSQL compiles in 4 MiB, found one whose compile can take 20217 KiB: `(?:(?:(?:(?:(?:(?:(?`" FAILS
   \ So does one whose replacement is computed.
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REPLACE(?l, CONCAT(REPLACE('xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx', 'x', '(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:'), 'a', REPLACE('xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx', 'x', '))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))')), STR(?l)) = 'x') }"
   s" 0A000: expected a pattern PostgreSQL compiles in 4 MiB, found one whose compile can take 20217 KiB: `(?:(?:(?:(?:(?:(?:(?`" FAILS
   \ A pattern whose compile passes 4 MiB, and one whose start skips too
   \ many items; a count in place of the optional items compiles.
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REGEX(?l, 'abc(?:(?:.?){255}){3}')) }"
   s" 0A000: expected a pattern PostgreSQL compiles in 4 MiB, found one whose compile can take " FAILS
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REGEX(?l, '(?:a?){200}')) }"
   s" 0A000: expected a pattern whose start skips fewer items, found `(?:a?){200}`; start it with an item it must match, such as x(?:a?){255}" FAILS
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REGEX(?l, 'abc(?:.{0,255}){3}')) }"
   s" {'head':{'vars':['l']},'results':{'bindings':[]}}" EXPECT
   \ abc and . make five colors: 161 optional items compile in 4,158,064 bytes
   \ at most, and 162 can take 4,231,808, past 4 MiB.
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REGEX(?l, 'abc(?:(?:.?){161}){1}')) }"
   s" {'head':{'vars':['l']},'results':{'bindings':[]}}" EXPECT
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REGEX(?l, 'abc(?:(?:.?){162}){1}')) }"
   s" 0A000: expected a pattern PostgreSQL compiles in 4 MiB, found one whose compile can take 4133 KiB: `abc(?:(?:.?){162}){1`" FAILS
   \ One item more takes each past 4 MiB, as one less does not: a capture's
   \ x+, a branch led by a loop, an empty branch, a subcolor a later range of
   \ the same atom opens, and the pattern's ends.
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REGEX(?l, 'x(?:(?:(a)+)?){152}')) }"
   s" 0A000: expected a pattern PostgreSQL compiles in 4 MiB, found one whose compile can take 4205 KiB: `x(?:(?:(a)+)?){152}`" FAILS
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REGEX(?l, 'x(?:(?:a+|b)?){155}')) }"
   s" 0A000: expected a pattern PostgreSQL compiles in 4 MiB, found one whose compile can take 4141 KiB: `x(?:(?:a+|b)?){155}`" FAILS
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REGEX(?l, 'x(?:a|b|){220}')) }"
   s" 0A000: expected a pattern PostgreSQL compiles in 4 MiB, found one whose compile can take 4101 KiB: `x(?:a|b|){220}`" FAILS
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REGEX(?l, 'x[丯-丸][䱶-染丆-串](?:[丆-染]?){186}')) }"
   s" 0A000: expected a pattern PostgreSQL compiles in 4 MiB, found one whose compile can take 4133 KiB: `x[丯-丸][䱶-染丆-串](?:[丆-`" FAILS
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REGEX(?l, 'x{201}(?:[a-z]?){223}')) }"
   s" 0A000: expected a pattern PostgreSQL compiles in 4 MiB, found one whose compile can take 4101 KiB: `x{201}(?:[a-z]?){223`" FAILS
   \ Each x after four classes opens one color, not one per column: 21 colors.
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REGEX(?l, '[[:alpha:]][[:digit:]][[:space:]][[:punct:]]xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx')) }"
   s" {'head':{'vars':['l']},'results':{'bindings':[]}}" EXPECT
   \ An atom takes only the colors of its own characters, which PostgreSQL
   \ compiles in 4 MiB.
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REGEX(?l, 'x(?:[a-z]?){200}')) }"
   s" {'head':{'vars':['l']},'results':{'bindings':[]}}" EXPECT
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REGEX(?l, '0123456789(?:[a-z]?){100}')) }"
   s" {'head':{'vars':['l']},'results':{'bindings':[]}}" EXPECT
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REGEX(?l, 'x\\d(?:\\w?){150}')) }"
   s" {'head':{'vars':['l']},'results':{'bindings':[]}}" EXPECT
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REGEX(?l, 'x\\d\\s[[:punct:]](?:\\w?){100}')) }"
   s" {'head':{'vars':['l']},'results':{'bindings':[]}}" EXPECT
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REGEX(?l, 'x(?:[ab]?){255}')) }"
   s" {'head':{'vars':['l']},'results':{'bindings':[]}}" EXPECT
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REGEX(?l, 'x(?:[1]?){255}', 'i')) }"
   s" {'head':{'vars':['l']},'results':{'bindings':[]}}" EXPECT
   \ Also rejected: characters above U+07FF among classes; counts nested past
   \ a float's range; anchors matching empty, under m, in \1 or at the start.
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REGEX(?l, '\\w\\d\\s[[:punct:]][[:upper:]]x(?:€?){150}(?:€?){150}')) }"
   s" 0A000: expected a pattern PostgreSQL compiles in 4 MiB, found one whose compile can take " FAILS
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REGEX(?l, '(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:(?:a?){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}){255}')) }"
   s" 0A000: expected a pattern whose matcher fits in 4 MiB, found one that can take more than 1,048,576 KiB" FAILS
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REGEX(?l, 'x(?:$\\n?){255}(?:$\\n?){255}', 'm')) }"
   s" 0A000: expected a pattern PostgreSQL compiles in 4 MiB, found one whose compile can take " FAILS
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REGEX(?l, 'x((?:a?){64}^(?:a?){64}^(?:a?){64}^(?:a?){64}^(?:a?){64}^(?:a?){64})\\1')) }"
   s" 0A000: expected a pattern PostgreSQL compiles in 4 MiB, found one whose compile can take " FAILS
   s" SELECT ?l WHERE { t:999 rdfs:label ?l FILTER(REGEX(?l, '^(?:a?){200}')) }"
   s" 0A000: expected a pattern whose start skips fewer items, found `^(?:a?){200}`" FAILS
   s" SELECT ?l WHERE { ?s rdfs:label ?l VALUES ?x2 { '*' } BIND(IF(REGEX(?l, ?x2), ?l, 'c') AS ?r) FILTER(STRSTARTS(CONCAT(COALESCE(CONCAT(?l, 'b'), CONCAT(?r, 'd')), 'q'), 'b')) }"
   s\" 0A000: expected a pattern that starts with no quantifier, found `*`; write an asterisk as \\*" FAILS
   s" SELECT ?l ?v WHERE { ?s rdfs:label ?l BIND(COALESCE(CONCAT(?l, 'b'), REPLACE(REPLACE('xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx', '(x)', '$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1'), '(x)', '$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1$1')) AS ?v) }"
   s" 54000: SPARQL value exceeds 1048576 bytes, its share of the byte limit; build a shorter value, or, in a query of more than 16 calls of CONCAT, REPLACE, UCASE, LCASE, ENCODE_FOR_URI, IRI, URI and GROUP_CONCAT, make fewer of them" FAILS
   s" SELECT ?s WHERE { ?s ?p }"
   s\" 1:25: expected a variable, IRI, prefixed name, literal or blank node, found `}`; write a term such as ?x or <iri> here\n"
   REJECTS ;

\ A triple meets BIND's term on its native column; an error leaves the
\ variable unbound; BIND's variable is new to its group.
: BINDS ( -- )
   s" SELECT ?s ?m ?l WHERE { ?s t:31 ?c BIND(IRI(CONCAT('urn:test:', STR(?c))) AS ?m) ?m rdfs:label ?l }"
   s" {'head':{'vars':['s','m','l']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'m':{'type':'uri','value':'urn:test:2'},'l':{'type':'literal','value':'Mill'}}]}}"
   EXPECT
   s" SELECT ?s ?z WHERE { ?s t:30 ?w FILTER(?w IN (1200, 12)) BIND(IF(?w = 12, 1/0, ?w) AS ?z) }"
   s" {'head':{'vars':['s','z']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'z':{'type':'literal','value':'1200','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:3'}}]}}"
   EXPECT
   \ BIND(?x AS ?x) reads the ?x before it, which its group leaves unbound.
   s" SELECT ?s ?x WHERE { ?s t:20 ?o BIND(?x AS ?x) }"
   s" {'head':{'vars':['s','x']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:4'}},{'s':{'type':'uri','value':'urn:test:5'}}]}}"
   EXPECT
   s" SELECT ?s ?x ?o WHERE { ?s t:22 ?x . { ?s t:20 ?o BIND(?x AS ?x) } }"
   s" {'head':{'vars':['s','x','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:4'},'x':{'type':'uri','value':'urn:test:4'},'o':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   \ A copied variable read in an OPTIONAL, out of a sub-select and in an
   \ EXISTS: 3 and 5 have 1, which is next to 2, and 4 has 2, next to none.
   s" SELECT ?s ?y ?z WHERE { ?s t:20 ?o BIND(?o AS ?y) OPTIONAL { ?y t:21 ?z } }"
   s" {'head':{'vars':['s','y','z']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'y':{'type':'uri','value':'urn:test:1'},'z':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:4'},'y':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:5'},'y':{'type':'uri','value':'urn:test:1'},'z':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   s" SELECT ?s ?z WHERE { { SELECT ?s (?o AS ?y) WHERE { ?s t:20 ?o } ORDER BY ?s LIMIT 9 } ?y t:21 ?z FILTER(?y = t:1) }"
   s" {'head':{'vars':['s','z']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'z':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:5'},'z':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   s" SELECT ?s WHERE { ?s t:20 ?o BIND(?o AS ?y) FILTER EXISTS { ?y t:21 ?z } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:5'}}]}}"
   EXPECT
   \ Each NOT EXISTS a FILTER, ORDER BY and the projection read is written once.
   s" SELECT ?s ?a ?b ?c ?d WHERE { ?s t:20 ?o BIND(NOT EXISTS { ?s t:30 ?w } AS ?a) BIND(NOT EXISTS { ?o t:21 ?y } AS ?b) BIND(NOT EXISTS { ?s t:22 ?n } AS ?c) BIND(NOT EXISTS { ?o t:20 ?z } AS ?d) FILTER(?a || ?c) } ORDER BY ?b ?d"
   s" NOT EXISTS (" 4
   s" {'head':{'vars':['s','a','b','c','d']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'a':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'b':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'c':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'d':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'}},{'s':{'type':'uri','value':'urn:test:5'},'a':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'b':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'c':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'d':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'}}]}}"
   TIMES
   s" SELECT ?s WHERE { ?s ?p ?w BIND(1 AS ?w) }"
   s\" 1:38: expected a variable not already in scope, found `?w`; use a new variable instead of ?w\n"
   REJECTS ;

: GROWN-IN ( str n ^ARENA:arena -- )
   {: q:str bytes:n a:^ :}
   q s" {'head':{},'boolean':true}" a UNQUOTE $ bytes a ANSWERS-AT ;

\ The ASK query answers true on a limit of so many bytes, its longest
\ value's.
: GROWN ( str n -- ) [: GROWN-IN ;] ARENA:WITH ;

\ A string function fails once the value it builds passes the byte limit,
\ though the document would not; a short value of a long input does not.
: GROWTHS ( -- )
   s" ASK { BIND('xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx' AS ?x) BIND(CONCAT(?x, ?x) AS ?v) FILTER(STRLEN(?v) > 0) }"
   80 GROWN
   s" ASK { BIND(REPLACE('abababababababababab', 'b', 'xyz') AS ?v) FILTER(STRLEN(?v) > 0) }"
   40 GROWN
   s" ASK { BIND(REPLACE('éyéyéyéyéyéyéyéyéyéy', '(é)(y)', '$1$2$1') AS ?v) FILTER(STRLEN(?v) > 0) }"
   50 GROWN
   s" ASK { BIND(ENCODE_FOR_URI('Größe & Maß / ü?') AS ?v) FILTER(STRLEN(?v) > 0) }"
   50 GROWN
   s" SELECT ?v WHERE { BIND(REPLACE('xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx', 'x+', 'y') AS ?v) }"
   s" {'head':{'vars':['v']},'results':{'bindings':[{'v':{'type':'literal','value':'y'}}]}}"
   EXPECT
   s" SELECT ?v WHERE { BIND(REPLACE('xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx', 'x+', 'y') AS ?v) }" LIMITED ;

\ An ASK of a 40-byte ?x whose FILTER sums n LCASEs of it.
: LCASES ( n ^ARENA:arena -- ^VEC:vector<u8> )
   {: n:n a:^ :}
   a TEXT-VEC {: q:^ :}
   s" ASK { BIND('xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx' AS ?x) FILTER(0"
   q VEC:APPEND
   n 0 ?do s"  + STRLEN(LCASE(?x))" q VEC:APPEND loop
   s"  > 0) }" q VEC:APPEND q ;

\ Sixteen building calls each hold up to the byte limit; seventeen
\ share sixteen limits, 37 bytes each of 40, so a 40-byte value fails.
: SHARES-IN ( ^ARENA:arena -- )
   {: a:^ :}
   16 a LCASES $ 40 a GROWN-IN
   17 a LCASES $ 40 a ANSWER-WITHIN $
   s" 54000: SPARQL value exceeds 37 bytes, its share" STR:STARTS-WITH? TTRUE ;

: SHARES ( -- ) [: SHARES-IN ;] ARENA:WITH ;

\ A BIND's or SELECT expression's building call runs once per solution,
\ however often its variable is read, as its share of the limit assumes;
\ a grouped query's aggregates stay readable after it.
: BUILT-ONCE ( -- )
   s" SELECT ?l WHERE { VALUES ?l { 'ab' 'cde' } BIND(UCASE(?l) AS ?u) FILTER(?u = 'AB' || STRLEN(?u) > 3) }"
   s" sparql.ucase(" 1
   s" {'head':{'vars':['l']},'results':{'bindings':[{'l':{'type':'literal','value':'ab'}}]}}"
   TIMES
   s" SELECT (UCASE(?l) AS ?u) WHERE { VALUES ?l { 'b' 'a' } } ORDER BY ?u"
   s" sparql.ucase(" 1
   s" {'head':{'vars':['u']},'results':{'bindings':[{'u':{'type':'literal','value':'A'}},{'u':{'type':'literal','value':'B'}}]}}"
   TIMES
   s" SELECT (CONCAT(GROUP_CONCAT(?l), 'a') AS ?c) WHERE { VALUES ?l { 'x' } } ORDER BY ?c"
   s" sparql.concat(" 1
   s" {'head':{'vars':['c']},'results':{'bindings':[{'c':{'type':'literal','value':'xa'}}]}}"
   TIMES
   s" SELECT ?l WHERE { VALUES ?l { 'a' } BIND(EXISTS { SELECT (GROUP_CONCAT(?m) AS ?g) WHERE { VALUES ?m { 'x' } } } AS ?e) FILTER(?e && ?e) }"
   s" concat_bound(" 1
   s" {'head':{'vars':['l']},'results':{'bindings':[{'l':{'type':'literal','value':'a'}}]}}"
   TIMES
   s" SELECT ?l WHERE { VALUES ?l { 'a' } BIND(EXISTS { SELECT (MAX(UCASE(?m)) AS ?g) WHERE { VALUES ?m { 'x' } } } AS ?e) FILTER(?e && ?e) }"
   s" sparql.ucase(" 1
   s" {'head':{'vars':['l']},'results':{'bindings':[{'l':{'type':'literal','value':'a'}}]}}"
   TIMES
   s" SELECT ?k (UCASE(?k) AS ?u) (COUNT(*) AS ?n) WHERE { VALUES ?k { 'a' 'b' 'a' } } GROUP BY ?k"
   s" sparql.ucase(" 1
   s" {'head':{'vars':['k','u','n']},'results':{'bindings':[{'k':{'type':'literal','value':'a'},'u':{'type':'literal','value':'A'},'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'k':{'type':'literal','value':'b'},'u':{'type':'literal','value':'B'},'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   TIMES
   s" SELECT ?k (UCASE(?k) AS ?u) (COUNT(*) AS ?n) WHERE { VALUES ?k { 'a' 'b' 'a' } } GROUP BY ?k ORDER BY DESC(COUNT(*))"
   s" sparql.ucase(" 1
   s" {'head':{'vars':['k','u','n']},'results':{'bindings':[{'k':{'type':'literal','value':'a'},'u':{'type':'literal','value':'A'},'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'k':{'type':'literal','value':'b'},'u':{'type':'literal','value':'B'},'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   TIMES
   s" SELECT ?k (STRLEN(STRUUID()) AS ?u) (COUNT(*) AS ?n) WHERE { VALUES ?k { 'a' 'b' 'a' } } GROUP BY ?k ORDER BY ?k"
   s" {'head':{'vars':['k','u','n']},'results':{'bindings':[{'k':{'type':'literal','value':'a'},'u':{'type':'literal','value':'36','datatype':'http://www.w3.org/2001/XMLSchema#integer'},'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'k':{'type':'literal','value':'b'},'u':{'type':'literal','value':'36','datatype':'http://www.w3.org/2001/XMLSchema#integer'},'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   ORDERED
   s" SELECT (COUNT(*) AS ?n) WHERE { VALUES ?l { 'a' 'b' } } HAVING (EXISTS { { SELECT (UCASE(?x) AS ?u) WHERE { VALUES ?x { 'a' } } } FILTER(?u = 'A') } && COUNT(*) > 1)"
   s" sparql.ucase(" 1
   s" {'head':{'vars':['n']},'results':{'bindings':[{'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   TIMES ;

\ An EXISTS in HAVING reads a group key that is an expression's value;
\ DISTINCT keeps the first query's sources from grouping each on its own.
: EXISTS-KEYS ( -- )
   s" SELECT ?k (COUNT(DISTINCT ?s) AS ?n) WHERE { ?s rdfs:label ?l } GROUP BY (SUBSTR(?l, 1, 1) AS ?k) HAVING (EXISTS { ?z rdfs:label ?k })"
   s" {'head':{'vars':['k','n']},'results':{'bindings':[{'k':{'type':'literal','value':'B'},'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'k':{'type':'literal','value':'b'},'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'k':{'type':'literal','value':'a'},'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'k':{'type':'literal','value':'é'},'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   EXPECT
   s" SELECT ?k (COUNT(?s) AS ?n) WHERE { ?s rdfs:label ?l OPTIONAL { ?s t:20 ?o } BIND(COALESCE(?o, ?s) AS ?k) } GROUP BY ?k HAVING (EXISTS { ?z t:20 ?k })"
   s" {'head':{'vars':['k','n']},'results':{'bindings':[{'k':{'type':'uri','value':'urn:test:1'},'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'k':{'type':'uri','value':'urn:test:2'},'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   EXPECT ;

\ q's sub-select, closed by a VALUES of t 40 times, gives all 40 rows or none.
: ALL-OR-NONE-IN ( str str ^ARENA:arena -- )
   {: q:str t:str a:^ :}
   a TEXT-VEC {: v:^ :}
   s" SELECT (?c IN (0, 40) AS ?all) WHERE { { SELECT (COUNT(*) AS ?c) WHERE { { "
   v VEC:APPEND q v VEC:APPEND s"  { " v VEC:APPEND
   40 0 ?do t v VEC:APPEND s"  " v VEC:APPEND loop
   s" } } } } }" v VEC:APPEND
   v $
   s" {'head':{'vars':['all']},'results':{'bindings':[{'all':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'}}]}}"
   a false EXPECT-IN ;

: ALL-OR-NONE ( str str -- ) [: ALL-OR-NONE-IN ;] ARENA:WITH ;

\ An OPTIONAL of one row a solution, which a LIMIT may join after its slice,
\ binds ?l in all 40 rows of the one solution or in none.
: VOLATILE-SLICE ( ^ARENA:arena -- )
   {: a:^ :}
   a TEXT-VEC {: q:^ :}
   s" SELECT ?l WHERE { ?s a ?k OPTIONAL { ?s rdfs:label ?l FILTER(RAND() < 0.5) } VALUES ?s {"
   q VEC:APPEND
   40 0 ?do s"  t:1" q VEC:APPEND loop
   s"  } } LIMIT 40" q VEC:APPEND
   q $ a NODE-STORE a ANSWER-ON nip $ {: doc:str :}
   doc s" {" STR:STARTS-WITH? TTRUE
   doc s\" \"l\":" STR:COUNT-SUB 40 mod 0 T= ;

\ q's ?x, met with each of the 12 labelled ?s, keeps some of its 12 solutions
\ but not all, for one of 12 ?x at least: each of eight labels of 4 to 7
\ characters fails to with a chance of at most 0.018, all with 2e-20.
: DRAWN-EACH-IN ( str ^ARENA:arena -- )
   {: q:str a:^ :}
   a TEXT-VEC {: v:^ :}
   s" SELECT (COUNT(*) != 0 AS ?some) WHERE { { SELECT ?x (COUNT(*) AS ?c) WHERE { "
   v VEC:APPEND q v VEC:APPEND
   s"  } GROUP BY ?x HAVING(COUNT(*) != 12) } }" v VEC:APPEND
   v $
   s" {'head':{'vars':['some']},'results':{'bindings':[{'some':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'}}]}}"
   a false EXPECT-IN ;

: DRAWN-EACH ( str -- ) [: DRAWN-EACH-IN ;] ARENA:WITH ;

\ A volatile FILTER is tested per solution, or per pair of an OPTIONAL, not
\ per row of the one triple whose variables it reads.
: VOLATILE-SCANS ( -- )
   s" ?s rdfs:label ?l . ?x rdfs:label ?m FILTER(RAND() * STRLEN(?m) < 2)"
   DRAWN-EACH
   s" ?s rdfs:label ?l OPTIONAL { ?x rdfs:label ?m FILTER(RAND() * STRLEN(?m) < 2) }"
   DRAWN-EACH ;

\ A volatile EXISTS draws for each solution though its draw reads none of it:
\ an ?x keeps all 12 or none with a chance of 2^-11, all 12 ?x with 2e-40; one
\ draw for all solutions makes every ?x do so.
: VOLATILE-EXISTS ( -- )
   s" ?s rdfs:label ?l . ?x rdfs:label ?z FILTER EXISTS { { t:1 rdfs:label ?m FILTER(RAND() < 0.5) } ?s rdfs:label ?k }"
   DRAWN-EACH
   s" ?s rdfs:label ?l . ?x rdfs:label ?z FILTER EXISTS { { t:1 rdfs:label ?m BIND(RAND() AS ?r) } ?s rdfs:label ?k FILTER(?r < 0.5) }"
   DRAWN-EACH
   s" ?s rdfs:label ?l . ?x rdfs:label ?z FILTER EXISTS { t:2 rdfs:label ?k FILTER EXISTS { t:1 rdfs:label ?m FILTER(RAND() < 0.5) } }"
   DRAWN-EACH
   s" ?s rdfs:label ?l . ?x rdfs:label ?z BIND(IF(EXISTS { t:1 rdfs:label ?m FILTER(RAND() < 0.5) }, 1, 0) AS ?b) FILTER(?b = 1)"
   DRAWN-EACH ;

\ The pattern joined with one ?s four times gives each ?x four rows or none;
\ a test per joined row would for all 12 with a chance of 1.5e-11.
: FOURFOLD-IN ( str ^ARENA:arena -- )
   {: q:str a:^ :}
   a TEXT-VEC {: v:^ :}
   s" SELECT ?x (COUNT(*) AS ?c) WHERE { " v VEC:APPEND q v VEC:APPEND
   s"  VALUES ?s { t:1 t:1 t:1 t:1 } } GROUP BY ?x HAVING(COUNT(*) != 4)"
   v VEC:APPEND
   v $ s" {'head':{'vars':['x','c']},'results':{'bindings':[]}}"
   a false EXPECT-IN ;

: FOURFOLD ( str -- ) [: FOURFOLD-IN ;] ARENA:WITH ;

\ A volatile FILTER's solutions are drawn before what joins them.
: VOLATILE-JOINS ( -- )
   s" { ?s rdfs:label ?l . ?x rdfs:label ?m FILTER(RAND() < 0.5) }" FOURFOLD
   s" ?s rdfs:label ?l OPTIONAL { ?x rdfs:label ?m FILTER(RAND() < 0.5) }"
   FOURFOLD
   s" { SELECT ?s ?x WHERE { ?s rdfs:label ?l . ?x rdfs:label ?m FILTER(RAND() < 0.5) } }"
   FOURFOLD ;

\ A volatile HAVING or FILTER is tested once per solution, before a VALUES
\ joins it. PostgreSQL would join a VALUES of ?s and ?x first whatever its
\ statistics, since the group alone is a cross product.
: VOLATILE-VALUES ( -- )
   s" SELECT ?k (COUNT(*) AS ?n) WHERE { ?s t:20 ?k } GROUP BY ?k HAVING(RAND() < 0.5) VALUES ?k"
   s" t:1" ALL-OR-NONE
   s" SELECT ?s WHERE { ?s t:30 ?w FILTER(RAND() < 0.5) } VALUES ?s"
   s" t:1" ALL-OR-NONE
   s" { ?s rdfs:label ?l . ?x rdfs:label ?m FILTER(RAND() < 0.5) } VALUES (?s ?x)"
   s" (t:1 t:2)" ALL-OR-NONE
   s" { SELECT ?s ?x WHERE { ?s rdfs:label ?l . ?x rdfs:label ?m FILTER(RAND() < 0.5) } } VALUES (?s ?x)"
   s" (t:1 t:2)" ALL-OR-NONE
   s" ?s rdfs:label ?l . ?x rdfs:label ?m OPTIONAL { t:4 t:22 ?n FILTER(RAND() < 0.5) } FILTER(BOUND(?n)) VALUES (?s ?x)"
   s" (t:1 t:2)" ALL-OR-NONE
   s" { ?s rdfs:label ?l . ?x rdfs:label ?z FILTER EXISTS { { ?s rdfs:label ?m FILTER(RAND() < 0.5) } ?x rdfs:label ?y } } VALUES (?s ?x)"
   s" (t:1 t:2)" ALL-OR-NONE
   [: VOLATILE-SLICE ;] ARENA:WITH ;

: +N ( ^VEC:vector<u8> str n -- )
   {: q:^ t:str n:n :} t q VEC:APPEND n FMT:INT$ q VEC:APPEND ;

\ `BIND(IF(?vK = 1, ?vK, 2) AS ?vL)`, K n and L the next.
: +DOUBLE ( ^VEC:vector<u8> n -- )
   {: q:^ n:n :}
   q s"  BIND(IF(?v" n +N q s"  = 1, ?v" n +N
   q s" , 2) AS ?v" n 1+ +N s" )" q VEC:APPEND ;

\ UNMET-ROWS's check of the document, its parameter: how many rows the bindings
\ hold, how many of those are not expected and how many expected are missing.
: UNMET-CHECK ( -- str )
   s" with got as (select b->'s'->>'value' s, b->'m'->>'value' m, b->'w'->>'value' w from jsonb_array_elements($1::jsonb->'results'->'bindings') b), o as (select i, 'urn:test:'||(100000+i) s, case when i%2=0 then 'urn:test:'||(100000+i) end m from generate_series(1,10000) i), want as (select s, m, i::text w from o where i%4=0 union all select s, s, null from o where i%3=0 and i<>6 union all select s, m, null from o where i%4<>0 and (i%3<>0 or i=6)) select concat_ws(' ', (select count(*) from got), (select count(*) from (select * from got except all select * from want) x), (select count(*) from (select * from want except all select * from got) y))" ;

\ PostgreSQL estimates the 10,000 nodes as one row (two equalities, 0.005 each),
\ so it would find those with no row in met by a scan of met for each.
: UNMET-ROWS-IN ( ^ARENA:arena -- )
   {: a:^ :}
   s" optional union of an underestimated outer set" T-LABEL
   s" begin" a SETTING
   s" insert into sparql_test.node select 100000+i, 'Unit', 12 from generate_series(1,10000) i"
   a SETTING
   s" insert into sparql_test.edge select 100000+i, 22, 100000+i from generate_series(2,10000,2) i"
   a SETTING
   s" insert into sparql_test.value select 100000+i, 30, i from generate_series(4,10000,4) i"
   a SETTING
   s" insert into sparql_test.edge select 100000+i, 21, 100000+i from generate_series(3,10000,3) i"
   a SETTING
   s" create index on sparql_test.edge (s)" a SETTING
   s" create index on sparql_test.value (s)" a SETTING
   s" analyze sparql_test.edge, sparql_test.value" a SETTING
   s" SELECT ?s ?m ?w WHERE { ?s rdfs:label 'Unit' ; a t:12 OPTIONAL { ?s t:22 ?m } OPTIONAL { { ?s t:30 ?w } UNION { ?s t:21 ?m } FILTER(?s != t:100006) } }"
   s" 16777216" a STORE {: q:str store:^ :}
   q store a ANSWER-ON nip {: doc:^ :}
   doc $ s" {" STR:STARTS-WITH? dup TTRUE 0= if doc $ type cr then
   a TEXT-VEC {: out:^ :}
   UNMET-CHECK doc $ out RUN-TEXT TTRUE
   out $ s" 10833 0 0" T$=
   s" ANALYZE, TIMING OFF" q store a PLAN-ON {: plan:^ :}
   a TEXT-VEC {: most:^ :}
   \ The most rows a node of the plan makes and drops, over its loops.
   s\" select ceil(max((select sum(v::numeric) from jsonb_each_text(n) e(k,v) where k='Actual Rows' or k like 'Rows Removed by %')*(n->>'Actual Loops')::numeric))::text from jsonb_path_query($1::jsonb,'strict $.** ? (exists(@.\"Actual Loops\"))') n"
   plan $ most RUN-TEXT TTRUE
   most $ JSON:PARSE JSON:>N 1000000 < dup TTRUE 0= if plan $ type cr then
   s" rollback" a SETTING
   s" vacuum sparql_test.node, sparql_test.edge, sparql_test.value" a SETTING ;

\ The store, its label source read from a view with a column n.
: SHADOW-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(s,'{sources,0,from}',to_jsonb('sparql_test.shadow'::text))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ An OPTIONAL union inside FILTER EXISTS, under a FROM item with a column n.
: SHADOWED-ROWS-IN ( ^ARENA:arena -- )
   {: a:^ :}
   s" begin" a SETTING
   s" create view sparql_test.shadow as select id, label, kind, id as n from sparql_test.node"
   a SETTING
   s" insert into sparql_test.node values (200001,'Shadowed',12),(200002,'Shadowed',12),(200003,'Shadowed',12)"
   a SETTING
   s" insert into sparql_test.edge select 200000+i, 24, 200010+i from generate_series(1,3) i"
   a SETTING
   s" insert into sparql_test.value values (200011,30,5)" a SETTING
   s" insert into sparql_test.edge values (200012,21,200012)" a SETTING
   s" SELECT ?s WHERE { ?s rdfs:label 'Shadowed' FILTER EXISTS { ?s t:24 ?o OPTIONAL { { ?o t:30 ?w } UNION { ?o t:21 ?m } } FILTER(!BOUND(?w)) } }"
   a SHADOW-STORE a ANSWER-ON nip {: doc:^ :}
   doc $ s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:200002'}},{'s':{'type':'uri','value':'urn:test:200003'}}]}}"
   a UNQUOTE $ a false SAME? dup TTRUE 0= if doc $ type cr then
   s" rollback" a SETTING ;

: UNMET-ROWS ( -- )
   [: UNMET-ROWS-IN ;] ARENA:WITH [: SHADOWED-ROWS-IN ;] ARENA:WITH ;

\ The store's description with one more source, the JSON text.
: HOST-STORE ( str ^ARENA:arena -- ^texts )
   {: src:str a:^ :}
   a TEXT-VEC {: sql:^ :}
   s" select jsonb_set(s,'{sources}',(s->'sources')||jsonb_build_array($h$"
   sql VEC:APPEND  src sql VEC:APPEND
   s" $h$::jsonb))::text from sparql_test.store($1::bigint) s" sql VEC:APPEND
   sql $ s" 1048576" a KEYED-STORE ;

\ A source of urn:test:90 from F, its subject column id, its object label.
: LABEL-SOURCE ( str ^ARENA:arena -- str )
   {: f:str a:^ :}
   a TEXT-VEC {: out:^ :}
   s\" {\"from\": \"" out VEC:APPEND  f out VEC:APPEND
   s\" \", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:test:90\"}}, \"o\": {\"col\": \"label\", \"shape\": \"string\", \"indexed\": true}}"
   out VEC:APPEND  out $ ;

\ A source of urn:test:91 from F, its subject column s, its object o.
: NEAR-SOURCE ( str ^ARENA:arena -- str )
   {: f:str a:^ :}
   a TEXT-VEC {: out:^ :}
   s\" {\"from\": \"" out VEC:APPEND  f out VEC:APPEND
   s\" \", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:test:91\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}"
   out VEC:APPEND  out $ ;

\ On HOST-STORE of the source the query's statement reads F through its
\ head, and answers the expected document, or fails with the text w.
: HOST-CASE ( str str str str ^ARENA:arena -- )
   {: q:str src:str f:str w:str a:^ :}
   q src a HOST-STORE a ANSWER-ON {: sql:^ doc:^ :}
   a TEXT-VEC {: h:^ :}
   s" AS NOT MATERIALIZED (SELECT * FROM " h VEC:APPEND  f h VEC:APPEND
   s" )" h VEC:APPEND
   sql $ h $ STR:COUNT-SUB 1 T=
   w s" {" STR:STARTS-WITH? if
      doc $ w a UNQUOTE $ a false SAME? dup TTRUE 0= if doc $ type cr then
   else doc $ w T$= then ;

\ A head reads no name the statement makes: a call of v0, x.k or k, each in
\ scope where its source is read, fails naming it; a head's own names answer.
: HOST-NAMES-IN ( ^ARENA:arena -- )
   {: a:^ :}
   s" create schema sparql_hcc" a SETTING
   s" create function sparql_hcc.tag(x anyelement) returns table(id bigint, label text) language sql as $$ select 2::bigint, 'call of '||x $$"
   a SETTING
   s" create function sparql_hcc.near(x jsonb) returns table(s bigint, o bigint) language sql as $$ select sparql_test.id(x), sparql_test.id(x) $$"
   a SETTING
   s" create function sparql_hcc.near(x bigint) returns table(s bigint, o bigint) language sql as $$ select x, x $$"
   a SETTING
   s" create function sparql_hcc.u(x bigint) returns table(id bigint, label text) language sql as $$ select x, 'u of '||x $$"
   a SETTING
   s" SELECT ?s ?l WHERE { VALUES ?s { t:2 } ?s t:90 ?l }" {: valued:str :}
   s" SELECT ?s ?o WHERE { VALUES ?s { t:77 } ?s t:20* ?o }" {: walked:str :}
   s" sparql_hcc.tag(v0)" {: tag:str :}
   valued tag a LABEL-SOURCE tag s\" 42703: column \"v0\" does not exist"
   a HOST-CASE
   s" sparql_hcc.near(x.k)" {: xk:str :}
   walked xk a NEAR-SOURCE xk
   s\" 42P01: missing FROM-clause entry for table \"x\"" a HOST-CASE
   s" sparql_hcc.near(k)" {: k:str :}
   walked k a NEAR-SOURCE k s\" 42703: column \"k\" does not exist"
   a HOST-CASE
   s" (SELECT v0 AS id, k AS label FROM (VALUES (2::bigint, true, 'own'), (3, false, 'not')) AS d(v0, ok, k) WHERE ok)"
   {: own:str :}
   valued own a LABEL-SOURCE own
   s" {'head':{'vars':['s','l']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:2'},'l':{'type':'literal','value':'own'}}]}}"
   a HOST-CASE
   s" (SELECT * FROM sparql_hcc.u(2) AS u)" {: u:str :}
   valued u a LABEL-SOURCE u
   s" {'head':{'vars':['s','l']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:2'},'l':{'type':'literal','value':'u of 2'}}]}}"
   a HOST-CASE
   s" drop schema sparql_hcc cascade" a SETTING ;

: HOST-NAMES ( -- ) [: HOST-NAMES-IN ;] ARENA:WITH ;

\ The KB PostgreSQL takes to plan the query on the store.
: KB-ON ( ^VEC:vector<u8> ^texts ^ARENA:arena -- n )
   {: q:^ st:^ a:^ :}
   s" MEMORY" q $ st a PLAN-ON {: plan:^ :}
   a TEXT-VEC {: kb:^ :}
   s" select $1::jsonb#>>'{0,Planning,Memory Used}'" plan $ kb RUN-TEXT TTRUE
   kb $ JSON:PARSE JSON:>N ;

\ The query answers ?v14 1. PostgreSQL would copy a BIND it pulls up into each
\ read, 2^14 in all, then fold them to a constant: only planning memory shows it.
: CHAIN ( ^VEC:vector<u8> ^ARENA:arena -- )
   {: q:^ a:^ :}
   q $ s" {'head':{'vars':['v14']},'results':{'bindings':[{'v14':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   a false EXPECT-IN
   q s" 1048576" a STORE a KB-ON 20000 < TTRUE ;

\ BINDs of one group, and of groups each nested in the next.
: CHAINS-IN ( ^ARENA:arena -- )
   {: a:^ :}
   a TEXT-VEC {: q:^ :}
   s" SELECT ?v14 WHERE { VALUES ?v0 { 1 }" q VEC:APPEND
   14 0 do q i +DOUBLE loop
   s"  }" q VEC:APPEND q a CHAIN
   a TEXT-VEC {: g:^ :}
   s" SELECT ?v14 WHERE" g VEC:APPEND
   14 0 do s"  {" g VEC:APPEND loop
   s"  VALUES ?v0 { 1 }" g VEC:APPEND
   14 0 do g i +DOUBLE s"  }" g VEC:APPEND loop
   g a CHAIN ;

\ A chain of BINDs each reading the one before it twice.
: CHAINS ( -- ) [: CHAINS-IN ;] ARENA:WITH ;

\ The query answers ?v -1493, its 3,003 operators taken left to right.
: OPERATOR-RUN-IN ( ^ARENA:arena -- )
   {: a:^ :}
   a TEXT-VEC {: q:^ :}
   s" SELECT ?v WHERE { VALUES ?w { 7 } BIND(?w * 6 / 3 / 2" q VEC:APPEND
   1500 0 do s"  - 2 + 1" q VEC:APPEND loop
   s"  AS ?v) }" q VEC:APPEND
   q $ s" {'head':{'vars':['v']},'results':{'bindings':[{'v':{'type':'literal','value':'-1493','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}}]}}"
   a false EXPECT-IN ;

\ A run of more operators than PostgreSQL's parser nests calls.
: OPERATOR-RUN ( -- ) [: OPERATOR-RUN-IN ;] ARENA:WITH ;

: FILE-TEXT ( str ^ARENA:arena -- ^VEC:vector<u8> )
   {: path:str a:^ :}
   a TEXT-VEC {: text:^ :} path text FS:READ-FILE+ TTRUE text ;

\ Zen's store and keys, with sparql_test's shape where both have one.
: ZEN-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   a TEXT-VEC {: store:^ :}
   s" select jsonb_set(w,'{shapes}',(w->'shapes')||(sparql_test.store()->'shapes'))::text from (select $1::jsonb) as x(w)"
   s" test/sparql/wide-store.json" a FILE-TEXT $ store RUN-TEXT TTRUE
   store s" test/sparql/wide-keys.json" a FILE-TEXT a STORE-TEXTS ;

\ What ZEN-STORE reads zen:has and urn:zen:choice from.
: ZEN-TABLES ( ^ARENA:arena -- )
   {: a:^ :}
   s" create schema knowledge" a SETTING
   s" create function knowledge.sparql_json_term(v jsonb) returns jsonb language sql immutable as $$ select case when v is not null then jsonb_object(array['type','literal','value',v::text,'datatype','http://www.w3.org/1999/02/22-rdf-syntax-ns#JSON']) end $$"
   a SETTING
   s" create table knowledge.sparql_direct as select g as s, g as p, g as predicate, g as o_ref, g::text as o_text, g::numeric as o_number, true as o_bool, daterange('2020-01-01','2020-01-02') as o_date, now() as o_instant, '{}'::jsonb as o_json from generate_series(1::bigint,100) g"
   a SETTING
   s" create index on knowledge.sparql_direct (s)" a SETTING
   s" create table knowledge.sparql_choice as select g as id, g::text as choice from generate_series(1::bigint,100) g"
   a SETTING
   s" create index on knowledge.sparql_choice (id)" a SETTING
   s" analyze knowledge.sparql_direct, knowledge.sparql_choice" a SETTING ;

\ An EXISTS of a chain of n zen:has, each object filtered.
: EXISTS-FILTERS ( ^VEC:vector<u8> n -- )
   {: q:^ n:n :}
   s" SELECT * WHERE { ?s <zen:has> ?o0 FILTER EXISTS {" q VEC:APPEND
   n 0 ?do
      q s"  ?o" i +N q s"  <zen:has> ?o" i 1+ +N
      q s"  . FILTER(?o" i 1+ +N q s"  != 1 && ?o" i 1+ +N
      s"  != 2)" q VEC:APPEND
   loop s"  } }" q VEC:APPEND ;

\ EXISTS-FILTERS's chain, each step in a FILTER EXISTS of the one before.
: EXISTS-NEST ( ^VEC:vector<u8> n -- )
   {: q:^ n:n :}
   s" SELECT * WHERE { ?s <zen:has> ?o0" q VEC:APPEND
   n 0 ?do
      q s"  FILTER EXISTS { ?o" i +N q s"  <zen:has> ?o" i 1+ +N
      q s"  . FILTER(?o" i 1+ +N q s"  != 1 && ?o" i 1+ +N
      s"  != 2)" q VEC:APPEND
   loop
   n 0 ?do s"  }" q VEC:APPEND loop  s"  }" q VEC:APPEND ;

\ n MINUSes of one column, each of nine FILTERs.
: MINUS-FILTERS ( ^VEC:vector<u8> n -- )
   {: q:^ n:n :}
   s" PREFIX z: <urn:zen:> SELECT * WHERE{?s z:choice ?o " q VEC:APPEND
   n 0 ?do
      s" MINUS{?s z:choice ?o " q VEC:APPEND
      9 0 do q s" FILTER(?o!=" i +N s" )" q VEC:APPEND loop
      s" }" q VEC:APPEND
   loop s" }" q VEC:APPEND ;

\ n reads of the predicate joined on ?s.
: +STAR-READS ( ^VEC:vector<u8> n str -- )
   {: q:^ n:n p:str :}
   n 0 ?do
      s"  ?s " q VEC:APPEND p q VEC:APPEND q s"  ?o" i +N
      s"  ." q VEC:APPEND
   loop ;

: STAR ( ^VEC:vector<u8> n str -- )
   {: q:^ n:n p:str :}
   s" SELECT * WHERE {" q VEC:APPEND  q n p +STAR-READS  s"  }" q VEC:APPEND ;

\ A UNION of two stars of n zen:has.
: UNION-STARS ( ^VEC:vector<u8> n -- )
   {: q:^ n:n :}
   s" SELECT * WHERE { {" q VEC:APPEND  q n s" <zen:has>" +STAR-READS
   s"  } UNION {" q VEC:APPEND  q n s" <zen:has>" +STAR-READS
   s"  } }" q VEC:APPEND ;

\ SELECT DISTINCT * of a star of n zen:has.
: DISTINCT-STAR ( ^VEC:vector<u8> n -- )
   {: q:^ n:n :}
   s" SELECT DISTINCT * WHERE {" q VEC:APPEND  q n s" <zen:has>" +STAR-READS
   s"  }" q VEC:APPEND ;

: SIZED ( n [ ^VEC:vector<u8> n -- ] ^ARENA:arena -- ^VEC:vector<u8> )
   {: n:n make a:^ :} a TEXT-VEC {: q:^ :} q n make execute q ;

: SIZED-SQL
   ( n [ ^VEC:vector<u8> n -- ] ^texts ^ARENA:arena -- ^VEC:vector<u8> bool )
   {: n:n make st:^ a:^ :}
   n make a SIZED $ a PREFIXED $ st a COMPILED ;

\ A size that compiles on the store, and the next does not.
: LARGEST ( [ ^VEC:vector<u8> n -- ] ^texts ^ARENA:arena -- n )
   {: make st:^ a:^ :}
   1 begin dup make st a SIZED-SQL nip while 2 * repeat
   dup 2 / swap
   begin 2dup swap - 1 > while
      2dup + 2 / dup make st a SIZED-SQL nip
      if rot drop swap else nip then
   repeat drop ;

\ The largest query a limit lets compile plans within 64 MB.
: LARGEST-PLANS ( str [ ^VEC:vector<u8> n -- ] ^texts ^ARENA:arena -- )
   {: name:str make st:^ a:^ :}
   make st a LARGEST {: n:n :}
   name T-LABEL
   n 1+ make st a SIZED-SQL TFALSE {: sql:^ :}
   sql $ s"  at most " STR:CONTAINS? dup TTRUE 0= if sql $ type cr then
   n make a SIZED st a KB-ON {: kb:n :}
   name T-LABEL
   kb 65536 < dup TTRUE 0= if n . kb . then ;

: LARGEST-SHAPES-IN ( ^ARENA:arena -- )
   {: a:^ :}
   s" begin" a SETTING
   a ZEN-TABLES a ZEN-STORE {: st:^ :}
   s" an EXISTS of filters" [: EXISTS-FILTERS ;] st a LARGEST-PLANS
   s" a nest of EXISTS" [: EXISTS-NEST ;] st a LARGEST-PLANS
   s" MINUSes of filters" [: MINUS-FILTERS ;] st a LARGEST-PLANS
   s" a star of one column" [: s" <urn:zen:choice>" STAR ;]
   st a LARGEST-PLANS
   s" a star of zen:has" [: s" <zen:has>" STAR ;] st a LARGEST-PLANS
   s" a UNION of two stars" [: UNION-STARS ;] st a LARGEST-PLANS
   s" a SELECT DISTINCT * star" [: DISTINCT-STAR ;] st a LARGEST-PLANS
   s" rollback" a SETTING ;

: LARGEST-SHAPES ( -- ) [: LARGEST-SHAPES-IN ;] ARENA:WITH ;

\ Appends `?s <urn:zen:evidence> ?oK`, then for K under d an OPTIONAL over
\ the union of the same from K+1 and `?s <urn:zen:assertion> ?xK`.
: +LEVEL ( ^VEC:vector<u8> n n -- )
   {: q:^ k:n d:n :}
   q s" ?s <urn:zen:evidence> ?o" k +N
   k d = if exit then
   s"  OPTIONAL { { " q VEC:APPEND q k 1+ d RECURSE
   q s"  } UNION { ?s <urn:zen:assertion> ?x" k +N s"  } }" q VEC:APPEND ;

: LEVELS-IN ( ^ARENA:arena -- )
   {: a:^ :}
   a TEXT-VEC {: q:^ :}
   s" SELECT * WHERE { " q VEC:APPEND q 0 12 +LEVEL s"  }" q VEC:APPEND
   s" 12 levels of OPTIONAL over a union" T-LABEL
   q $ s" 1048576" a STORE a COMPILED {: sql:^ ok:bool :}
   ok TTRUE sql $ STR:LEN 60000 < TTRUE ;

\ An OPTIONAL over a union whose branch holds the next reads each branch
\ once: the statement does not double per level.
: LEVELS ( -- ) [: LEVELS-IN ;] ARENA:WITH ;

\ The query counts ?n 2.
: TWO ( str -- )
   s" {'head':{'vars':['n']},'results':{'bindings':[{'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   EXPECT ;

\ Each solution has a UUID of its own, whatever else it joins.
: UUIDS ( -- )
   s" SELECT (COUNT(DISTINCT ?u) AS ?n) WHERE { VALUES ?s { 1 2 } BIND(STRUUID() AS ?u) }"
   TWO
   s" SELECT (COUNT(DISTINCT ?u) AS ?n) WHERE { ?s rdfs:label ?l BIND(IF(BOUND(?s), STRUUID(), UUID()) AS ?u) ?x t:20 ?s }"
   TWO
   s" SELECT (COUNT(DISTINCT ?id) AS ?n) WHERE { { SELECT ?s (STRUUID() AS ?id) WHERE { VALUES ?s { 1 2 } } } }"
   TWO ;

\ A BIND that calls RAND is evaluated once per solution; one whose term
\ spells RAND's SQL is copied.
: VOLATILE-BINDS ( -- )
   s" SELECT (COUNT(*) AS ?n) WHERE { VALUES ?s { 1 2 } BIND(RAND() AS ?r) FILTER(?r = ?r) }"
   TWO
   s" SELECT ?x WHERE { ?s t:93 ?o BIND(STR(?o) AS ?x) }"
   s" sparql.rand(" s"  AS MATERIALIZED"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'literal','value':'sparql.rand('}}]}}"
   SPELLED-ALONE ;

\ `?s t:30 ?w`, a BIND of ?x calling STRUUID, the filters, ORDER BY ?x:
\ answers the statement, the document and the end of the BIND's CTE.
: FENCED ( str ^ARENA:arena -- ^VEC:vector<u8> ^VEC:vector<u8> n )
   {: filters:str a:^ :}
   a TEXT-VEC {: q:^ :}
   s" SELECT ?s WHERE { ?s t:30 ?w BIND(CONCAT(STR(?w), STRUUID()) AS ?x)"
   q VEC:APPEND  filters q VEC:APPEND
   s"  } ORDER BY ?x" q VEC:APPEND
   q $ s" 1048576" a ANSWER {: sql:^ doc:^ :}
   sql $ s"  SELECT * FROM t2)" 0 OFFSET {: end:n :}
   end sql $ STR:LEN < TTRUE
   s" sparql.relation('<'," {: test:str :}
   sql $ test 0 OFFSET end < TTRUE
   sql $ test end OFFSET sql $ STR:LEN T=
   sql doc end ;

: FENCES-IN ( ^ARENA:arena -- )
   {: a:^ :}
   s"  FILTER(?w < 100)" a FENCED drop {: doc:^ :} drop
   doc $ s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:4'}}]}}"
   a UNQUOTE $ a false SAME? TTRUE
   s"  FILTER(?w < 100) FILTER(STRSTARTS(?x, '1'))" a FENCED
   {: sql:^ doc:^ end:n :}
   sql $ s" sparql.strstarts(" end OFFSET sql $ STR:LEN < TTRUE
   doc $ s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}}]}}"
   a UNQUOTE $ a false SAME? TTRUE ;

\ An EXISTS of ?c, bound after the BIND, holds after the BIND's CTE:
\ inside it, ?c is free and 4 passes too.
: FENCES-EXISTS ( ^ARENA:arena -- )
   {: a:^ :}
   s"  FILTER(?w < 100) ?s t:20 ?c FILTER EXISTS { ?c t:21 t:2 }"
   a FENCED {: sql:^ doc:^ end:n :}
   sql $ s" EXISTS (SELECT 1" 0 OFFSET {: at:n :}
   end at < TTRUE at sql $ STR:LEN < TTRUE
   doc $ s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}}]}}"
   a UNQUOTE $ a false SAME? TTRUE ;

\ A FILTER of variables bound before an evaluated BIND holds inside the
\ BIND's CTE, once; one that reads the BIND's variable holds after it.
: FENCES ( -- ) [: dup FENCES-IN FENCES-EXISTS ;] ARENA:WITH ;

\ Inline VALUES joins a native column, UNDEF matching any term; no rows is
\ no solution; a trailing VALUES joins the groups.
: DATA-BLOCKS ( -- )
   s" SELECT ?s ?l WHERE { VALUES (?s ?l) { (t:1 UNDEF) (t:3 'Spindle') (UNDEF 'Bolt') (t:2 'Lathe') } ?s rdfs:label ?l }"
   s" {'head':{'vars':['s','l']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'l':{'type':'literal','value':'Lathe'}},{'s':{'type':'uri','value':'urn:test:3'},'l':{'type':'literal','value':'Spindle'}},{'s':{'type':'uri','value':'urn:test:4'},'l':{'type':'literal','value':'Bolt'}}]}}"
   EXPECT
   s" SELECT ?s WHERE { ?s a t:10 VALUES ?s { } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[]}}"
   EXPECT
   s" SELECT ?o (COUNT(*) AS ?n) WHERE { ?s t:20 ?o } GROUP BY ?o VALUES ?o { t:2 t:3 }"
   s" {'head':{'vars':['o','n']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:2'},'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   EXPECT ;

\ Each branch of a union tests a joined VALUES column's terms as the join
\ does, 0.250 being no 0.25; a repeat repeats solutions, an UNDEF tests none.
: BRANCH-SETS ( -- )
   s" SELECT ?s ?l WHERE { VALUES ?l { 'Lathe' 'Mill' 'Lathe' t:10 5 } { ?m rdfs:label ?l . ?s t:20 ?m } UNION { ?s rdfs:label ?l FILTER NOT EXISTS { ?s t:20 ?x } } }"
   s" label = ANY(ARRAY(SELECT sparql_test.string(" 2
   s" {'head':{'vars':['s','l']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'l':{'type':'literal','value':'Lathe'}},{'s':{'type':'uri','value':'urn:test:5'},'l':{'type':'literal','value':'Lathe'}},{'s':{'type':'uri','value':'urn:test:1'},'l':{'type':'literal','value':'Lathe'}},{'s':{'type':'uri','value':'urn:test:3'},'l':{'type':'literal','value':'Lathe'}},{'s':{'type':'uri','value':'urn:test:5'},'l':{'type':'literal','value':'Lathe'}},{'s':{'type':'uri','value':'urn:test:1'},'l':{'type':'literal','value':'Lathe'}},{'s':{'type':'uri','value':'urn:test:4'},'l':{'type':'literal','value':'Mill'}},{'s':{'type':'uri','value':'urn:test:2'},'l':{'type':'literal','value':'Mill'}}]}}"
   TIMES
   s" SELECT ?s ?l WHERE { VALUES ?l { 'Lathe' t:10 } { ?m rdfs:label ?l . ?s t:20 ?m } UNION { ?s a ?l FILTER NOT EXISTS { ?s t:20 ?x } } }"
   s" kind = ANY(ARRAY(SELECT sparql_test.id(" 1
   s" {'head':{'vars':['s','l']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'l':{'type':'literal','value':'Lathe'}},{'s':{'type':'uri','value':'urn:test:5'},'l':{'type':'literal','value':'Lathe'}},{'s':{'type':'uri','value':'urn:test:1'},'l':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:2'},'l':{'type':'uri','value':'urn:test:10'}}]}}"
   TIMES
   s" SELECT ?s ?l WHERE { VALUES (?l ?s) { ('Lathe' t:3) (UNDEF t:4) } { ?m rdfs:label ?l . ?s t:20 ?m } UNION { ?s rdfs:label ?l FILTER NOT EXISTS { ?s t:20 ?x } } }"
   s" label = ANY(" 0
   s" {'head':{'vars':['s','l']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'l':{'type':'literal','value':'Lathe'}},{'s':{'type':'uri','value':'urn:test:4'},'l':{'type':'literal','value':'Mill'}}]}}"
   TIMES
   s" SELECT ?s ?v WHERE { VALUES ?v { 'a' t:1 '0.250'^^<http://www.w3.org/2001/XMLSchema#decimal> } { ?s t:80 ?v } UNION { ?v t:80 ?s } }"
   s" o_num = ANY(ARRAY(SELECT sparql_test.number(" 1
   s" {'head':{'vars':['s','v']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'v':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:41'},'v':{'type':'literal','value':'a'}}]}}"
   TIMES ;

\ A one-variable VALUES of distinct IRIs one slot reads is a keyed IN; a
\ repeat, UNDEF, two variables, a typed literal or an OPTIONAL keeps a table.
: RESTRICTING-VALUES ( -- )
   s" SELECT ?s ?o WHERE { VALUES ?p { t:70 t:72 } ?s ?p ?o }"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'o':{'type':'uri','value':'urn:test:41'}},{'s':{'type':'uri','value':'urn:test:42'},'o':{'type':'uri','value':'urn:test:43'}}]}}"
   FACT-RESTRICTED
   s" SELECT ?s ?o WHERE { ?s ?p ?o FILTER(?p IN (t:70, t:72)) }"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'o':{'type':'uri','value':'urn:test:41'}},{'s':{'type':'uri','value':'urn:test:42'},'o':{'type':'uri','value':'urn:test:43'}}]}}"
   EXPECT
   s" SELECT ?p WHERE { VALUES ?p { t:70 } t:42 ?p t:43 }"
   s" {'head':{'vars':['p']},'results':{'bindings':[{'p':{'type':'uri','value':'urn:test:70'}}]}}"
   FACT-RESTRICTED
   s" SELECT ?p WHERE { VALUES ?p { t:70 t:70 } t:42 ?p t:43 }" s" FROM (VALUES"
   s" {'head':{'vars':['p']},'results':{'bindings':[{'p':{'type':'uri','value':'urn:test:70'}},{'p':{'type':'uri','value':'urn:test:70'}}]}}"
   [: FACT-STORE ;] HOLDS-ON
   s" SELECT ?p WHERE { VALUES ?p { t:70 UNDEF } t:42 ?p t:43 }" s" FROM (VALUES"
   s" {'head':{'vars':['p']},'results':{'bindings':[{'p':{'type':'uri','value':'urn:test:70'}},{'p':{'type':'uri','value':'urn:test:70'}}]}}"
   [: FACT-STORE ;] HOLDS-ON
   s" SELECT ?p ?o WHERE { VALUES (?p ?o) { (t:70 t:43) (t:71 t:40) } t:42 ?p ?o }"
   s" FROM (VALUES"
   s" {'head':{'vars':['p','o']},'results':{'bindings':[{'p':{'type':'uri','value':'urn:test:70'},'o':{'type':'uri','value':'urn:test:43'}}]}}"
   [: FACT-STORE ;] HOLDS-ON
   s" SELECT ?p ?x WHERE { VALUES ?p { t:71 } ?x ?p ?y }"
   s" {'head':{'vars':['p','x']},'results':{'bindings':[{'p':{'type':'uri','value':'urn:test:71'},'x':{'type':'uri','value':'urn:test:43'}}]}}"
   FACT-RESTRICTED
   s" SELECT ?p ?x WHERE { VALUES ?p { t:71 } OPTIONAL { ?s ?p t:41 } ?x ?p ?y }"
   s" FROM (VALUES"
   s" {'head':{'vars':['p','x']},'results':{'bindings':[{'p':{'type':'uri','value':'urn:test:71'},'x':{'type':'uri','value':'urn:test:43'}}]}}"
   [: FACT-STORE ;] HOLDS-ON
   s" SELECT ?w WHERE { VALUES ?s { t:3 } ?s t:30 ?w }" s" FROM (VALUES" 0
   s" {'head':{'vars':['w']},'results':{'bindings':[{'w':{'type':'literal','value':'12','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   ON-VALUES
   s" SELECT ?s WHERE { VALUES ?w { 12 } ?s t:30 ?w }" s" FROM (VALUES"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}}]}}"
   [: VALUE-STORE ;] HOLDS-ON
   s" SELECT ?p ?s WHERE { VALUES ?p { t:70 t:72 } OPTIONAL { ?s ?p t:43 } }"
   s" FROM (VALUES"
   s" {'head':{'vars':['p','s']},'results':{'bindings':[{'p':{'type':'uri','value':'urn:test:70'},'s':{'type':'uri','value':'urn:test:42'}},{'p':{'type':'uri','value':'urn:test:72'}}]}}"
   HOLDS ;

\ SELECT's expressions; a later one reads an earlier one's variable.
: PROJECTIONS ( -- )
   s" SELECT ?s (?w * 2 AS ?d) (?d + 1 AS ?e) WHERE { ?s t:30 ?w FILTER(?w < 100) }"
   s" {'head':{'vars':['s','d','e']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'d':{'type':'literal','value':'24','datatype':'http://www.w3.org/2001/XMLSchema#integer'},'e':{'type':'literal','value':'25','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:4'},'d':{'type':'literal','value':'0.5','datatype':'http://www.w3.org/2001/XMLSchema#decimal'},'e':{'type':'literal','value':'1.5','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}}]}}"
   EXPECT
   s" SELECT ?s (?x AS ?x) WHERE { ?s t:20 ?o }"
   s" {'head':{'vars':['s','x']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:4'}},{'s':{'type':'uri','value':'urn:test:5'}}]}}"
   EXPECT ;

: GROUPING ( -- )
   s" SELECT ?o (COUNT(*) AS ?n) (COUNT(?s) AS ?m) WHERE { ?s t:20 ?o } GROUP BY ?o"
   s" {'head':{'vars':['o','n','m']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:1'},'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'},'m':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'o':{'type':'uri','value':'urn:test:2'},'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'},'m':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   EXPECT
   s" SELECT (COUNT(*) AS ?n) WHERE { ?s t:20 t:4 }"
   s" {'head':{'vars':['n']},'results':{'bindings':[{'n':{'type':'literal','value':'0','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   EXPECT
   s" SELECT ?o (COUNT(*) AS ?n) WHERE { ?s t:20 ?o } GROUP BY ?o HAVING (COUNT(*) > 1)"
   s" {'head':{'vars':['o','n']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:1'},'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   EXPECT ;

\ A key whose test the store's shapes decide is one group where a solution
\ is, none where none is.
: DECIDED-KEYS ( -- )
   \ The branches' partial groups regroup.
   s" SELECT ?k (COUNT(*) AS ?n) WHERE { ?s rdfs:label ?l } GROUP BY (isIRI(?s) AS ?k)"
   s" {'head':{'vars':['k','n']},'results':{'bindings':[{'k':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'n':{'type':'literal','value':'12','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   EXPECT
   s" SELECT ?k (COUNT(*) AS ?n) WHERE { { ?s rdfs:label ?l BIND(isIRI(?s) AS ?k) } UNION { ?s rdfs:label ?l BIND(isLiteral(?s) AS ?k) } UNION { ?s rdfs:label ?l } } GROUP BY ?k"
   s" {'head':{'vars':['k','n']},'results':{'bindings':[{'k':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'n':{'type':'literal','value':'12','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'k':{'type':'literal','value':'false','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'n':{'type':'literal','value':'12','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'n':{'type':'literal','value':'12','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   EXPECT
   \ ?g is apart: each graph's branch holds its own groups.
   s" SELECT ?g ?k (SUM(STRLEN(STR(?o))) AS ?n) WHERE { GRAPH ?g { ?s ?p ?o } } GROUP BY ?g (isIRI(?s) AS ?k)"
   s" {'head':{'vars':['g','k','n']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'},'k':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'n':{'type':'literal','value':'9','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'g':{'type':'uri','value':'urn:test:7'},'k':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'},'n':{'type':'literal','value':'20','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   EXPECT
   \ The solutions are grouped whole.
   s" SELECT DISTINCT ?j WHERE { ?s rdfs:label ?l BIND(isIRI(?s) AS ?k) BIND(?k AS ?j) }"
   s" {'head':{'vars':['j']},'results':{'bindings':[{'j':{'type':'literal','value':'true','datatype':'http://www.w3.org/2001/XMLSchema#boolean'}}]}}"
   EXPECT
   s" SELECT ?k (COUNT(*) AS ?n) WHERE { ?s rdfs:label ?l FILTER(?l = 'nope') BIND(isIRI(?s) AS ?k) } GROUP BY ?k"
   s" {'head':{'vars':['k','n']},'results':{'bindings':[]}}"
   EXPECT ;

\ GROUP_CONCAT's text past the byte limit fails though the document,
\ its length, fits.
: CONCAT-LIMIT-IN ( ^ARENA:arena -- )
   {: a:^ :}
   s" SELECT (STRLEN(GROUP_CONCAT(?l; SEPARATOR='xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx')) AS ?n) WHERE { ?s rdfs:label ?l }"
   {: q:str :}
   q 1048576 a ANSWER-WITHIN VEC:COUNT {: len:n :}
   q len a ANSWER-WITHIN $ s" 54000: " STR:STARTS-WITH? TTRUE ;

: CONCAT-LIMIT ( -- ) [: CONCAT-LIMIT-IN ;] ARENA:WITH ;

: AGGREGATES ( -- )
   s" SELECT (SUM(?w) AS ?t) (AVG(?w) AS ?a) WHERE { ?s t:30 ?w FILTER(?w IN (1200, 12)) }"
   s" {'head':{'vars':['t','a']},'results':{'bindings':[{'t':{'type':'literal','value':'1212','datatype':'http://www.w3.org/2001/XMLSchema#integer'},'a':{'type':'literal','value':'606','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}}]}}"
   EXPECT
   s" SELECT (SUM(?w) AS ?t) (AVG(?w) AS ?a) WHERE { ?s t:30 ?w }"
   s" {'head':{'vars':['t','a']},'results':{'bindings':[{'t':{'type':'literal','value':'2162.75','datatype':'http://www.w3.org/2001/XMLSchema#decimal'},'a':{'type':'literal','value':'540.6875','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}}]}}"
   EXPECT
   s" SELECT (MIN(?o) AS ?lo) (MAX(?o) AS ?hi) WHERE { t:1 ?p ?o }"
   s" {'head':{'vars':['lo','hi']},'results':{'bindings':[{'lo':{'type':'uri','value':'urn:test:10'},'hi':{'type':'literal','value':'Lathe'}}]}}"
   EXPECT
   s" SELECT (STRLEN(GROUP_CONCAT(DISTINCT ?o; SEPARATOR='||')) AS ?c) WHERE { ?s t:20 ?o }"
   s" {'head':{'vars':['c']},'results':{'bindings':[{'c':{'type':'literal','value':'22','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   EXPECT
   \ DISTINCT keeps 'a' and 'a'@en apart, though their values match.
   s" SELECT (GROUP_CONCAT(DISTINCT ?x; SEPARATOR=',') AS ?c) WHERE { VALUES ?x { 'a' 'a'@en 'a' } }"
   s" {'head':{'vars':['c']},'results':{'bindings':[{'c':{'type':'literal','value':'a,a'}}]}}"
   EXPECT
   \ An unbound value makes GROUP_CONCAT unbound, DISTINCT or not.
   s" SELECT (GROUP_CONCAT(?x) AS ?c) (GROUP_CONCAT(DISTINCT ?x) AS ?d) WHERE { VALUES ?x { 'a' UNDEF } }"
   s" {'head':{'vars':['c','d']},'results':{'bindings':[{}]}}"
   EXPECT
   s" SELECT ?o ?l WHERE { { SELECT ?o (MIN(?s) AS ?m) WHERE { ?s t:20 ?o } GROUP BY ?o } ?m rdfs:label ?l }"
   s"  IS NULL OR "
   s" {'head':{'vars':['o','l']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:1'},'l':{'type':'literal','value':'Spindle'}},{'o':{'type':'uri','value':'urn:test:2'},'l':{'type':'literal','value':'Bolt'}}]}}"
   WITHOUT
   \ A COALESCE with a constant argument is always bound.
   s" SELECT ?x WHERE { t:1 rdfs:label ?o BIND(COALESCE(?o, '') AS ?k) ?x rdfs:label ?k }"
   s"  IS NULL OR "
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'}}]}}"
   WITHOUT
   s" SELECT ?x WHERE { { SELECT ?k WHERE { t:1 rdfs:label ?o } GROUP BY (COALESCE(?o, '') AS ?k) } ?x rdfs:label ?k }"
   s"  IS NULL OR "
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'}}]}}"
   WITHOUT
   \ An OPTIONAL binds ?w; t:1's group leaves ?m unbound.
   s" SELECT ?o ?l WHERE { { SELECT ?o (MIN(?w) AS ?m) WHERE { ?s t:20 ?o OPTIONAL { ?s t:22 ?w } } GROUP BY ?o } ?m rdfs:label ?l ; a t:11 }"
   s"  IS NULL OR "
   s" {'head':{'vars':['o','l']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:1'},'l':{'type':'literal','value':'Spindle'}},{'o':{'type':'uri','value':'urn:test:1'},'l':{'type':'literal','value':'Bolt'}},{'o':{'type':'uri','value':'urn:test:2'},'l':{'type':'literal','value':'Bolt'}}]}}"
   HOLDS
   \ Without GROUP BY no solution is still one group.
   s" SELECT (MAX(?s) AS ?m) WHERE { ?s t:20 t:4 }"
   s" {'head':{'vars':['m']},'results':{'bindings':[{}]}}"
   EXPECT
   CONCAT-LIMIT ;

\ GROUP_CONCAT joins its values in its ORDER BY conditions' order.
: ORDERED-CONCATS ( -- )
   \ The second key orders the first one's ties.
   s" SELECT (GROUP_CONCAT(?l; SEPARATOR=','; ORDER BY DESC(?k) ?l) AS ?c) WHERE { ?s a ?k ; rdfs:label ?l ; t:30 ?w }"
   s" {'head':{'vars':['c']},'results':{'bindings':[{'c':{'type':'literal','value':'Bolt,Spindle,Lathe,Mill'}}]}}"
   EXPECT
   \ DISTINCT keeps each value's first place.
   s" SELECT (GROUP_CONCAT(DISTINCT ?n; SEPARATOR=','; ORDER BY ?l) AS ?c) WHERE { ?s a ?k ; rdfs:label ?l ; t:30 ?w . ?k rdfs:label ?n }"
   s" {'head':{'vars':['c']},'results':{'bindings':[{'c':{'type':'literal','value':'Part,Machine'}}]}}"
   EXPECT
   \ A key on a variable neither grouped nor projected.
   s" SELECT ?k (GROUP_CONCAT(?l; SEPARATOR=','; ORDER BY ?w) AS ?c) WHERE { ?s a ?k ; rdfs:label ?l ; t:30 ?w } GROUP BY ?k"
   s" {'head':{'vars':['k','c']},'results':{'bindings':[{'k':{'type':'uri','value':'urn:test:10'},'c':{'type':'literal','value':'Mill,Lathe'}},{'k':{'type':'uri','value':'urn:test:11'},'c':{'type':'literal','value':'Bolt,Spindle'}}]}}"
   EXPECT
   \ A path top down, by the depth a subquery counts.
   s" SELECT ?l (GROUP_CONCAT(STR(?a); SEPARATOR=' / '; ORDER BY ?d) AS ?p) WHERE { VALUES ?l { t:60 t:61 } ?l t:26* ?a { SELECT ?a (COUNT(?up) AS ?d) WHERE { ?a t:26* ?up } GROUP BY ?a } } GROUP BY ?l"
   s" {'head':{'vars':['l','p']},'results':{'bindings':[{'l':{'type':'uri','value':'urn:test:60'},'p':{'type':'literal','value':'urn:test:62 / urn:test:61 / urn:test:60'}},{'l':{'type':'uri','value':'urn:test:61'},'p':{'type':'literal','value':'urn:test:62 / urn:test:61'}}]}}"
   EXPECT ;

\ Appends ` ?xvK ?pvK ?yvK .`, a pattern every source matches.
: FREE+ ( ^VEC:vector<u8> n -- )
   {: q:^ k:n :}
   s"  ?x" q VEC:APPEND q k V+ s"  ?p" q VEC:APPEND q k V+
   s"  ?y" q VEC:APPEND q k V+ s"  ." q VEC:APPEND ;

: CONCAT-EXISTS-IN ( ^ARENA:arena -- )
   {: a:^ :}
   a TEXT-VEC {: q:^ :}
   s" SELECT (GROUP_CONCAT(IF(EXISTS {" q VEC:APPEND
   32 0 do q i FREE+ loop
   s"  }, 'a', 'b')) AS ?c) WHERE { ?s t:20 ?o }" q VEC:APPEND
   s" a GROUP_CONCAT of an EXISTS of 32 patterns" T-LABEL
   q $ a QUERY-SQL nip TTRUE ;

\ A GROUP_CONCAT of an EXISTS of 32 patterns every source matches passes
\ what a statement may read.
: CONCAT-EXISTS ( -- ) [: CONCAT-EXISTS-IN ;] ARENA:WITH ;

\ GROUP_CONCAT DISTINCT of each graph's predicates, a union split by
\ graph.
: SPLIT-CONCAT ( -- str )
   s" SELECT ?g (GROUP_CONCAT(DISTINCT UCASE(STR(?p)); SEPARATOR=','; ORDER BY ?o) AS ?c) WHERE { GRAPH ?g { ?s ?p ?o } } GROUP BY ?g" ;

\ A GROUP_CONCAT's operand, ORDER BY keys and group keys are written
\ once, a split union's once in each branch.
: ONCE-CONCATS ( -- )
   \ DISTINCT keeps each value's first place by the descending key.
   s" SELECT (GROUP_CONCAT(DISTINCT IF(EXISTS { ?x t:20 ?o }, ?w, 'n'); SEPARATOR=','; ORDER BY DESC(?w)) AS ?c) WHERE { VALUES (?o ?w) { (t:1 'a') (t:2 'b') (t:3 'c') (t:1 'a') } }"
   s" EXISTS (" 1
   s" {'head':{'vars':['c']},'results':{'bindings':[{'c':{'type':'literal','value':'n,b,a'}}]}}"
   TIMES
   CONCAT-EXISTS
   s" {'head':{'vars':['g','c']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'},'c':{'type':'literal','value':'HTTP://WWW.W3.ORG/2000/01/RDF-SCHEMA#COMMENT'}},{'g':{'type':'uri','value':'urn:test:7'},'c':{'type':'literal','value':'URN:TEST:23'}}]}}"
   {: w:str :}
   SPLIT-CONCAT s"  GROUP BY " 2 w TIMES
   SPLIT-CONCAT s" sparql.ucase(" 2 w TIMES
   \ The key calls RAND once: each group holds 'a' once.
   s" SELECT DISTINCT ?c WHERE { { SELECT (GROUP_CONCAT(DISTINCT ?o; SEPARATOR='') AS ?c) WHERE { VALUES ?o { 'a' 'a' 'a' 'a' 'a' 'a' 'a' 'a' } } GROUP BY (FLOOR(RAND()*2) AS ?b) } }"
   s" sparql.rand(" 1
   s" {'head':{'vars':['c']},'results':{'bindings':[{'c':{'type':'literal','value':'a'}}]}}"
   TIMES ;

\ Numbers by subject: whole and fractional, wide, long fractions, scales
\ apart.
: EDGE-NUMBERS ( -- str )
   s" (SELECT * FROM (VALUES (1::bigint,1::numeric),(1,2.5),(1,-3),(2,4),(2,6.000),(3,1e30),(3,0.1),(3,-0.1),(6,1),(6,2),(6,2),(7,0.3333333333333333333333333),(7,1),(8,1.50),(8,2.50)) t(s,x))" ;

: MORE-NUMBERS ( -- str )
   s" (SELECT * FROM (VALUES (1::bigint,-7.25::numeric),(2,10),(10,0.5)) t(s,x))" ;

\ Numbers at the edges of the decimals that round to a double or float and
\ past them, by subject: 2 near 2^53, 3 near 2^24, 4 overflow, 5 near zero.
: ROUNDED-NUMBERS ( -- str )
   s" (SELECT * FROM (VALUES (1::bigint,0.1::numeric),(1,-0.1),(1,0),(1,1),(1,2.5),(2,9007199254740991.4999999999),(2,9007199254740991.5),(2,9007199254740992),(2,9007199254740993),(2,9007199254740993.0000000001),(2,9007199254740994),(2,9007199254740995),(3,16777215.4999999),(3,16777215.5),(3,16777217),(3,16777217.000000001),(4,340282356779733661637539395458142568447),(4,340282356779733661637539395458142568448),(4,1e39),(4,2::numeric^1024-2::numeric^970-1),(4,2::numeric^1024-2::numeric^970),(4,1e400),(4,-1e400),(5,5::numeric^1075*1e-1075),(5,3*5::numeric^1076*1e-1076),(5,-5::numeric^1075*1e-1075),(5,5::numeric^150*1e-150),(5,3*5::numeric^151*1e-151)) t(s,x))" ;

\ Strings by subject that order by code point: cases, an accent, the
\ empty string, a character past U+FFFF.
: EDGE-STRINGS ( -- str )
   s" (SELECT * FROM (VALUES (1::bigint,$$b$$),(1,$$B$$),(1,$$é$$),(1,$$a$$),(2,$$$$),(2,$$😀$$),(2,$$z$$)) t(s,x))" ;

\ Strings with `%`, `_` and `\`, LIKE's special bytes, for subject 4.
: MORE-STRINGS ( -- str )
   s" (SELECT * FROM (VALUES (1::bigint,$$A$$),(3,$$c$$),(4,$$a%b$$),(4,$$a_b$$),(4,$$axb$$),(4,$$a\\b$$),(4,$$%b$$),(4,$$_b$$),(4,$$\\b$$)) t(s,x))" ;

\ Strings by subject of a third of the byte limit, of half of it and of
\ one byte past it, and of U+0390s whose UCASE, three times their bytes,
\ is past it.
: LONG-STRINGS ( -- str )
   s" (SELECT * FROM (VALUES (1::bigint,repeat($$x$$,349525)),(2,repeat($$x$$,524288)),(3,repeat($$x$$,1048577)),(4,repeat($$ΐ$$,174763))) t(s,x))" ;

: INTEGER-STRINGS ( -- str )
   s" (SELECT * FROM (VALUES (1::bigint,$$ 12 $$),(1,$$+7$$),(1,$$-0$$),(1,$$007$$),(2,$$1.5$$),(2,$$$$),(2,$$ $$),(2,$$x$$),(2,$$1e3$$),(2,$$1 2$$),(2,$$٣$$),(3,chr(9)||$$-42$$||chr(10)||chr(13)),(4,repeat($$9$$,16383)),(4,repeat($$9$$,16384)),(4,$$-$$||repeat($$9$$,16382)),(4,$$-$$||repeat($$9$$,16383)),(5,$$  $$||repeat($$9$$,16383)||chr(9))) t(s,x))" ;

\ Appends a source of from's rows, predicate t:n, objects of the shape.
: +EDGE ( str str str ^VEC:vector<u8> -- )
   {: from:str n:str shape:str out:^ :}
   s" {'from':'" out VEC:APPEND from out VEC:APPEND
   s" ','graph':null,'s':{'col':'s','shape':'id','indexed':true},'p':{'term':{'type':'uri','value':'urn:test:" out VEC:APPEND
   n out VEC:APPEND s" '}},'o':{'col':'x','shape':'" out VEC:APPEND
   shape out VEC:APPEND s" ','indexed':true}}" out VEC:APPEND ;

: +EDGE-SOURCES ( ^VEC:vector<u8> -- )
   {: out:^ :}
   EDGE-NUMBERS s" 97" s" number" out +EDGE s" ," out VEC:APPEND
   EDGE-NUMBERS s" 95" s" number" out +EDGE s" ," out VEC:APPEND
   MORE-NUMBERS s" 95" s" number" out +EDGE s" ," out VEC:APPEND
   EDGE-NUMBERS s" 94" s" decimal" out +EDGE s" ," out VEC:APPEND
   ROUNDED-NUMBERS s" 93" s" number" out +EDGE s" ," out VEC:APPEND
   EDGE-STRINGS s" 96" s" string" out +EDGE s" ," out VEC:APPEND
   EDGE-STRINGS s" 98" s" string" out +EDGE s" ," out VEC:APPEND
   MORE-STRINGS s" 98" s" string" out +EDGE s" ," out VEC:APPEND
   LONG-STRINGS s" 86" s" string" out +EDGE s" ," out VEC:APPEND
   INTEGER-STRINGS s" 78" s" string" out +EDGE s" ," out VEC:APPEND
   s" {'from':'sparql_test.event','graph':null,'s':{'col':'s','shape':'id','indexed':true},'p':{'term':{'type':'uri','value':'urn:test:89'}},'o':{'col':'at','shape':'instant','indexed':true}},"
   out VEC:APPEND
   s" {'from':'sparql_test.dated','graph':null,'s':{'col':'s','shape':'id','indexed':true},'p':{'term':{'type':'uri','value':'urn:test:88'}},'o':{'col':'days','shape':'date','indexed':true}},"
   out VEC:APPEND
   s" {'from':'sparql_test.timed','graph':null,'s':{'col':'s','shape':'id','indexed':true},'p':{'term':{'type':'uri','value':'urn:test:87'}},'o':{'col':'at','shape':'time','indexed':true}},"
   out VEC:APPEND
   s" {'from':'sparql_test.flagged','graph':null,'s':{'col':'s','shape':'id','indexed':true},'p':{'term':{'type':'uri','value':'urn:test:79'}},'o':{'col':'on_hand','shape':'boolean','indexed':true}}"
   out VEC:APPEND ;

: EDGE-SOURCES ( ^ARENA:arena -- ^VEC:vector<u8> )
   {: a:^ :}
   a TEXT-VEC {: out:^ :}
   s" [" out VEC:APPEND out +EDGE-SOURCES s" ]" out VEC:APPEND
   out $ a UNQUOTE ;

: +CONSTANT-EDGE ( str str str ^VEC:vector<u8> -- )
   {: s:str n:str term:str out:^ :}
   s" ,{'from':'(SELECT " out VEC:APPEND s out VEC:APPEND
   s" ::bigint AS s)','graph':null,'s':{'col':'s','shape':'id','indexed':true},'p':{'term':{'type':'uri','value':'urn:test:" out VEC:APPEND
   n out VEC:APPEND s" '}},'o':{'term':" out VEC:APPEND
   term out VEC:APPEND s" }}" out VEC:APPEND ;

\ Equal values have different lexical forms, datatypes or language
\ tags so dropping a key field changes their order.
: ORDER-SOURCES ( ^ARENA:arena -- ^VEC:vector<u8> )
   {: a:^ :}
   a TEXT-VEC {: out:^ :}
   s" [" out VEC:APPEND out +EDGE-SOURCES s" ," out VEC:APPEND
   EDGE-NUMBERS s" 77" s" number" out +EDGE
   s" 2" s" 77" s" {'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#double'}"
   out +CONSTANT-EDGE
   s" 3" s" 77" s" {'type':'literal','value':'1.0','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}"
   out +CONSTANT-EDGE
   s" ," out VEC:APPEND EDGE-STRINGS s" 76" s" string" out +EDGE
   s" 2" s" 76" s" {'type':'literal','value':'a','xml:lang':'en'}"
   out +CONSTANT-EDGE
   s" ]" out VEC:APPEND out $ a UNQUOTE ;

: TYPED-SQL ( -- str )
   s" select jsonb_set(s,'{sources}',$1::jsonb)::text from sparql_test.store(1048576) s" ;

: UNTYPED-SQL ( -- str )
   s" select jsonb_set(jsonb_set(s,'{sources}',$1::jsonb),'{shapes}',(select jsonb_object_agg(k,v-'type'-'day') from jsonb_each(s->'shapes') e(k,v)))::text from sparql_test.store(1048576) s" ;

\ TYPED-SQL's description, its date shape also holding xsd:dateTime.
: MIXED-SQL ( -- str )
   s" select jsonb_insert(jsonb_set(s,'{sources}',$1::jsonb),'{shapes,date,holds,-1}',to_jsonb('http://www.w3.org/2001/XMLSchema#dateTime'::text),true)::text from sparql_test.store(1048576) s" ;

: SOURCES-STORE ( str ^VEC:vector<u8> ^ARENA:arena -- ^texts )
   {: sql:str sources:^ a:^ :}
   a TEXT-VEC {: out:^ :}
   sql sources $ out RUN-TEXT TTRUE out a KEYS a STORE-TEXTS ;

\ The description of EDGE-SOURCES that the statement sql answers.
: EDGE-STORE ( str ^ARENA:arena -- ^texts )
   {: sql:str a:^ :} sql a EDGE-SOURCES a SOURCES-STORE ;

: ORDER-STORE ( str ^ARENA:arena -- ^texts )
   {: sql:str a:^ :} sql a ORDER-SOURCES a SOURCES-STORE ;

\ EDGE-SOURCES and t:75's EDGE-STRINGS, every text column COLLATE
\ ucs_basic, which is not the database's collation.
: COLLATED-SOURCES ( ^ARENA:arena -- ^VEC:vector<u8> )
   {: a:^ :}
   a TEXT-VEC {: in:^ :}
   s" [" in VEC:APPEND in +EDGE-SOURCES s" ," in VEC:APPEND
   EDGE-STRINGS s" 75" s" string" in +EDGE s" ]" in VEC:APPEND
   a TEXT-VEC {: out:^ :}
   s" select jsonb_agg(case e->'o'->>'shape' when 'string' then jsonb_set(e,'{from}',to_jsonb('(SELECT s, x COLLATE ucs_basic AS x FROM '||(e->>'from')||' e)')) else e end order by n)::text from jsonb_array_elements($1::jsonb) with ordinality c(e,n)"
   in $ a UNQUOTE $ out RUN-TEXT TTRUE out ;

: COLLATED-STORE ( str ^ARENA:arena -- ^texts )
   {: sql:str a:^ :} sql a COLLATED-SOURCES a SOURCES-STORE ;

\ The description the select answers.
: SELECTED-STORE ( str ^ARENA:arena -- ^texts )
   {: sql:str a:^ :}
   a TEXT-VEC {: out:^ :}
   sql out RUN TTRUE out a KEYS a STORE-TEXTS ;

\ The description with typed as its only source.
: TYPED-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(s,'{sources}',jsonb_path_query_array(s,'$.sources[7]'))::text from sparql_test.store(1048576) s"
   a SELECTED-STORE ;

\ The description with node's rdf:type and typed as its only sources.
: KIND-TYPED-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(s,'{sources}',jsonb_path_query_array(s,'$.sources[1,7]'))::text from sparql_test.store(1048576) s"
   a SELECTED-STORE ;

\ The description with fact and typed as its only sources.
: FACT-TYPED-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" select jsonb_set(s,'{sources}',jsonb_path_query_array(s,'$.sources[6,7]'))::text from sparql_test.store(1048576) s"
   a SELECTED-STORE ;

\ ?x is the class of ?o0 or ?o1, else ?s's t:80 object, else unbound; the
\ FILTER reads it twice from a column and keeps it neither t:11 nor t:1.
: MET-REREAD ( -- )
   s" SELECT ?s ?x ?z WHERE { VALUES (?s ?o0) { (t:1 t:20) (t:2 t:1) (t:4 t:3) (t:40 t:20) (t:41 t:20) } OPTIONAL { ?o0 a ?x } OPTIONAL { ?s t:80 ?x } OPTIONAL { ?s a ?z FILTER(?x != t:11 && ?x != t:1) } }"
   s" CROSS JOIN LATERAL (SELECT COALESCE("
   s" {'head':{'vars':['s','x','z']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:2'},'x':{'type':'uri','value':'urn:test:10'},'z':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:4'},'x':{'type':'uri','value':'urn:test:11'}},{'s':{'type':'uri','value':'urn:test:40'},'x':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:41'},'x':{'type':'literal','value':'a'},'z':{'type':'uri','value':'urn:test:12'}}]}}"
   [: KIND-TYPED-STORE ;] HOLDS-ON
   s" SELECT ?s ?o1 ?x WHERE { VALUES (?s ?o0) { (t:1 t:20) (t:2 t:1) (t:4 t:3) (t:40 t:20) (t:41 t:20) } OPTIONAL { ?o0 a ?x } OPTIONAL { ?s a ?o1 OPTIONAL { ?s t:80 ?x } FILTER(?x != t:11 && ?x != t:1) } }"
   s" CROSS JOIN LATERAL (SELECT COALESCE("
   s" {'head':{'vars':['s','o1','x']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:2'},'o1':{'type':'uri','value':'urn:test:10'},'x':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:4'},'x':{'type':'uri','value':'urn:test:11'}},{'s':{'type':'uri','value':'urn:test:40'}},{'s':{'type':'uri','value':'urn:test:41'},'o1':{'type':'uri','value':'urn:test:12'},'x':{'type':'literal','value':'a'}}]}}"
   [: KIND-TYPED-STORE ;] HOLDS-ON
   s" SELECT ?s ?o1 ?x WHERE { VALUES ?s { t:1 t:2 t:4 t:40 t:41 } OPTIONAL { VALUES (?s ?o1) { (t:1 t:20) (t:2 t:1) (t:4 t:3) (t:40 t:20) (t:41 t:20) } OPTIONAL { ?o1 a ?x } OPTIONAL { ?s t:80 ?x } FILTER(?x != t:11 && ?x != t:1) } }"
   s" CROSS JOIN LATERAL (SELECT COALESCE("
   s" {'head':{'vars':['s','o1','x']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:2'},'o1':{'type':'uri','value':'urn:test:1'},'x':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:4'}},{'s':{'type':'uri','value':'urn:test:40'}},{'s':{'type':'uri','value':'urn:test:41'},'o1':{'type':'uri','value':'urn:test:20'},'x':{'type':'literal','value':'a'}}]}}"
   [: KIND-TYPED-STORE ;] HOLDS-ON ;

\ How many calls of the space-separated list the text holds.
: HELD ( str str -- n )
   {: text:str calls:str :}
   0 calls STR:SPACE 0 begin STR:SPLIT-NEXT while {: c:str next:n :}
      text c STR:CONTAINS? if 1+ then
      calls STR:SPACE next
   repeat 2drop ;

: ALIKE-ORDER-ON ( str bool str ^texts ^texts bool ^ARENA:arena
      -- ^VEC:vector<u8> )
   {: q:str generic:bool call:str typed:^ plain:^ ordered:bool a:^ :}
   q typed a ANSWER-ON {: tsql:^ tdoc:^ :}
   q plain a ANSWER-ON {: psql:^ pdoc:^ :}
   call STR:SPACE STR:COUNT-CHAR 1+ {: calls:n :}
   tsql $ call HELD generic if calls else 0 then = TTRUE
   psql $ call HELD calls = TTRUE
   tdoc $ pdoc $ a ordered SAME? dup TTRUE
   0= if tdoc $ type cr pdoc $ type cr then
   tsql ;

: ALIKE-ON ( str bool str ^texts ^texts ^ARENA:arena -- ^VEC:vector<u8> )
   {: q:str generic:bool call:str typed:^ plain:^ a:^ :}
   q generic call typed plain false a ALIKE-ORDER-ON ;

: TYPED-ON ( str bool str bool ^ARENA:arena -- ^VEC:vector<u8> )
   {: q:str generic:bool call:str ordered:bool a:^ :}
   q generic call TYPED-SQL a EDGE-STORE UNTYPED-SQL a EDGE-STORE
   ordered a ALIKE-ORDER-ON ;

: TYPED-IN ( str bool str ^ARENA:arena -- ^VEC:vector<u8> )
   {: q:str generic:bool call:str a:^ :}
   q generic call false a TYPED-ON ;

\ The query answers alike on EDGE-SOURCES with and without the shapes'
\ `type` and `day`; with them, its statement holds the generic calls,
\ each named up to its `(`, when generic.
: TYPED ( str bool str -- ) [: TYPED-IN drop ;] ARENA:WITH ;

\ TYPED, the bindings in order.
: TYPED-IN-ORDER ( str bool str -- )
   [: >r true r> TYPED-ON drop ;] ARENA:WITH ;

\ What native LCASE and UCASE keep as LIKE's left side: their collation.
: CASED ( -- str ) s" pg_unicode_fast" ;

\ What native LCASE and UCASE keep elsewhere: the bound on what they build.
: CASE-BOUND ( -- str ) s" least(3::bigint*" ;

\ What native CONCAT keeps: its start.
: JOINED ( -- str ) s" (''||" ;

: TYPED-KEEPS-IN ( str str str ^ARENA:arena -- )
   {: q:str call:str kept:str a:^ :}
   q false call a TYPED-IN $ kept STR:CONTAINS? TTRUE ;

\ As TYPED, not generic, its typed statement holding the kept text.
: TYPED-KEEPS ( str str str -- ) [: TYPED-KEEPS-IN ;] ARENA:WITH ;

\ The query answers alike on MIXED-SQL's description and without types.
: MIXED ( str bool str -- )
   [: >r MIXED-SQL r@ EDGE-STORE UNTYPED-SQL r@ EDGE-STORE r> ALIKE-ON drop ;]
   ARENA:WITH ;

\ SUM, AVG, MIN and MAX of a numeric column and MIN and MAX of a text
\ one aggregate natively, alone, in a union's groups and regrouped from
\ a union's partials.
: TYPED-AGGREGATES ( -- )
   s" SELECT ?s (SUM(?x) AS ?t) (AVG(?x) AS ?a) (MIN(?x) AS ?lo) (MAX(?x) AS ?hi) WHERE { ?s t:97 ?x } GROUP BY ?s"
   false s" sparql.sum( sparql.avg( sparql.min( sparql.max(" TYPED
   s" SELECT (SUM(?x) AS ?t) (AVG(?x) AS ?a) (MIN(?x) AS ?lo) (MAX(?x) AS ?hi) WHERE { ?s t:97 ?x }"
   false s" sparql.sum( sparql.avg( sparql.min( sparql.max(" TYPED
   s" SELECT (SUM(?x) AS ?t) (AVG(?x) AS ?a) (MIN(?x) AS ?lo) (MAX(?x) AS ?hi) WHERE { ?s t:97 ?x FILTER(?s = t:99) }"
   false s" sparql.sum( sparql.avg( sparql.min( sparql.max(" TYPED
   \ A native SUM is always bound: it meets the column as a term.
   s" SELECT ?s WHERE { { SELECT (SUM(?x) AS ?t) WHERE { ?r t:97 ?x FILTER(?r = t:6) } } ?s t:97 ?t }"
   false s" sparql.sum(" TYPED
   s" SELECT ?s (SUM(?x) AS ?t) (AVG(?x) AS ?a) (MIN(?x) AS ?lo) (MAX(?x) AS ?hi) WHERE { ?s t:95 ?x } GROUP BY ?s"
   false s" sparql.sum( sparql.avg( sparql.min( sparql.max(" TYPED
   s" SELECT ?s (MIN(?x) AS ?lo) (MAX(?x) AS ?hi) (COUNT(*) AS ?n) WHERE { ?s t:95 ?x } GROUP BY ?s"
   false s" sparql.min( sparql.max(" TYPED
   s" SELECT (MIN(?x) AS ?lo) (MAX(?x) AS ?hi) WHERE { ?s t:95 ?x }"
   false s" sparql.min( sparql.max(" TYPED
   s" SELECT (MIN(?x) AS ?lo) (MAX(?x) AS ?hi) WHERE { ?s t:95 ?x FILTER(?s = t:99) }"
   false s" sparql.min( sparql.max(" TYPED
   s" SELECT ?s (MIN(?x) AS ?lo) (MAX(?x) AS ?hi) WHERE { ?s t:96 ?x } GROUP BY ?s"
   false s" sparql.min( sparql.max(" TYPED
   s" SELECT (MIN(?x) AS ?lo) (MAX(?x) AS ?hi) WHERE { ?s t:96 ?x }"
   false s" sparql.min( sparql.max(" TYPED
   s" SELECT ?s (MIN(?x) AS ?lo) (MAX(?x) AS ?hi) WHERE { ?s t:98 ?x } GROUP BY ?s"
   false s" sparql.min( sparql.max(" TYPED
   s" SELECT (MIN(?x) AS ?lo) (MAX(?x) AS ?hi) WHERE { ?s t:98 ?x FILTER(?s = t:99) }"
   false s" sparql.min( sparql.max(" TYPED
   s" SELECT ?s (SUM(?x) AS ?t) WHERE { ?s t:94 ?x } GROUP BY ?s"
   true s" sparql.sum(" TYPED
   s" SELECT ?s (SUM(DISTINCT ?x) AS ?t) (MIN(DISTINCT ?x) AS ?lo) WHERE { ?s t:97 ?x } GROUP BY ?s"
   true s" sparql.sum( sparql.min(" TYPED
   s" SELECT ?s (SUM(?x) AS ?t) (GROUP_CONCAT(?x) AS ?c) WHERE { ?s t:96 ?x } GROUP BY ?s"
   true s" sparql.sum( sparql.concat_bound(" TYPED ;

: EQUAL-CALL ( -- str ) s" sparql.equal(" ;
: RELATION-CALL ( -- str ) s" sparql.relation(" ;
: IN-CALL ( -- str ) s" sparql.in(" ;
: EBV-CALL ( -- str ) s" sparql.ebv(" ;

\ A comparison of numeric columns, numbers, text columns and strings
\ without a language tag compares natively, alike with the generic call
\ on edge values: non-canonical literals, a constant on the left, an
\ empty string, case and code point order.
: TYPED-FILTERS ( -- )
   s" SELECT ?s ?x WHERE { ?s t:97 ?x FILTER(?x = 6) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:97 ?x FILTER(6.0 = ?x || ?x = 1.50) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:97 ?x FILTER(?x != '01'^^<http://www.w3.org/2001/XMLSchema#integer>) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:97 ?x FILTER(?x < -0.1 || ?x < 1.0) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:97 ?x FILTER(?x <= 2.50) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:97 ?x FILTER(?x > 999999999999999999999999999999) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:97 ?x FILTER(?x >= +4) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:97 ?x FILTER(?x IN (1, 2.5, 6.0, -0.1)) }"
   false IN-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:97 ?x FILTER(?x NOT IN (1, 2)) }"
   false IN-CALL TYPED
   s" SELECT ?s ?x ?y WHERE { ?s t:97 ?x . ?s t:95 ?y FILTER(?x = ?y) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x ?y WHERE { ?s t:97 ?x . ?s t:95 ?y FILTER(?x < ?y) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x ?y WHERE { ?s t:97 ?x . ?s t:95 ?y FILTER(?x IN (?y, 0.5)) }"
   false IN-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:96 ?x FILTER(?x = 'é' || 'B' = ?x) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:96 ?x FILTER(?x != '') }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:96 ?x FILTER(?x < 'b') }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:96 ?x FILTER(?x >= 'B' && 'é' > ?x) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:96 ?x FILTER(?x <= 'b'^^<http://www.w3.org/2001/XMLSchema#string>) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:96 ?x FILTER(?x > 'z') }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:96 ?x FILTER(?x IN ('b', '', '😀') || ?x = 'zz') }"
   false IN-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:96 ?x FILTER(?x NOT IN ('B')) }"
   false IN-CALL TYPED
   \ NULL where an operand is unbound, under `!`, `||` and in a BIND.
   s" SELECT ?s ?x WHERE { ?s t:97 ?x FILTER(!(?x < 2)) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x ?w WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } FILTER(?x > 3 || ?w < 'b') }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x ?w WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } FILTER(!(?w < 'b')) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x ?w WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } FILTER(!(?w IN ('b', 'z'))) }"
   false IN-CALL TYPED
   s" SELECT ?s ?x ?b WHERE { ?s t:97 ?x BIND((?x >= 2) AS ?b) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?w ?b WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND((?w = 'B') AS ?b) }"
   false EQUAL-CALL TYPED
   \ A language-tagged string, a string against numbers and numbers
   \ against strings stay generic.
   s" SELECT ?s ?x WHERE { ?s t:96 ?x FILTER(?x < 'b'@en) }"
   true RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:97 ?x FILTER(?x != 'b') }"
   true EQUAL-CALL TYPED
   s" SELECT ?s ?x ?y WHERE { ?s t:97 ?x . ?s t:96 ?y FILTER(?x < ?y) }"
   true RELATION-CALL TYPED ;

\ A number compares natively with a float, a double or a type derived from
\ xsd:integer, answering as the generic call does at each rounding edge.
: PROMOTED-FILTERS ( -- )
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(?x = '0.1'^^<http://www.w3.org/2001/XMLSchema#double>) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(?x = 9007199254740992e0) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(?x != 9007199254740994e0) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(?x < 9007199254740992e0) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(?x <= 9007199254740994e0) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(?x > 9007199254740992e0) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(9007199254740994e0 <= ?x) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(?x = '16777216'^^<http://www.w3.org/2001/XMLSchema#float>) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(?x > '16777216'^^<http://www.w3.org/2001/XMLSchema#float>) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(?x = '0.1'^^<http://www.w3.org/2001/XMLSchema#float>) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(?x = 'INF'^^<http://www.w3.org/2001/XMLSchema#double> || ?x = '-INF'^^<http://www.w3.org/2001/XMLSchema#double>) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(?x < 'INF'^^<http://www.w3.org/2001/XMLSchema#float>) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(?x >= 'INF'^^<http://www.w3.org/2001/XMLSchema#float>) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER('-INF'^^<http://www.w3.org/2001/XMLSchema#double> < ?x) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(?x <= 1.7976931348623157e308) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(?x = '3.4028235e38'^^<http://www.w3.org/2001/XMLSchema#float>) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(?x = '-0'^^<http://www.w3.org/2001/XMLSchema#double>) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(?x <= '-0'^^<http://www.w3.org/2001/XMLSchema#float>) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(?x > 4.9e-324) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(?x = 'NaN'^^<http://www.w3.org/2001/XMLSchema#double> || ?x < 'NaN'^^<http://www.w3.org/2001/XMLSchema#double>) }"
   false s" sparql.equal( sparql.relation(" TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(?x != 'NaN'^^<http://www.w3.org/2001/XMLSchema#float>) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(!(?x >= 'NaN'^^<http://www.w3.org/2001/XMLSchema#double>)) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(!(?x < 'x'^^<http://www.w3.org/2001/XMLSchema#double>) || ?x = 1) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(?x IN (1, 0.1e0, 'INF'^^<http://www.w3.org/2001/XMLSchema#float>, 9007199254740992e0)) }"
   false IN-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(?x NOT IN ('NaN'^^<http://www.w3.org/2001/XMLSchema#double>, 9007199254740994e0)) }"
   false IN-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(!(?x IN ('x'^^<http://www.w3.org/2001/XMLSchema#double>, 0e0))) }"
   false IN-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(9007199254740992e0 IN (?x, 2)) }"
   false IN-CALL TYPED
   s" SELECT ?s ?y WHERE { ?s t:97 ?x OPTIONAL { ?s t:93 ?y } FILTER(!(?y = 0.1e0)) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:97 ?x FILTER(?x IN ('1'^^<http://www.w3.org/2001/XMLSchema#long>, '-3'^^<http://www.w3.org/2001/XMLSchema#short>, '300'^^<http://www.w3.org/2001/XMLSchema#byte>)) }"
   false IN-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:97 ?x FILTER(?x < '2'^^<http://www.w3.org/2001/XMLSchema#unsignedByte>) }"
   false RELATION-CALL TYPED
   \ A double both left of IN and among its members stays generic.
   s" SELECT ?s ?x WHERE { ?s t:93 ?x FILTER(1e0 IN (2e0, ?x)) }"
   true IN-CALL TYPED ;

: COLLATED-IN ( str bool str ^ARENA:arena -- )
   {: q:str generic:bool call:str a:^ :}
   q generic call TYPED-SQL a COLLATED-STORE UNTYPED-SQL a COLLATED-STORE
   false a ALIKE-ORDER-ON drop ;

\ As TYPED, on COLLATED-SOURCES.
: COLLATED ( str bool str -- ) [: COLLATED-IN ;] ARENA:WITH ;

\ Texts that LCASE, UCASE, MIN and MAX compute and text columns of a
\ collation not the database's meet as derived columns in `=`, a join, a
\ union's DISTINCT and GROUP BY, IF, COALESCE and HAVING.
: TYPED-COLLATIONS ( -- )
   s" ASK { t:2 t:96 ?x . { SELECT (MAX(?q4) AS ?g) { t:1 t:96 ?q4 } } { SELECT (LCASE(?q5) AS ?l) { t:1 t:96 ?q5 } } FILTER(?g = ?l) }"
   false s" sparql.max( sparql.equal(" COLLATED
   s" SELECT ?l (MAX(?q) AS ?m) WHERE { ?s t:96 ?q } GROUP BY (LCASE(?q) AS ?l) HAVING(MAX(?q) = ?l)"
   false s" sparql.max(" COLLATED
   s" SELECT ?s ?v WHERE { { SELECT (MAX(?q) AS ?v) WHERE { ?r t:98 ?q } } { SELECT ?s (UCASE(?q) AS ?v) WHERE { ?s t:96 ?q } } }"
   false s" sparql.max(" COLLATED
   s" SELECT DISTINCT ?v WHERE { { SELECT ?s (MIN(?q) AS ?v) WHERE { ?s t:96 ?q } GROUP BY ?s } UNION { SELECT (LCASE(?q) AS ?v) WHERE { ?s t:96 ?q } } }"
   false s" sparql.min(" COLLATED
   s" SELECT ?i (COUNT(*) AS ?c) WHERE { { SELECT (MAX(?q) AS ?v) WHERE { ?s t:96 ?q } } { SELECT (LCASE(?q) AS ?w) WHERE { ?s t:98 ?q } } BIND(IF(STRLEN(?w) = 1, ?w, ?v) AS ?i) } GROUP BY ?i"
   false s" sparql.max(" COLLATED
   s" SELECT DISTINCT ?i WHERE { ?r t:98 ?w { SELECT (MIN(?q) AS ?v) WHERE { ?s t:96 ?q } } OPTIONAL { SELECT (UCASE(?q) AS ?u) WHERE { t:1 t:96 ?q } } BIND(COALESCE(?u, ?v) AS ?i) }"
   false s" sparql.min(" COLLATED
   s" SELECT ?s ?x WHERE { ?s t:75 ?x { SELECT (LCASE(?q) AS ?l) WHERE { ?r t:96 ?q } } FILTER(?x = ?l) }"
   false EQUAL-CALL COLLATED
   s" SELECT ?v (COUNT(*) AS ?c) WHERE { { ?s t:75 ?v } UNION { SELECT (UCASE(?q) AS ?v) WHERE { ?r t:75 ?q } } FILTER(?v != 'B') } GROUP BY ?v"
   false EQUAL-CALL COLLATED ;

\ An index on a text column of a collation not the database's serves `=`
\ with LCASE.
: COLLATED-INDEX-IN ( ^ARENA:arena -- )
   {: a:^ :}
   s" begin" a SETTING
   s" alter table sparql_test.node alter column label type text collate ucs_basic"
   a SETTING
   s" create index on sparql_test.node (label)" a SETTING
   s" set enable_seqscan = off" a SETTING
   s" COSTS OFF"
   s\" SELECT ?s ?l WHERE { ?s rdfs:label ?l FILTER(?l = LCASE(\"UNIT\")) }"
   a NODE-STORE a PLAN-ON {: plan:^ :}
   plan $ s" Index" STR:CONTAINS? dup TTRUE 0= if plan $ type cr then
   s" rollback" a SETTING ;

: COLLATED-INDEX ( -- ) [: COLLATED-INDEX-IN ;] ARENA:WITH ;

: CONTAINS-CALL ( -- str ) s" sparql.contains(" ;
: STARTS-CALL ( -- str ) s" sparql.strstarts(" ;
: ENDS-CALL ( -- str ) s" sparql.strends(" ;

\ String tests of text columns, strings and LCASE, UCASE and CONCAT of them,
\ and REGEX of a text column, answer natively as the generic calls do.
: TYPED-STRINGS ( -- )
   s" SELECT ?s ?x WHERE { ?s t:98 ?x FILTER(CONTAINS(?x, 'a')) }"
   false CONTAINS-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:98 ?x FILTER(CONTAINS(?x, '%')) }"
   false CONTAINS-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:98 ?x FILTER(CONTAINS(?x, '\\')) }"
   false CONTAINS-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:98 ?x FILTER(STRSTARTS(?x, 'a_')) }"
   false STARTS-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:98 ?x FILTER(STRENDS(?x, '%b')) }"
   false ENDS-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:98 ?x FILTER(STRENDS(?x, ''^^<http://www.w3.org/2001/XMLSchema#string>)) }"
   false ENDS-CALL TYPED
   s" SELECT ?x ?y WHERE { t:4 t:98 ?x . t:4 t:98 ?y FILTER(CONTAINS(?x, ?y)) }"
   false CONTAINS-CALL TYPED
   s" SELECT ?x ?y WHERE { t:4 t:98 ?x . t:4 t:98 ?y FILTER(STRSTARTS(?x, ?y)) }"
   false STARTS-CALL TYPED
   s" SELECT ?x ?y WHERE { t:4 t:98 ?x . t:4 t:98 ?y FILTER(STRENDS(?x, ?y)) }"
   false ENDS-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:96 ?x FILTER(STRSTARTS('😀z', ?x)) }"
   false STARTS-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:96 ?x FILTER(CONTAINS(LCASE(?x), 'b')) }"
   CONTAINS-CALL CASED TYPED-KEEPS
   s" SELECT ?s ?x WHERE { ?s t:96 ?x FILTER(STRSTARTS(UCASE(?x), 'É')) }"
   STARTS-CALL CASED TYPED-KEEPS
   s" SELECT ?s ?x WHERE { ?s t:98 ?x FILTER(STRENDS(CONCAT(?x, '_', LCASE(?x)), 'b_b')) }"
   ENDS-CALL CASE-BOUND TYPED-KEEPS
   s" SELECT ?x ?y WHERE { t:1 t:96 ?x . t:1 t:98 ?y FILTER(CONTAINS(UCASE(LCASE(?y)), CONCAT(?x, CONCAT()))) }"
   CONTAINS-CALL CASE-BOUND TYPED-KEEPS
   s" SELECT ?s ?x WHERE { ?s t:98 ?x FILTER(REGEX(?x, '^A(.b)?$', 'i')) }"
   false s" sparql.regex(" TYPED
   \ Without flags the pattern's space counts: a flag `x` would drop it.
   s" SELECT ?s ?x WHERE { ?s t:98 ?x FILTER(REGEX(?x, '^. ?b$')) }"
   false s" sparql.regex(" TYPED
   \ An unbound argument, under `!` and in a BIND.
   s" SELECT ?s ?w WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } FILTER(!CONTAINS(?w, 'b')) }"
   false CONTAINS-CALL TYPED
   s" SELECT ?s ?w WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } FILTER(!STRSTARTS('b', LCASE(?w))) }"
   STARTS-CALL CASE-BOUND TYPED-KEEPS
   s" SELECT ?s ?w ?b WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(STRENDS(CONCAT('a', ?w), 'z') AS ?b) }"
   ENDS-CALL JOINED TYPED-KEEPS
   \ A language-tagged string and a number stay generic.
   s" SELECT ?s ?x WHERE { ?s t:96 ?x FILTER(CONTAINS(?x, 'b'@en)) }"
   true CONTAINS-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:96 ?x FILTER(STRSTARTS(CONCAT(?x, 'b'@en), 'b')) }"
   true STARTS-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:98 ?x FILTER(REGEX(?x, 'b'@en)) }"
   true s" sparql.regex(" TYPED
   s" SELECT ?s ?x WHERE { ?s t:97 ?x FILTER(CONTAINS(?x, '1')) }"
   true CONTAINS-CALL TYPED ;

: GENERIC-ON ( str str str ^texts bool ^ARENA:arena -- )
   {: q:str g:str call:str store:^ ordered:bool a:^ :}
   q store a ANSWER-ON {: qsql:^ qdoc:^ :}
   g store a ANSWER-ON {: gsql:^ gdoc:^ :}
   qsql $ call STR:CONTAINS? TFALSE
   gsql $ call STR:CONTAINS? TTRUE
   qdoc $ gdoc $ a ordered SAME? dup TTRUE
   0= if qdoc $ type cr gdoc $ type cr then ;

: GENERIC-EDGE ( str str str bool ^ARENA:arena -- )
   {: q:str g:str call:str ordered:bool a:^ :}
   q g call TYPED-SQL a EDGE-STORE ordered a GENERIC-ON ;

\ GENERIC-EDGE, the bindings in any order.
: GENERIC-ALIKE ( str str str -- )
   [: >r false r> GENERIC-EDGE ;] ARENA:WITH ;

\ GENERIC-EDGE, the bindings in order.
: GENERIC-IN-ORDER ( str str str -- )
   [: >r true r> GENERIC-EDGE ;] ARENA:WITH ;

: TYPED-SCALARS ( -- )
   s" SELECT ?s ?x ?y WHERE { ?s t:96 ?x BIND(SUBSTR(?x, 1, 1) AS ?y) }"
   false s" sparql.substr(" TYPED
   s" SELECT ?s ?x ?y WHERE { ?s t:98 ?x BIND(SUBSTR(?x, 2) AS ?y) }"
   false s" sparql.substr(" TYPED
   s" SELECT ?s ?x ?y WHERE { ?s t:96 ?x BIND(SUBSTR(?x, 2, 0) AS ?y) }"
   false s" sparql.substr(" TYPED
   s" SELECT ?s ?x ?y WHERE { ?s t:96 ?x BIND(SUBSTR(?x, 1, 2147483647) AS ?y) }"
   false s" sparql.substr(" TYPED
   s" SELECT ?s ?x WHERE { ?s t:98 ?x FILTER(SUBSTR(?x, 2, 1) = 'b') }"
   false s" sparql.substr(" TYPED
   s" SELECT ?s ?y WHERE { ?s t:86 ?x BIND(SUBSTR(?x, 349525, 3) AS ?y) }"
   false s" sparql.substr(" TYPED
   s" SELECT ?z (COUNT(*) AS ?c) WHERE { ?s t:96 ?x } GROUP BY (SUBSTR(?x, 1, 1) AS ?z)"
   false s" sparql.substr(" TYPED
   s" SELECT ?s ?x ?y WHERE { ?s t:78 ?x BIND(<http://www.w3.org/2001/XMLSchema#integer>(?x) AS ?y) }"
   false s" sparql.cast(" TYPED
   s" SELECT ?s ?x WHERE { ?s t:78 ?x FILTER(<http://www.w3.org/2001/XMLSchema#integer>(?x) > 10) }"
   false s" sparql.cast(" TYPED
   s" SELECT ?s ?x ?y WHERE { ?s t:97 ?x BIND(<http://www.w3.org/2001/XMLSchema#integer>(?x) AS ?y) }"
   false s" sparql.cast(" TYPED
   s" SELECT ?s ?x ?y WHERE { ?s t:93 ?x BIND(<http://www.w3.org/2001/XMLSchema#integer>(?x) AS ?y) }"
   false s" sparql.cast(" TYPED
   s" SELECT ?s ?y WHERE { ?s t:78 ?x . ?s t:78 ?w BIND(<http://www.w3.org/2001/XMLSchema#integer>(CONCAT(?x, ?w)) AS ?y) }"
   false s" sparql.cast(" TYPED ;

: TYPED-ORDERED-IN ( str str ^ARENA:arena -- )
   {: q:str w:str a:^ :}
   q TYPED-SQL a EDGE-STORE a ANSWER-ON {: sql:^ doc:^ :}
   doc $ w a UNQUOTE $ a true SAME? dup TTRUE
   0= if doc $ type cr then ;

\ The query answers the expected document on EDGE-SOURCES, its bindings
\ in order.
: TYPED-ORDERED ( str str -- ) [: TYPED-ORDERED-IN ;] ARENA:WITH ;

: INTEGER-IRI ( -- str ) s" <http://www.w3.org/2001/XMLSchema#integer>" ;

\ Appends xsd:integer of the argument.
: +INTEGER ( str ^VEC:vector<u8> -- )
   {: arg:str out:^ :}
   INTEGER-IRI out VEC:APPEND  s" (" out VEC:APPEND
   arg out VEC:APPEND  s" )" out VEC:APPEND ;

\ The document binding ?y to the integer of the digits, unbound if none.
: INTEGER-DOC ( str ^VEC:vector<u8> -- )
   {: digits:str out:^ :}
   s" {'head':{'vars':['y']},'results':{'bindings':[{" out VEC:APPEND
   digits STR:LEN 0<> if
      s" 'y':{'type':'literal','value':'" out VEC:APPEND
      digits out VEC:APPEND
      s" ','datatype':'http://www.w3.org/2001/XMLSchema#integer'}"
      out VEC:APPEND
   then s" }]}}" out VEC:APPEND ;

: ASK-DOC ( bool -- str )
   if s" {'head':{},'boolean':true}" exit then
   s" {'head':{},'boolean':false}" ;

: INTEGER-OF-IN ( str str str ^ARENA:arena -- )
   {: lit:str digits:str n:str a:^ :}
   a TEXT-VEC {: q:^ :}
   s" SELECT ?y WHERE { BIND(" q VEC:APPEND  lit q +INTEGER
   s"  AS ?y) }" q VEC:APPEND
   a TEXT-VEC {: w:^ :} digits w INTEGER-DOC
   q $ w $ a TYPED-ORDERED-IN
   a TEXT-VEC {: f:^ :}
   s" ASK { FILTER(" f VEC:APPEND  lit f +INTEGER
   s"  = " f VEC:APPEND  n f VEC:APPEND  s" ) }" f VEC:APPEND
   f $ digits STR:LEN 0<> ASK-DOC a TYPED-ORDERED-IN ;

\ xsd:integer of the string literal binds ?y to the integer of the
\ digits, or leaves it unbound when they are empty; a FILTER that it
\ equals n holds just when it is bound.
: INTEGER-OF ( str str str -- ) [: INTEGER-OF-IN ;] ARENA:WITH ;

\ Appends the t:78 string ?x of n characters starting with a nine.
: +NINES ( n ^VEC:vector<u8> -- )
   {: n:n out:^ :}
   s" ?s t:78 ?x FILTER(STRSTARTS(?x, '9') && STRLEN(?x) = " out VEC:APPEND
   n FMT:INT$ out VEC:APPEND ;

: NINES-IN ( n bool ^ARENA:arena -- )
   {: n:n ok:bool a:^ :}
   a TEXT-VEC {: nines:^ :}
   n 0 ?do s" 9" nines VEC:APPEND loop
   a TEXT-VEC {: q:^ :}
   s" SELECT ?y WHERE { " q VEC:APPEND  n q +NINES
   s" ) BIND(" q VEC:APPEND  s" ?x" q +INTEGER  s"  AS ?y) }" q VEC:APPEND
   a TEXT-VEC {: w:^ :} ok if nines $ else s" " then w INTEGER-DOC
   q $ w $ a TYPED-ORDERED-IN
   a TEXT-VEC {: f:^ :}
   s" ASK { " f VEC:APPEND  n f +NINES
   s"  && " f VEC:APPEND  s" ?x" f +INTEGER  s"  > 9) }" f VEC:APPEND
   f $ ok ASK-DOC a TYPED-ORDERED-IN ;

\ A t:78 string of n nines: xsd:integer binds ?y to that integer, or
\ leaves it unbound unless ok; a FILTER that it is above 9 holds just
\ when ok.
: NINES ( n bool -- ) [: NINES-IN ;] ARENA:WITH ;

\ xsd:integer of a string reads the XSD integer lexical form, whitespace
\ collapsed: an optional sign and digits, up to 16,383 of them, each
\ answer written here rather than read from sparql.cast.
: INTEGER-LEXICALS ( -- )
   s" '12'" s" 12" s" 12" INTEGER-OF
   s" ' \t12\r\n'" s" 12" s" 12" INTEGER-OF
   s" '+12'" s" 12" s" 12" INTEGER-OF
   s" '-0'" s" 0" s" 0" INTEGER-OF
   s" '007'" s" 7" s" 7" INTEGER-OF
   s" '1.0'" s" " s" 1" INTEGER-OF
   s" ''" s" " s" 0" INTEGER-OF
   s" '1e3'" s" " s" 1000" INTEGER-OF
   s" '12a'" s" " s" 12" INTEGER-OF
   16383 true NINES  16384 false NINES ;

\ Each reference expression takes the generic call named after it, forced
\ by an unbound ?nope or a volatile IF(RAND() < 2, ?v, ?v) of an earlier
\ argument ?v, without changing its answers; a COALESCE of native
\ arguments and ?nope takes none. An evaluated BIND keeps the value its
\ settled IF chose after dropping what it read.
: SELECTED-FORMS ( -- )
   s" SELECT ?s ?z WHERE { ?s t:93 ?x OPTIONAL { ?s t:97 ?w } BIND(COALESCE(?w, ?x) AS ?z) }"
   s" SELECT ?s ?z WHERE { ?s t:93 ?x OPTIONAL { ?s t:97 ?w } BIND(COALESCE(?w, ?x, IF(RAND() < 2, ?w, ?w)) AS ?z) }"
   s" coalesce(sparql_test." GENERIC-ALIKE
   s" SELECT ?s ?z WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(COALESCE(?w, ?x) AS ?z) }"
   s" SELECT ?s ?z WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(COALESCE(?w, ?x, IF(RAND() < 2, ?w, ?w)) AS ?z) }"
   s" coalesce(sparql_test." GENERIC-ALIKE
   s" SELECT ?z (COUNT(*) AS ?c) WHERE { { ?s t:96 ?w } UNION { ?s t:97 ?x } } GROUP BY (COALESCE(?w, ?x) AS ?z)"
   s" SELECT ?z (COUNT(*) AS ?c) WHERE { { ?s t:96 ?w } UNION { ?s t:97 ?x } } GROUP BY (COALESCE(?w, ?x, IF(RAND() < 2, ?w, ?w)) AS ?z)"
   s" coalesce(sparql_test." GENERIC-ALIKE
   s" SELECT ?s ?z WHERE { ?s t:93 ?x OPTIONAL { ?s t:97 ?w } BIND(COALESCE(?w, ?x, ?nope) AS ?z) }"
   s" SELECT ?s ?z WHERE { ?s t:93 ?x OPTIONAL { ?s t:97 ?w } BIND(COALESCE(?w, ?x, IF(RAND() < 2, ?w, ?w)) AS ?z) }"
   s" coalesce(sparql_test." GENERIC-ALIKE
   s" SELECT ?z (COUNT(*) AS ?c) WHERE { { ?s t:96 ?w } UNION { ?s t:97 ?x } } GROUP BY (COALESCE(?w, ?x, ?nope) AS ?z)"
   s" SELECT ?z (COUNT(*) AS ?c) WHERE { { ?s t:96 ?w } UNION { ?s t:97 ?x } } GROUP BY (COALESCE(?w, ?x, IF(RAND() < 2, ?w, ?w)) AS ?z)"
   s" coalesce(sparql_test." GENERIC-ALIKE
   s" SELECT ?s ?z WHERE { ?s t:97 ?x . ?s t:93 ?y BIND(IF(?x > 2, ?x, ?y) AS ?z) }"
   s" SELECT ?s ?z WHERE { ?s t:97 ?x . ?s t:93 ?y BIND(IF(?x > 2, ?x, COALESCE(?y, ?nope)) AS ?z) }"
   s" WHEN false THEN coalesce(" GENERIC-ALIKE
   s" SELECT ?s ?z WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(IF(?x > 2, ?x, ?w) AS ?z) }"
   s" SELECT ?s ?z WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(IF(?x > 2, ?x, COALESCE(?w, ?nope)) AS ?z) }"
   s" WHEN false THEN coalesce(" GENERIC-ALIKE
   s" SELECT ?s ?z WHERE { ?s t:97 ?x . ?s t:96 ?w BIND(IF(ISNUMERIC(?x), ?w, ?x) AS ?z) }"
   s" SELECT ?s ?z WHERE { ?s t:97 ?x . ?s t:96 ?w BIND(IF(ISNUMERIC(COALESCE(?x, ?nope)), ?w, ?x) AS ?z) }"
   s" sparql.isnumeric(" GENERIC-ALIKE
   s" SELECT ?s ?w ?z WHERE { ?s t:97 ?x . ?s t:96 ?w BIND(IF(ISNUMERIC(?x), ?x, CONCAT(?w, '')) AS ?z) }"
   s" SELECT ?s ?w ?z WHERE { ?s t:97 ?x . ?s t:96 ?w BIND(IF(ISNUMERIC(COALESCE(?x, ?nope)), ?x, CONCAT(?w, '')) AS ?z) }"
   s" sparql.isnumeric(" GENERIC-ALIKE
   s" SELECT ?s ?x WHERE { ?s t:97 ?x FILTER(IRI(CONCAT('urn:test:', STR(?x))) = t:4) }"
   s" SELECT ?s ?x WHERE { ?s t:97 ?x FILTER(IRI(CONCAT('urn:test:', STR(?x))) = IRI('urn:test:4')) }"
   s" sparql.equal(" GENERIC-ALIKE
   s" SELECT ?s ?x ?b WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(IRI(CONCAT('urn:test:', ?w)) != t:z AS ?b) }"
   s" SELECT ?s ?x ?b WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(IRI(CONCAT('urn:test:', ?w)) != IRI('urn:test:z') AS ?b) }"
   s" sparql.equal(" GENERIC-ALIKE
   s" SELECT ?s ?x ?b WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(IRI(CONCAT('urn:test:', ?w)) IN (t:z, t:a) AS ?b) }"
   s" SELECT ?s ?x ?b WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(IRI(CONCAT('urn:test:', ?w)) IN (t:z, IRI('urn:test:a')) AS ?b) }"
   s" sparql.in(" GENERIC-ALIKE
   s" SELECT ?s ?x WHERE { ?s t:97 ?x FILTER(IRI(CONCAT('urn:test:', STR(?x))) NOT IN (t:4, t:1)) }"
   s" SELECT ?s ?x WHERE { ?s t:97 ?x FILTER(IRI(CONCAT('urn:test:', STR(?x))) NOT IN (t:4, IRI('urn:test:1'))) }"
   s" sparql.in(" GENERIC-ALIKE
   s" SELECT ?s ?x ?d WHERE { ?s t:88 ?x BIND(DATATYPE(?x) AS ?d) }"
   s" SELECT ?s ?x ?d WHERE { ?s t:88 ?x BIND(DATATYPE(COALESCE(?x, ?nope)) AS ?d) }"
   s" sparql.datatype(" GENERIC-ALIKE
   s" SELECT ?s ?x ?d WHERE { ?s t:93 ?x OPTIONAL { ?s t:97 ?w } BIND(DATATYPE(?w) AS ?d) }"
   s" SELECT ?s ?x ?d WHERE { ?s t:93 ?x OPTIONAL { ?s t:97 ?w } BIND(DATATYPE(COALESCE(?w, ?nope)) AS ?d) }"
   s" sparql.datatype(" GENERIC-ALIKE ;

\ `=`, `!=`, sameTerm, IN and NOT IN of two IRI columns, ?r unbound in some
\ rows, answer as the generic calls do, in a FILTER and in a BIND.
: IRI-COLUMNS ( -- )
   s" SELECT ?s ?x ?r WHERE { ?s t:97 ?x OPTIONAL { ?r t:96 ?w FILTER(?x < 2) } FILTER(?s = ?r) }"
   s" SELECT ?s ?x ?r WHERE { ?s t:97 ?x OPTIONAL { ?r t:96 ?w FILTER(?x < 2) } FILTER(?s = IF(RAND() < 2, ?r, ?r)) }"
   EQUAL-CALL GENERIC-ALIKE
   s" SELECT ?s ?x ?r WHERE { ?s t:97 ?x OPTIONAL { ?r t:96 ?w FILTER(?x < 2) } FILTER(!(?s = ?r)) }"
   s" SELECT ?s ?x ?r WHERE { ?s t:97 ?x OPTIONAL { ?r t:96 ?w FILTER(?x < 2) } FILTER(!(?s = IF(RAND() < 2, ?r, ?r))) }"
   EQUAL-CALL GENERIC-ALIKE
   s" SELECT ?s ?x ?r WHERE { ?s t:97 ?x OPTIONAL { ?r t:96 ?w FILTER(?x < 2) } FILTER(?s != ?r || ?x > 3) }"
   s" SELECT ?s ?x ?r WHERE { ?s t:97 ?x OPTIONAL { ?r t:96 ?w FILTER(?x < 2) } FILTER(?s != IF(RAND() < 2, ?r, ?r) || ?x > 3) }"
   EQUAL-CALL GENERIC-ALIKE
   s" SELECT ?s ?x ?r WHERE { ?s t:97 ?x OPTIONAL { ?r t:96 ?w FILTER(?x < 2) } FILTER(sameTerm(?s, ?r) || ?x > 3) }"
   s" SELECT ?s ?x ?r WHERE { ?s t:97 ?x OPTIONAL { ?r t:96 ?w FILTER(?x < 2) } FILTER(sameTerm(?s, IF(RAND() < 2, ?r, ?r)) || ?x > 3) }"
   s" sparql.sameterm(" GENERIC-ALIKE
   s" SELECT ?s ?x ?r WHERE { ?s t:97 ?x OPTIONAL { ?r t:96 ?w FILTER(?x < 2) } FILTER(!sameTerm(?s, ?r)) }"
   s" SELECT ?s ?x ?r WHERE { ?s t:97 ?x OPTIONAL { ?r t:96 ?w FILTER(?x < 2) } FILTER(!sameTerm(?s, IF(RAND() < 2, ?r, ?r))) }"
   s" sparql.sameterm(" GENERIC-ALIKE
   s" SELECT ?s ?x ?r WHERE { ?s t:97 ?x OPTIONAL { ?r t:96 ?w FILTER(?x < 2) } FILTER(?s IN (?r, ?r)) }"
   s" SELECT ?s ?x ?r WHERE { ?s t:97 ?x OPTIONAL { ?r t:96 ?w FILTER(?x < 2) } FILTER(?s IN (IF(RAND() < 2, ?r, ?r), ?r)) }"
   IN-CALL GENERIC-ALIKE
   s" SELECT ?s ?x ?r WHERE { ?s t:97 ?x OPTIONAL { ?r t:96 ?w FILTER(?x < 2) } FILTER(?s NOT IN (?r, ?r)) }"
   s" SELECT ?s ?x ?r WHERE { ?s t:97 ?x OPTIONAL { ?r t:96 ?w FILTER(?x < 2) } FILTER(?s NOT IN (IF(RAND() < 2, ?r, ?r), ?r)) }"
   IN-CALL GENERIC-ALIKE
   s" SELECT ?s ?r ?a ?b ?c ?d WHERE { ?s t:97 ?x OPTIONAL { ?r t:96 ?w FILTER(?x < 2) } BIND((?s = ?r) AS ?a) BIND((?s != ?r) AS ?b) BIND(IF(?s = ?r, 1, 2) AS ?c) BIND(COALESCE(?s != ?r, 3) AS ?d) }"
   s" SELECT ?s ?r ?a ?b ?c ?d WHERE { ?s t:97 ?x OPTIONAL { ?r t:96 ?w FILTER(?x < 2) } BIND((?s = IF(RAND() < 2, ?r, ?r)) AS ?a) BIND((?s != IF(RAND() < 2, ?r, ?r)) AS ?b) BIND(IF(?s = IF(RAND() < 2, ?r, ?r), 1, 2) AS ?c) BIND(COALESCE(?s != IF(RAND() < 2, ?r, ?r), 3) AS ?d) }"
   EQUAL-CALL GENERIC-ALIKE
   s" SELECT ?s ?r ?a WHERE { ?s t:97 ?x OPTIONAL { ?r t:96 ?w FILTER(?x < 2) } BIND(sameTerm(?s, ?r) AS ?a) }"
   s" SELECT ?s ?r ?a WHERE { ?s t:97 ?x OPTIONAL { ?r t:96 ?w FILTER(?x < 2) } BIND(sameTerm(?s, IF(RAND() < 2, ?r, ?r)) AS ?a) }"
   s" sparql.sameterm(" GENERIC-ALIKE
   s" SELECT ?s ?r ?a ?b ?c WHERE { ?s t:97 ?x OPTIONAL { ?r t:96 ?w FILTER(?x < 2) } BIND((?s IN (?r, ?s)) AS ?a) BIND((?r IN (?s, ?r)) AS ?b) BIND((?s NOT IN (?r, ?r)) AS ?c) }"
   s" SELECT ?s ?r ?a ?b ?c WHERE { ?s t:97 ?x OPTIONAL { ?r t:96 ?w FILTER(?x < 2) } BIND((?s IN (IF(RAND() < 2, ?r, ?r), ?s)) AS ?a) BIND((IF(RAND() < 2, ?r, ?r) IN (?s, ?r)) AS ?b) BIND((?s NOT IN (IF(RAND() < 2, ?r, ?r), ?r)) AS ?c) }"
   IN-CALL GENERIC-ALIKE ;

\ No two solutions share every ORDER BY key, so ordered ones compare in
\ order.
: AGGREGATE-VALUES ( -- )
   s" SELECT ?s (COUNT(?x) AS ?c) (COUNT(DISTINCT ?x) AS ?d) WHERE { ?s t:97 ?x } GROUP BY ?s HAVING(COUNT(DISTINCT ?x) > 1) ORDER BY DESC(?c) ?s"
   false s" sparql.number(count( sparql.relation(" TYPED-IN-ORDER
   s" SELECT ?s (MIN(?x) AS ?lo) (MAX(?x) AS ?hi) WHERE { ?s t:97 ?x } GROUP BY ?s HAVING(MAX(?x) > 1) ORDER BY ?lo ?s"
   false s" sparql.min( sparql.max( sparql.relation(" TYPED-IN-ORDER
   s" SELECT ?s (MIN(?x) AS ?lo) (MAX(?x) AS ?hi) WHERE { ?s t:98 ?x } GROUP BY ?s HAVING(MIN(?x) < 'b') ORDER BY DESC(?hi) ?s"
   false s" sparql.min( sparql.max( sparql.relation(" TYPED-IN-ORDER
   s" SELECT ?g (MIN(?x) AS ?lo) (MAX(?x) AS ?hi) WHERE { ?s t:89 ?x BIND(?s IN (t:2, t:3, t:4) AS ?g) } GROUP BY ?g HAVING(MIN(?x) < '2020-06-01T12:00:00.4Z'^^<http://www.w3.org/2001/XMLSchema#dateTime>) ORDER BY ?hi"
   false s" sparql.min( sparql.max( sparql.relation(" TYPED-IN-ORDER
   s" SELECT ?s (SAMPLE(?x) AS ?a) WHERE { ?s t:89 ?x } GROUP BY ?s HAVING(SAMPLE(?x) > '2020-06-01T12:00:00Z'^^<http://www.w3.org/2001/XMLSchema#dateTime>) ORDER BY ?a"
   false s" sparql.relation( sparql.order(" TYPED-IN-ORDER
   s" SELECT ?s (SAMPLE(?x) AS ?a) WHERE { ?s t:96 ?x FILTER(?x != 'b' && ?x != 'B' && ?x != 'a' && ?x != '' && ?x != 'z') } GROUP BY ?s HAVING(SAMPLE(?x) > 'a') ORDER BY ?a"
   s" SELECT ?s (SAMPLE(COALESCE(?x, IF(RAND() < 2, ?x, ?x))) AS ?a) WHERE { ?s t:96 ?x FILTER(?x != 'b' && ?x != 'B' && ?x != 'a' && ?x != '' && ?x != 'z') } GROUP BY ?s HAVING(SAMPLE(COALESCE(?x, IF(RAND() < 2, ?x, ?x))) > 'a') ORDER BY ?a"
   s" any_value(coalesce(" GENERIC-IN-ORDER
   s" SELECT ?s (SAMPLE(COALESCE(?x, ?nope)) AS ?a) WHERE { ?s t:96 ?x FILTER(?x != 'b' && ?x != 'B' && ?x != 'a' && ?x != '' && ?x != 'z') } GROUP BY ?s HAVING(SAMPLE(COALESCE(?x, ?nope)) > 'a') ORDER BY ?a"
   s" SELECT ?s (SAMPLE(COALESCE(?x, IF(RAND() < 2, ?x, ?x))) AS ?a) WHERE { ?s t:96 ?x FILTER(?x != 'b' && ?x != 'B' && ?x != 'a' && ?x != '' && ?x != 'z') } GROUP BY ?s HAVING(SAMPLE(COALESCE(?x, IF(RAND() < 2, ?x, ?x))) > 'a') ORDER BY ?a"
   s" any_value(coalesce(" GENERIC-IN-ORDER
   s" SELECT ?s (GROUP_CONCAT(DISTINCT ?x; SEPARATOR='|') AS ?c) WHERE { ?s t:98 ?x } GROUP BY ?s HAVING(STRLEN(GROUP_CONCAT(DISTINCT ?x; SEPARATOR='|')) > 3) ORDER BY ?c"
   false s" sparql.term(coalesce( sparql.order(" TYPED-IN-ORDER
   s" SELECT ?s (GROUP_CONCAT(?x) AS ?c) WHERE { ?s t:97 ?x } GROUP BY ?s HAVING(CONTAINS(GROUP_CONCAT(?x), '2')) ORDER BY DESC(?c)"
   false s" sparql.term(coalesce(" TYPED-IN-ORDER
   s" SELECT ?s (MIN(?w) AS ?lo) (MAX(?w) AS ?hi) WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } } GROUP BY ?s HAVING(COUNT(?x) > 1) ORDER BY ?lo ?s"
   true s" sparql.min( sparql.max(" TYPED-IN-ORDER
   s" SELECT (MIN(?x) AS ?lo) (MAX(?x) AS ?hi) WHERE { ?s t:79 ?x }"
   true s" sparql.min( sparql.max(" TYPED
   s" SELECT (MIN(?s) AS ?lo) (MAX(?s) AS ?hi) WHERE { ?s t:97 ?x }"
   true s" sparql.min( sparql.max(" TYPED
   s" SELECT ?s (COUNT(?x) AS ?c) (MIN(?x) AS ?lo) (MAX(?x) AS ?hi) WHERE { { ?s t:97 ?x } UNION { ?s t:95 ?x } } GROUP BY ?s HAVING(MAX(?x) > 2) ORDER BY ?c ?s"
   false s" sparql.number(coalesce( sparql.min( sparql.max( sparql.relation("
   TYPED-IN-ORDER
   s" SELECT ?s (COUNT(?x) AS ?c) (MIN(?x) AS ?lo) (MAX(?x) AS ?hi) WHERE { { ?s t:96 ?x } UNION { ?s t:98 ?x } } GROUP BY ?s HAVING(COUNT(?x) > 2) ORDER BY DESC(?lo) ?s"
   false s" sparql.number(coalesce( sparql.min( sparql.max( sparql.relation("
   TYPED-IN-ORDER
   s" SELECT ?s (SAMPLE(?x) AS ?a) (MIN(?x) AS ?lo) WHERE { { ?s t:89 ?x FILTER(?s != t:2) } UNION { ?s t:89 ?x FILTER(?s != t:3) } } GROUP BY ?s HAVING(MIN(?x) > '2020-06-01T00:00:00Z'^^<http://www.w3.org/2001/XMLSchema#dateTime>) ORDER BY ?a ?s"
   false s" sparql.min( sparql.relation( sparql.order(" TYPED-IN-ORDER
   s" SELECT ?s (SAMPLE(?x) AS ?a) WHERE { { ?s t:96 ?x FILTER(?x = 'é') } UNION { ?s t:98 ?x FILTER(?x = 'c') } } GROUP BY ?s HAVING(SAMPLE(?x) > 'b') ORDER BY ?a"
   s" SELECT ?s (SAMPLE(COALESCE(?x, IF(RAND() < 2, ?x, ?x))) AS ?a) WHERE { { ?s t:96 ?x FILTER(?x = 'é') } UNION { ?s t:98 ?x FILTER(?x = 'c') } } GROUP BY ?s HAVING(SAMPLE(COALESCE(?x, IF(RAND() < 2, ?x, ?x))) > 'b') ORDER BY ?a"
   s" any_value(coalesce(" GENERIC-IN-ORDER
   s" SELECT ?p (COUNT(?x) AS ?c) (COUNT(DISTINCT ?x) AS ?d) WHERE { ?s ?p ?x } GROUP BY ?p HAVING(COUNT(DISTINCT ?x) > 3) ORDER BY ?d ?p"
   false s" sparql.number(count( sparql.relation(" TYPED-IN-ORDER
   s" SELECT ?s (GROUP_CONCAT(?x; SEPARATOR='|') AS ?c) (COUNT(DISTINCT ?x) AS ?d) WHERE { { ?s t:96 ?x } UNION { ?s t:98 ?x } } GROUP BY ?s HAVING(COUNT(DISTINCT ?x) > 2) ORDER BY ?c"
   false s" sparql.term(coalesce( sparql.number(count( sparql.relation("
   TYPED-IN-ORDER ;

: ORDER-TYPED-IN ( str bool ^ARENA:arena -- )
   {: q:str generic:bool a:^ :}
   q generic s" sparql.order(" TYPED-SQL a ORDER-STORE
   UNTYPED-SQL a ORDER-STORE true a ALIKE-ORDER-ON drop ;

: ORDER-TYPED ( str bool -- ) [: ORDER-TYPED-IN ;] ARENA:WITH ;

: ORDER-GENERIC-IN ( str str str ^ARENA:arena -- )
   {: q:str g:str call:str a:^ :}
   q g call TYPED-SQL a ORDER-STORE true a GENERIC-ON ;

: ORDER-GENERIC ( str str str -- ) [: ORDER-GENERIC-IN ;] ARENA:WITH ;

: SPREAD-ORDERS ( -- )
   s" SELECT ?z WHERE { { ?s t:97 ?x } UNION { ?s t:96 ?w } UNION { ?s t:89 ?i } UNION { ?s t:79 ?b } UNION { ?o t:87 ?t } UNION { ?q t:88 ?e } BIND(COALESCE(?x, ?w, ?i, ?b, ?o) AS ?z) } ORDER BY ?z"
   false ORDER-TYPED
   s" SELECT ?z WHERE { { ?s t:97 ?x } UNION { ?s t:96 ?w } UNION { ?s t:89 ?i } UNION { ?s t:79 ?b } UNION { ?o t:87 ?t } UNION { ?q t:88 ?e } BIND(COALESCE(?x, ?w, ?i, ?b, ?o) AS ?z) } ORDER BY DESC(?z)"
   false ORDER-TYPED
   s" SELECT ?z WHERE { { ?s t:97 ?x } UNION { ?s t:96 ?w } UNION { ?s t:89 ?i } UNION { ?s t:79 ?b } UNION { ?o t:87 ?t } UNION { ?q t:88 ?e } BIND(COALESCE(?x, ?w, ?i, ?b, ?o) AS ?z) } ORDER BY DESC(?z)"
   s" SELECT ?z WHERE { { ?s t:97 ?x } UNION { ?s t:96 ?w } UNION { ?s t:89 ?i } UNION { ?s t:79 ?b } UNION { ?o t:87 ?t } UNION { ?q t:88 ?e } BIND(COALESCE(?x, ?w, ?i, ?b, ?o, IF(RAND() < 2, ?x, ?x)) AS ?z) } ORDER BY DESC(?z)"
   s" coalesce(sparql_test." ORDER-GENERIC
   s" SELECT ?z WHERE { { ?s t:97 ?x } UNION { ?s t:96 ?w } UNION { ?s t:89 ?i } UNION { ?s t:79 ?b } UNION { ?o t:87 ?t } UNION { ?q t:88 ?e } BIND(COALESCE(?x, ?w, ?i, ?b, ?o, ?nope) AS ?z) } ORDER BY DESC(?z)"
   s" SELECT ?z WHERE { { ?s t:97 ?x } UNION { ?s t:96 ?w } UNION { ?s t:89 ?i } UNION { ?s t:79 ?b } UNION { ?o t:87 ?t } UNION { ?q t:88 ?e } BIND(COALESCE(?x, ?w, ?i, ?b, ?o, IF(RAND() < 2, ?x, ?x)) AS ?z) } ORDER BY DESC(?z)"
   s" coalesce(sparql_test." ORDER-GENERIC
   s" SELECT ?z WHERE { { ?s t:97 ?x } UNION { ?s t:94 ?d } UNION { ?s t:88 ?e } UNION { ?q t:87 ?t } BIND(COALESCE(?x, ?d, ?e) AS ?z) } ORDER BY ?z"
   true ORDER-TYPED
   s" SELECT ?z WHERE { { ?s t:97 ?x } UNION { ?s t:94 ?d } UNION { ?s t:88 ?e } UNION { ?q t:87 ?t } BIND(COALESCE(?x, ?d, ?e) AS ?z) } ORDER BY DESC(?z)"
   s" SELECT ?z WHERE { { ?s t:97 ?x } UNION { ?s t:94 ?d } UNION { ?s t:88 ?e } UNION { ?q t:87 ?t } BIND(COALESCE(?x, ?d, ?e, IF(RAND() < 2, ?x, ?x)) AS ?z) } ORDER BY DESC(?z)"
   s" coalesce(sparql_test." ORDER-GENERIC
   s" SELECT ?s ?z WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(IF(?x > 1, ?w, ?x) AS ?z) } ORDER BY DESC(?z) ?s"
   false ORDER-TYPED
   s" SELECT ?s ?z WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(IF(?x > 1, ?w, ?x) AS ?z) } ORDER BY ?z ?s"
   s" SELECT ?s ?z WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(IF(?x > 1, ?w, COALESCE(?x, ?nope)) AS ?z) } ORDER BY ?z ?s"
   s" WHEN false THEN coalesce(" ORDER-GENERIC
   s" SELECT ?s ?x WHERE { ?s t:87 ?t OPTIONAL { ?s t:77 ?x } } ORDER BY ?x ?s"
   true ORDER-TYPED
   s" SELECT ?s ?x WHERE { ?s t:77 ?x } ORDER BY DESC(?x) ?s"
   s" SELECT ?s ?x WHERE { ?s t:77 ?x } ORDER BY DESC(COALESCE(?x, IF(RAND() < 2, ?x, ?x))) ?s"
   s" sparql.order(coalesce(" ORDER-GENERIC
   s" SELECT ?s ?w WHERE { ?s t:76 ?w } ORDER BY DESC(?w) ?s"
   true ORDER-TYPED
   s" SELECT ?s ?w WHERE { ?s t:76 ?w } ORDER BY ?w ?s"
   s" SELECT ?s ?w WHERE { ?s t:76 ?w } ORDER BY COALESCE(?w, IF(RAND() < 2, ?w, ?w)) ?s"
   s" sparql.order(coalesce(" ORDER-GENERIC
   s" SELECT ?z WHERE { { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(COALESCE(?w, ?x) AS ?z) } UNION { ?s t:98 ?w OPTIONAL { ?s t:95 ?x } BIND(IF(?x > 2, ?x, ?w) AS ?z) } } ORDER BY ?z"
   false ORDER-TYPED
   s" SELECT ?z WHERE { { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(COALESCE(?w, ?x) AS ?z) } UNION { ?s t:98 ?w OPTIONAL { ?s t:95 ?x } BIND(IF(?x > 2, ?x, ?w) AS ?z) } } ORDER BY DESC(?z)"
   s" SELECT ?z WHERE { { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(COALESCE(?w, ?x, IF(RAND() < 2, ?w, ?w)) AS ?z) } UNION { ?s t:98 ?w OPTIONAL { ?s t:95 ?x } BIND(IF(?x > 2, ?x, COALESCE(?w, IF(RAND() < 2, ?w, ?w))) AS ?z) } } ORDER BY DESC(?z)"
   s" coalesce(sparql_test." ORDER-GENERIC ;

\ A branch writes a native column it leaves unbound as NULL of the type its
\ shape states, else through the shape's input function.
: UNBOUND-COLUMNS ( -- )
   s" SELECT * WHERE { { ?s t:97 ?x } UNION { ?s t:96 ?w } UNION { ?s t:89 ?i } UNION { ?s t:79 ?b } UNION { ?o t:87 ?t } } ORDER BY ?x ?w ?i ?b ?t ?s"
   false s" sparql_test.number(NULL::jsonb) sparql_test.string(NULL::jsonb) sparql_test.instant(NULL::jsonb) sparql_test.flag(NULL::jsonb) sparql_test.time(NULL::jsonb) sparql_test.id(NULL::jsonb)"
   TYPED-IN-ORDER ;

\ A union's column of numbers, or strings, and constants their shape keeps
\ is native, NULL where a branch leaves it unbound, and orders natively.
: KEPT-CONSTANTS ( -- )
   s" SELECT ?s ?x (BOUND(?x) AS ?b) (COALESCE(?x, -5) AS ?c) WHERE { { ?s t:97 ?x } UNION { ?s t:96 ?w BIND(1 AS ?x) } UNION { ?s t:89 ?i } } ORDER BY ?x ?s"
   false s" sparql.order(" TYPED-IN-ORDER
   s" SELECT ?s ?x WHERE { { ?s t:89 ?i } UNION { ?s t:96 ?w BIND(1 AS ?x) } UNION { ?s t:97 ?x } } ORDER BY DESC(?x) ?s"
   false s" sparql.order(" TYPED-IN-ORDER
   s" SELECT DISTINCT ?x WHERE { { ?s t:97 ?x } UNION { ?s t:96 ?w BIND(1 AS ?x) } UNION { ?s t:89 ?i } } ORDER BY ?x"
   false s" sparql.order(" TYPED-IN-ORDER
   s" SELECT ?x (COUNT(*) AS ?n) WHERE { { ?s t:97 ?x } UNION { ?s t:96 ?w BIND(1 AS ?x) } UNION { ?s t:89 ?i } } GROUP BY ?x ORDER BY DESC(?x)"
   false s" sparql.order(" TYPED-IN-ORDER
   s" SELECT ?s ?x WHERE { { ?s t:97 ?n BIND(IF(?n > 'a', 2, 1) AS ?x) } UNION { ?s t:96 ?w BIND(1 AS ?x) } } ORDER BY ?x ?s"
   false s" sparql.order(" TYPED-IN-ORDER
   s" SELECT ?s ?x WHERE { { ?s t:97 ?n BIND(10 AS ?x) } UNION { ?s t:96 ?w BIND(9 AS ?x) } } ORDER BY ?x ?s"
   false s" sparql.order(" TYPED-IN-ORDER
   s" SELECT ?s ?x WHERE { { ?s t:96 ?x } UNION { ?s t:97 ?n BIND('B' AS ?x) } UNION { ?s t:89 ?i } } ORDER BY ?x ?s"
   false s" sparql.order(" TYPED-IN-ORDER
   \ A constant the number shape does not hold keeps its term.
   s" SELECT ?s ?x WHERE { { ?s t:97 ?x } UNION { ?s t:96 ?w BIND('01'^^<http://www.w3.org/2001/XMLSchema#integer> AS ?x) } } ORDER BY ?x ?s"
   true s" sparql.order(" TYPED-IN-ORDER
   s" SELECT ?s ?x WHERE { { ?s t:79 ?x } UNION { ?s t:97 ?n BIND('1'^^<http://www.w3.org/2001/XMLSchema#boolean> AS ?x) } UNION { ?s t:89 ?i } } ORDER BY ?x ?s"
   true s" sparql.order(" TYPED-IN-ORDER
   \ ?x, a constant or else a string, is no constant.
   s" SELECT ?s ?x WHERE { { ?s t:96 ?w OPTIONAL { ?s t:97 ?n BIND(1 AS ?x) FILTER(?n > 2) } OPTIONAL { ?s t:96 ?x } } UNION { ?s t:97 ?x } } ORDER BY ?x ?s"
   true s" sparql.order(" TYPED-IN-ORDER ;

\ The query's statements on both descriptions fail alike past the byte
\ limit, the typed one holding the kept text and not the test's call.
: TYPED-OVER-IN ( str str str ^ARENA:arena -- )
   {: q:str call:str kept:str a:^ :}
   q TYPED-SQL a EDGE-STORE a ANSWER-ON {: tsql:^ tdoc:^ :}
   q UNTYPED-SQL a EDGE-STORE a ANSWER-ON {: psql:^ pdoc:^ :}
   tsql $ call HELD 0 T=
   tsql $ kept STR:CONTAINS? TTRUE
   tdoc $ pdoc $ T$=
   tdoc $ s" 54000: SPARQL value exceeds 1048576 bytes" STR:STARTS-WITH?
   TTRUE ;

: TYPED-OVER ( str str str -- ) [: TYPED-OVER-IN ;] ARENA:WITH ;

\ Past the byte limit the query's untyped statement fails, and its typed
\ one, with the kept text and no test call or bound `(CASE WHEN`, answers w.
: TYPED-PAST-IN ( str str str str ^ARENA:arena -- )
   {: q:str call:str kept:str w:str a:^ :}
   q TYPED-SQL a EDGE-STORE a ANSWER-ON {: tsql:^ tdoc:^ :}
   q UNTYPED-SQL a EDGE-STORE a ANSWER-ON {: psql:^ pdoc:^ :}
   tsql $ call HELD 0 T=
   tsql $ kept STR:CONTAINS? TTRUE
   tsql $ s" (CASE WHEN" STR:CONTAINS? TFALSE
   tdoc $ w a UNQUOTE $ a false SAME? TTRUE
   pdoc $ s" 54000: SPARQL value exceeds 1048576 bytes" STR:STARTS-WITH?
   TTRUE ;

: TYPED-PAST ( str str str str -- ) [: TYPED-PAST-IN ;] ARENA:WITH ;

\ Native CONCAT holds the byte limit as the generic call does: up to it
\ answers, past it fails; LCASE and UCASE of a column tested against a
\ literal have none.
: TYPED-GROWTHS ( -- )
   s" ASK { t:1 t:86 ?x FILTER(CONTAINS(LCASE(?x), 'q')) }"
   CONTAINS-CALL CASED TYPED-KEEPS
   s" ASK { t:2 t:86 ?x FILTER(CONTAINS(UCASE(?x), 'X')) }"
   CONTAINS-CALL CASED TYPED-KEEPS
   s" ASK { t:2 t:86 ?x FILTER(STRSTARTS(CONCAT(?x, ?x), 'x')) }"
   STARTS-CALL JOINED TYPED-KEEPS
   s" ASK { t:3 t:86 ?x FILTER(CONTAINS(LCASE(?x), 'q')) }"
   CONTAINS-CALL CASED s" {'head':{},'boolean':false}" TYPED-PAST
   s" ASK { t:2 t:86 ?x FILTER(STRSTARTS(CONCAT(?x, 'y', ?x), 'x')) }"
   STARTS-CALL JOINED TYPED-OVER
   s" ASK { t:2 t:86 ?x FILTER(STRSTARTS(CONCAT(IF(?x != 'q', CONCAT(?x, ''), 'z'), ?x), 'x')) }"
   STARTS-CALL JOINED TYPED-KEEPS
   s" ASK { t:2 t:86 ?x FILTER(STRSTARTS(CONCAT(IF(?x != 'q', CONCAT(?x, 'y'), 'z'), ?x), 'x')) }"
   STARTS-CALL JOINED TYPED-OVER
   \ A choice past the limit fails beside an argument that is unbound.
   s" ASK { t:2 t:86 ?x OPTIONAL { t:3 t:96 ?w } FILTER(STRSTARTS(CONCAT(COALESCE(CONCAT(?x, 'y', ?x), 'z'), ?w), 'x')) }"
   STARTS-CALL JOINED TYPED-OVER
   \ What a COALESCE joins before an unbound operand counts though it passes
   \ the arm, and LIKE's LCASE of a choice keeps the choice's own bound.
   s" ASK { t:2 t:86 ?x OPTIONAL { t:3 t:96 ?w } FILTER(STRSTARTS(CONCAT(COALESCE(CONCAT(?w, CONCAT(?x, 'y', ?x)), 'z'), 'q'), 'z')) }"
   STARTS-CALL JOINED TYPED-OVER
   \ An IF's branch counts its texts beside an unbound operand.
   s" ASK { t:2 t:86 ?x OPTIONAL { t:3 t:96 ?w } FILTER(STRSTARTS(CONCAT(IF(?x != 'q', CONCAT(?w, CONCAT(?x, 'y', ?x)), 'z'), 'q'), 'z')) }"
   STARTS-CALL JOINED TYPED-OVER
   s" ASK { t:2 t:86 ?x FILTER(CONTAINS(LCASE(IF(?x != 'q', CONCAT(?x, 'y', ?x), 'z')), 'q')) }"
   CONTAINS-CALL CASED TYPED-OVER
   \ An arm never taken raises nothing: a SUBSTR of a text past the limit, a
   \ BIND of a REGEX whose bad pattern is read from rows, not a constant.
   s" ASK { t:2 t:86 ?x FILTER(STRSTARTS(CONCAT(COALESCE(CONCAT('a', 'b'), CONCAT(SUBSTR(CONCAT(?x, 'y', ?x), 1, 3), 'z')), 'q'), 'a')) }"
   STARTS-CALL JOINED TYPED-KEEPS
   s" SELECT ?x WHERE { ?s t:96 ?x VALUES ?x2 { '*' '+' } BIND(IF(REGEX(?x, ?x2), ?x, 'c') AS ?r) FILTER(STRSTARTS(CONCAT(COALESCE(CONCAT(?x, 'b'), CONCAT(?r, 'd')), 'q'), 'b')) }"
   STARTS-CALL JOINED TYPED-KEEPS
   s" ASK { t:4 t:86 ?x FILTER(CONTAINS(UCASE(?x), 'Q')) }"
   CONTAINS-CALL CASED s" {'head':{},'boolean':false}" TYPED-PAST ;

\ Choices and STR of built texts inside a built text answer as the generic
\ calls do: an erroring test, an unbound branch, a passed arm, a settled IF.
: TYPED-HOLDERS ( -- )
   s" SELECT ?s ?x ?w ?c WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(CONCAT(IF(?w != 'b', CONCAT(?w, '1'), ?nope), '.') AS ?c) }"
   true s" sparql.concat(" TYPED
   s" SELECT ?s ?x ?w ?c WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(CONCAT(COALESCE(CONCAT(?w, ':'), UCASE(LCASE(?w)), 'none'), STR(COALESCE(LCASE(CONCAT(?w, 'A')), 'u')), '.') AS ?c) }"
   true s" sparql.concat( sparql.lcase(" TYPED
   s" SELECT ?s ?x ?w ?c WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(UCASE(IF(?x > 1, CONCAT(IF(?x > 2, CONCAT(?w, 'a'), 'b'), 'c'), IF(isIRI(?s), 'd', ?w))) AS ?c) }"
   true s" sparql.concat( sparql.ucase(" TYPED
   s" SELECT ?s ?x ?w ?c WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(CONCAT(IF(isIRI(?s), CONCAT(?w, 'a'), 'b'), STR(COALESCE(CONCAT(?w, 'c'), ?x)), '.') AS ?c) }"
   true s" sparql.concat(" TYPED ;

\ A built text whose argument holds a built text of its own answers as the
\ generic calls do: within its bound and past it, with a language tag, in an
\ aggregate, over one, and over an EXISTS.
: TYPED-NESTS ( -- )
   s" SELECT ?s (STRLEN(?c) AS ?n) WHERE { VALUES ?s { t:1 t:2 } ?s t:86 ?x BIND(LCASE(IF(CONTAINS(CONCAT(?x, 'Q'), 'Q'), ?x, 'B')) AS ?c) }"
   true s" sparql.lcase(" TYPED
   s" ASK { t:2 t:86 ?x FILTER(STRSTARTS(CONCAT(SUBSTR(CONCAT(?x, 'y'), 1), ?x), 'x')) }"
   STARTS-CALL JOINED TYPED-OVER
   s" SELECT ?s ?x ?t ?u ?v WHERE { ?s t:97 ?n OPTIONAL { ?s t:96 ?x } BIND(LCASE(IF(CONTAINS(LCASE(?x), 'b'), ?x, 'A'@en)) AS ?t) BIND(LCASE(STR(IF(CONTAINS(LCASE(?x), 'b'), ?x, 'A'@en))) AS ?u) BIND(UCASE(CONCAT(SUBSTR(CONCAT(?x, 'c'), 1), SUBSTR(LCASE(?x), 1))) AS ?v) }"
   true s" sparql.lcase( sparql.ucase( sparql.concat(" TYPED
   s" SELECT ?s (MAX(LCASE(STR(IF(CONTAINS(?x, LCASE(SUBSTR(?x, 1))), ?x, 'Q')))) AS ?m) (LCASE(SUBSTR(UCASE(MIN(?x)), 1)) AS ?l) WHERE { ?s t:96 ?x } GROUP BY ?s HAVING(CONCAT(SUBSTR(UCASE(MAX(?x)), 1), STR(COUNT(*) > 3)) != 'Ztrue')"
   true s" sparql.lcase( sparql.ucase( sparql.concat(" TYPED
   s" SELECT ?s ?x WHERE { ?s t:96 ?x FILTER(?x != LCASE(CONCAT(STR(EXISTS { ?s t:98 ?y FILTER(?y = UCASE(?x)) }), ?x))) FILTER('true' = LCASE(STR(EXISTS { ?s t:98 ?y FILTER(?y = LCASE(?x)) }))) }"
   true s" sparql.lcase( sparql.concat(" TYPED ;

\ A comparison of an instant column and instants compares natively,
\ alike with the generic call.
: TYPED-INSTANTS ( -- )
   s" SELECT ?s ?x WHERE { ?s t:89 ?x FILTER(?x = '2020-06-01T12:00:00'^^<http://www.w3.org/2001/XMLSchema#dateTime>) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:89 ?x FILTER(?x != '2020-06-01T14:00:00+02:00'^^<http://www.w3.org/2001/XMLSchema#dateTime>) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:89 ?x FILTER(?x < '2020-06-01T07:00:00.5-05:00'^^<http://www.w3.org/2001/XMLSchema#dateTime>) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:89 ?x FILTER(?x <= '2020-06-01T12:00:00.500Z'^^<http://www.w3.org/2001/XMLSchema#dateTime>) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:89 ?x FILTER(?x > '2020-06-01T12:00:00.1234569Z'^^<http://www.w3.org/2001/XMLSchema#dateTime>) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:89 ?x FILTER('2020-06-01T12:00:00Z'^^<http://www.w3.org/2001/XMLSchema#dateTime> >= ?x) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:89 ?x FILTER(?x IN ('2020-06-01T12:00:00Z'^^<http://www.w3.org/2001/XMLSchema#dateTime>, '0001-01-01T00:00:00'^^<http://www.w3.org/2001/XMLSchema#dateTime>, 'noon'^^<http://www.w3.org/2001/XMLSchema#dateTime>)) }"
   false IN-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:89 ?x FILTER(?x NOT IN ('9999-12-31T23:59:59.999999Z'^^<http://www.w3.org/2001/XMLSchema#dateTime>, '2020-06-01T12:00:00.5+00:00'^^<http://www.w3.org/2001/XMLSchema#dateTime>)) }"
   false IN-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:89 ?x FILTER(?x = 'noon'^^<http://www.w3.org/2001/XMLSchema#dateTime> || ?x < '2020-13-01T00:00:00Z'^^<http://www.w3.org/2001/XMLSchema#dateTime>) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x ?r ?y WHERE { ?s t:89 ?x . ?r t:89 ?y FILTER(?x < ?y) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?y WHERE { ?s t:97 ?n OPTIONAL { ?s t:89 ?y } FILTER(!(?y < '2020-06-01T12:00:00.2Z'^^<http://www.w3.org/2001/XMLSchema#dateTime>)) }"
   false RELATION-CALL TYPED
   \ An xsd:date against instants stays generic.
   s" SELECT ?s ?x WHERE { ?s t:89 ?x FILTER(?x < '2020-06-02'^^<http://www.w3.org/2001/XMLSchema#date>) }"
   true RELATION-CALL TYPED ;

\ A comparison of a date column and xsd:date literals compares natively,
\ alike with the generic call, its years and months excluded.
: TYPED-DATES ( -- )
   s" SELECT ?s ?x WHERE { ?s t:88 ?x FILTER(?x = '2020-06-01'^^<http://www.w3.org/2001/XMLSchema#date>) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:88 ?x FILTER(?x != '2020-06-01+02:00'^^<http://www.w3.org/2001/XMLSchema#date>) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:88 ?x FILTER(?x < '2020-06-02-05:00'^^<http://www.w3.org/2001/XMLSchema#date>) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:88 ?x FILTER(?x <= '2020-06-01+00:00'^^<http://www.w3.org/2001/XMLSchema#date>) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:88 ?x FILTER(?x > '2020-05-31Z'^^<http://www.w3.org/2001/XMLSchema#date>) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:88 ?x FILTER('2020-06-01'^^<http://www.w3.org/2001/XMLSchema#date> >= ?x) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:88 ?x FILTER(?x IN ('2020-06-01'^^<http://www.w3.org/2001/XMLSchema#date>, '0001-01-01'^^<http://www.w3.org/2001/XMLSchema#date>, '2020-02-30'^^<http://www.w3.org/2001/XMLSchema#date>)) }"
   false IN-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:88 ?x FILTER(?x NOT IN ('9999-12-31Z'^^<http://www.w3.org/2001/XMLSchema#date>, 'noon'^^<http://www.w3.org/2001/XMLSchema#date>)) }"
   false IN-CALL TYPED
   \ Two date variables stay generic.
   s" SELECT ?s ?x ?r ?y WHERE { ?s t:88 ?x . ?r t:88 ?y FILTER(?x < ?y) }"
   true RELATION-CALL TYPED
   s" SELECT ?s ?x ?r ?y WHERE { ?s t:88 ?x . ?r t:88 ?y FILTER(?x = ?y) }"
   true EQUAL-CALL TYPED
   s" SELECT ?s ?x ?r ?y WHERE { ?s t:88 ?x . ?r t:88 ?y FILTER(?x IN (?y)) }"
   true IN-CALL TYPED
   s" SELECT ?s ?y WHERE { ?s t:97 ?n OPTIONAL { ?s t:88 ?y } FILTER(!(?y >= '2020-06-01'^^<http://www.w3.org/2001/XMLSchema#date>)) }"
   false RELATION-CALL TYPED
   \ An xsd:dateTime against dates stays generic.
   s" SELECT ?s ?x WHERE { ?s t:88 ?x FILTER(?x < '2020-06-02T00:00:00Z'^^<http://www.w3.org/2001/XMLSchema#dateTime>) }"
   true RELATION-CALL TYPED
   \ A date shape holding more than dates stays generic.
   s" SELECT ?s ?x WHERE { ?s t:88 ?x FILTER(?x < '2020-06-02'^^<http://www.w3.org/2001/XMLSchema#date>) }"
   true RELATION-CALL MIXED ;

\ A comparison of a time column and times in UTC compares natively,
\ alike with the generic call.
: TYPED-TIMES ( -- )
   s" SELECT ?s ?x WHERE { ?s t:87 ?x FILTER(?x = '07:00:00'^^<http://www.w3.org/2001/XMLSchema#time>) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:87 ?x FILTER(?x != '06:00:00Z'^^<http://www.w3.org/2001/XMLSchema#time>) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:87 ?x FILTER(?x < '08:00:00.5+00:00'^^<http://www.w3.org/2001/XMLSchema#time>) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:87 ?x FILTER(?x <= '08:00:00.50Z'^^<http://www.w3.org/2001/XMLSchema#time>) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:87 ?x FILTER(?x > '06:00:00-00:00'^^<http://www.w3.org/2001/XMLSchema#time>) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:87 ?x FILTER('07:00:00Z'^^<http://www.w3.org/2001/XMLSchema#time> >= ?x) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:87 ?x FILTER(?x IN ('07:00:00'^^<http://www.w3.org/2001/XMLSchema#time>, '00:00:00Z'^^<http://www.w3.org/2001/XMLSchema#time>, 'noon'^^<http://www.w3.org/2001/XMLSchema#time>)) }"
   false IN-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:87 ?x FILTER(?x NOT IN ('23:59:59'^^<http://www.w3.org/2001/XMLSchema#time>, '08:00:00.5+00:00'^^<http://www.w3.org/2001/XMLSchema#time>)) }"
   false IN-CALL TYPED
   s" SELECT ?s ?x ?r ?y WHERE { ?s t:87 ?x . ?r t:87 ?y FILTER(?x < ?y) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x ?r ?y WHERE { ?s t:87 ?x . ?r t:87 ?y FILTER(?x = ?y) }"
   false EQUAL-CALL TYPED
   \ 24:00:00 is after 23:59:59 and unequal to 00:00:00.
   s" SELECT ?s ?x WHERE { ?s t:87 ?x FILTER(?x > '23:59:59'^^<http://www.w3.org/2001/XMLSchema#time>) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:87 ?x FILTER(?x = '24:00:00'^^<http://www.w3.org/2001/XMLSchema#time>) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:87 ?x FILTER(?x != '00:00:00'^^<http://www.w3.org/2001/XMLSchema#time>) }"
   false EQUAL-CALL TYPED
   \ A time in another zone stays generic.
   s" SELECT ?s ?x WHERE { ?s t:87 ?x FILTER(?x < '09:00:00+02:00'^^<http://www.w3.org/2001/XMLSchema#time>) }"
   true RELATION-CALL TYPED
   s" SELECT ?s ?x WHERE { ?s t:87 ?x FILTER(?x = '09:00:00+02:00'^^<http://www.w3.org/2001/XMLSchema#time>) }"
   true EQUAL-CALL TYPED ;

\ A boolean column's compare or test reads the column, alike with the generic
\ call: a NULL column holds no triple and an unbound variable fails the test.
: TYPED-BOOLEANS ( -- )
   s" SELECT ?s ?b WHERE { ?s t:79 ?b FILTER(?b = true) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?b WHERE { ?s t:79 ?b FILTER(?b) }"
   false EBV-CALL TYPED
   s" SELECT ?s ?b WHERE { ?s t:79 ?b FILTER(?b IN (true)) }"
   false IN-CALL TYPED
   s" SELECT ?s ?b WHERE { ?s t:79 ?b FILTER(?b NOT IN (true)) }"
   false IN-CALL TYPED
   s" SELECT ?s ?b WHERE { ?s t:79 ?b FILTER(?b != true) }"
   false EQUAL-CALL TYPED
   s" SELECT ?s ?b WHERE { ?s t:79 ?b FILTER(?b < true) }"
   false RELATION-CALL TYPED
   s" SELECT ?s ?b WHERE { ?s t:97 ?n OPTIONAL { ?s t:79 ?b } FILTER(!?b) }"
   false EBV-CALL TYPED
   \ A literal written 1 stays generic.
   s" SELECT ?s ?b WHERE { ?s t:79 ?b FILTER(?b = '1'^^<http://www.w3.org/2001/XMLSchema#boolean>) }"
   true EQUAL-CALL TYPED ;

\ A `cols` entry on held, with its `only` on pid when only.
: +HELD-COL ( str str str bool ^VEC:vector<u8> -- )
   {: col:str shape:str set:str only:bool out:^ :}
   s" {'col':'" out VEC:APPEND col out VEC:APPEND
   s" ','shape':'" out VEC:APPEND shape out VEC:APPEND
   s" ','indexed':true" out VEC:APPEND
   only if
      s" ,'only':{'col':'pid','set':'" out VEC:APPEND
      set out VEC:APPEND s" '}" out VEC:APPEND
   then s" }" out VEC:APPEND ;

: +HELD-VALUE ( bool ^VEC:vector<u8> -- )
   {: only:bool out:^ :}
   s" {'cols':[" out VEC:APPEND
   s" o_num" s" number" s" numbers" only out +HELD-COL
   s" ," out VEC:APPEND
   s" o_text" s" string" s" texts" only out +HELD-COL
   s" ]}" out VEC:APPEND ;

: HELD-FROM ( -- str ) s" {'from':'sparql_test.held','graph':null," ;

\ held's subject, its `only` on pid listing urn:test:84 alone; alt is
\ NULL in every row.
: +HELD-SUBJECT ( ^VEC:vector<u8> -- )
   {: out:^ :}
   s" 's':{'cols':[" out VEC:APPEND
   s" s" s" thing" s" subjects" true out +HELD-COL
   s" ," out VEC:APPEND
   s" alt" s" thing" s" " false out +HELD-COL
   s" ]},'p':" out VEC:APPEND ;

: HELD-P ( -- str )
   s" {'col':'p','shape':'id','indexed':true,'key':{'col':'pid','set':'predicates'}}" ;

\ A source on held whose subject is the statement and predicate
\ rdf:name, up to its object.
: +HELD-OF ( str ^VEC:vector<u8> -- )
   {: name:str out:^ :}
   HELD-FROM out VEC:APPEND
   s" 's':{'col':'id','shape':'id','indexed':true,'unique':true},'p':{'term':{'type':'uri','value':'http://www.w3.org/1999/02/22-rdf-syntax-ns#"
   out VEC:APPEND name out VEC:APPEND s" '}},'o':" out VEC:APPEND ;

\ sparql_test.held's direct, predicate and object sources, the value's
\ entries with their `only` when only, the direct subject +HELD-SUBJECT's
\ when subj, else column s alone.
: HELD-SOURCES ( bool bool ^ARENA:arena -- ^VEC:vector<u8> )
   {: only:bool subj:bool a:^ :}
   a TEXT-VEC {: out:^ :}
   s" [" out VEC:APPEND HELD-FROM out VEC:APPEND
   subj if out +HELD-SUBJECT
   else s" 's':{'col':'s','shape':'thing','indexed':true},'p':" out VEC:APPEND then
   HELD-P out VEC:APPEND s" ,'o':" out VEC:APPEND
   only out +HELD-VALUE s" }," out VEC:APPEND
   s" predicate" out +HELD-OF HELD-P out VEC:APPEND s" }," out VEC:APPEND
   s" object" out +HELD-OF only out +HELD-VALUE s" }]" out VEC:APPEND
   out $ a UNQUOTE ;

\ The store's description with its first source, the nodes' labels,
\ sources $1 and held's key sets, and the keys text listing their members.
: HELD-SQL ( -- str str )
   s" select jsonb_set(jsonb_set(jsonb_set(jsonb_set(s,'{sources}',jsonb_path_query_array(s,'$.sources[0]')||$1::jsonb),'{keys,numbers}',to_jsonb('bigint[]'::text)),'{keys,texts}',to_jsonb('bigint[]'::text)),'{keys,subjects}',to_jsonb('bigint[]'::text))::text from sparql_test.store(1048576) s"
   s" select jsonb_set(jsonb_set(jsonb_set(jsonb_set(k,'{predicates}',(k->'predicates')||jsonb_build_object('urn:test:81','{810}','urn:test:82','{820}','urn:test:83','{830,831}','urn:test:84','{840}')),'{numbers}',jsonb_build_object('urn:test:81','{810}','urn:test:83','{830}')),'{texts}',jsonb_build_object('urn:test:82','{820}','urn:test:83','{831}')),'{subjects}',jsonb_build_object('urn:test:84','{840}'))::text from sparql_test.keys() k" ;

: HELD-STORE ( bool bool ^ARENA:arena -- ^texts )
   {: only:bool subj:bool a:^ :}
   a TEXT-VEC {: out:^ :}  a TEXT-VEC {: keys:^ :}
   HELD-SQL {: dsql:str ksql:str :}
   dsql only subj a HELD-SOURCES $ out RUN-TEXT TTRUE
   CONN @ PG:PARAMS ksql keys RUN TTRUE
   out keys a STORE-TEXTS ;

: ONLY-IN ( str bool str bool ^ARENA:arena -- )
   {: q:str generic:bool call:str subj:bool a:^ :}
   q generic call true subj a HELD-STORE false subj a HELD-STORE
   a ALIKE-ON drop ;

\ The query answers alike on held with and without the value's `only`;
\ each call of the list is in the statement without it, and in the one
\ with it all when generic, else none. The direct subject is column s alone.
: ONLY ( str bool str -- ) false [: ONLY-IN ;] ARENA:WITH ;

\ ONLY with the direct subject +HELD-SUBJECT's.
: SUBJECT-ONLY ( str bool str -- ) true [: ONLY-IN ;] ARENA:WITH ;

: ONLY-SAME-IN ( str ^ARENA:arena -- )
   {: q:str a:^ :}
   q true false a HELD-STORE a ANSWER-ON {: osql:^ odoc:^ :}
   q false false a HELD-STORE a ANSWER-ON {: psql:^ pdoc:^ :}
   osql $ psql $ T$=
   odoc $ pdoc $ a false SAME? TTRUE ;

\ The query's statement on held is the same with and without the value's
\ `only`, the direct subject column s alone.
: ONLY-SAME ( str -- ) [: ONLY-SAME-IN ;] ARENA:WITH ;

: ONLY-ALONE-IN ( str str str str ^ARENA:arena -- )
   {: q:str keep:str gone:str w:str a:^ :}
   q true false a HELD-STORE a ANSWER-ON {: osql:^ odoc:^ :}
   q false false a HELD-STORE a ANSWER-ON {: psql:^ pdoc:^ :}
   odoc $ w a UNQUOTE $ a false SAME? TTRUE
   psql pdoc keep gone w a ALONE-OF ;

\ ALONE on held without the value's `only`; with it, the query answers
\ the same document.
: ONLY-ALONE ( str str str str -- ) [: ONLY-ALONE-IN ;] ARENA:WITH ;

: TYPED-ALONE-IN ( str str str str ^ARENA:arena -- )
   {: q:str keep:str gone:str w:str a:^ :}
   q a TYPED-STORE a ANSWER-ON keep gone w a ALONE-OF ;

\ ALONE on the description of typed alone.
: TYPED-ALONE ( str str str str -- ) [: TYPED-ALONE-IN ;] ARENA:WITH ;

: KIND-TYPED-ALONE-IN ( str str str str ^ARENA:arena -- )
   {: q:str keep:str gone:str w:str a:^ :}
   q a KIND-TYPED-STORE a ANSWER-ON keep gone w a ALONE-OF ;

\ ALONE on the description of node's rdf:type and typed.
: KIND-TYPED-ALONE ( str str str str -- )
   [: KIND-TYPED-ALONE-IN ;] ARENA:WITH ;

: FACT-TYPED-ALONE-IN ( str str str str ^ARENA:arena -- )
   {: q:str keep:str gone:str w:str a:^ :}
   q a FACT-TYPED-STORE a ANSWER-ON keep gone w a ALONE-OF ;

\ ALONE on the description of fact and typed.
: FACT-TYPED-ALONE ( str str str str -- )
   [: FACT-TYPED-ALONE-IN ;] ARENA:WITH ;

: FACT-TYPED-TIMES-IN ( str str n str ^ARENA:arena -- )
   {: a:^ :} a FACT-TYPED-STORE a TIMES-ON ;

\ On the description of fact and typed, the query answers the expected
\ document and its statement names t n times.
: FACT-TYPED-TIMES ( str str n str -- ) [: FACT-TYPED-TIMES-IN ;] ARENA:WITH ;

\ HELD-STORE without `only` or +HELD-SUBJECT, its text entries paired on pid.
: PAIR-HELD-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   a TEXT-VEC {: out:^ :}  a TEXT-VEC {: keys:^ :}  a TEXT-VEC {: dsql:^ :}
   HELD-SQL {: held:str ksql:str :}
   s\" select jsonb_set(jsonb_set(d::jsonb,'{sources,1,o,cols,1,pair}',p),'{sources,3,o,cols,1,pair}',p)::text from (" dsql VEC:APPEND
   held dsql VEC:APPEND
   s\" ) x(d), (select '{\"col\":\"pid\",\"call\":\"sparql_test.pair_text\"}'::jsonb) y(p)" dsql VEC:APPEND
   dsql $ false false a HELD-SOURCES $ out RUN-TEXT TTRUE
   CONN @ PG:PARAMS ksql keys RUN TTRUE
   out keys a STORE-TEXTS ;

: ROW-PAIR-IN ( str ^ARENA:arena -- )
   {: q:str a:^ :}
   q a PAIR-HELD-STORE a ANSWER-ON {: psql:^ pdoc:^ :}
   q false false a HELD-STORE a ANSWER-ON {: usql:^ udoc:^ :}
   psql $ s" sparql_test.pair_text(" STR:COUNT-SUB 2 T=
   psql $ s" .pid = " STR:COUNT-SUB 0 T=
   psql $ s" .o_text = " STR:COUNT-SUB 0 T=
   udoc $ s" urn:test:804" STR:COUNT-SUB 1 T=
   pdoc $ udoc $ a false SAME? TTRUE ;

\ On held with a `pair` on its text, a reified constant's rdf:predicate and
\ rdf:object, in either order, are one pair match and answer as without it.
: ROW-PAIRS ( -- )
   s" PREFIX rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> SELECT ?f WHERE { ?f rdf:predicate t:82 ; rdf:object 'a' }"
   [: ROW-PAIR-IN ;] ARENA:WITH
   s" PREFIX rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> SELECT ?f WHERE { ?f rdf:object 'a' ; rdf:predicate t:82 }"
   [: ROW-PAIR-IN ;] ARENA:WITH ;

\ The query on held with a `pair` on its text makes the calls of its pair
\ function, no key match or test of o_text, and answers as without it, an
\ answer that holds want.
: LIST-PAIR-IN ( str n str ^ARENA:arena -- )
   {: q:str calls:n want:str a:^ :}
   q a PAIR-HELD-STORE a ANSWER-ON {: psql:^ pdoc:^ :}
   q false false a HELD-STORE a ANSWER-ON {: usql:^ udoc:^ :}
   psql $ s" sparql_test.pair_text(" STR:COUNT-SUB calls T=
   psql $ s" .pid = " STR:COUNT-SUB 0 T=
   psql $ s" .o_text = " STR:COUNT-SUB 0 T=
   psql $ s" .o_text IN " STR:COUNT-SUB 0 T=
   udoc $ want STR:COUNT-SUB 1 T=
   pdoc $ udoc $ a false SAME? TTRUE ;

\ The query on held with a `pair` on its text keeps its `=` of o_text and
\ answers urn:test:41 as without it.
: KEPT-PAIR-IN ( str ^ARENA:arena -- )
   {: q:str a:^ :}
   q a PAIR-HELD-STORE a ANSWER-ON {: psql:^ pdoc:^ :}
   q false false a HELD-STORE a ANSWER-ON {: usql:^ udoc:^ :}
   psql $ s" .o_text = " STR:COUNT-SUB 1 T=
   udoc $ s" urn:test:41" STR:COUNT-SUB 1 T=
   pdoc $ udoc $ a false SAME? TTRUE ;

\ On held with a `pair` on its text, a variable object a FILTER holds to `=`
\ or IN constants, read directly or as a fact's rdf:object, is one pair
\ match in list form and answers as without it; a second FILTER stays.
: LIST-PAIRS ( -- )
   s" SELECT ?s WHERE { ?s t:82 ?v FILTER(?v IN ('a', 'c')) }" 3
   s" urn:test:41" [: LIST-PAIR-IN ;] ARENA:WITH
   s" SELECT ?s WHERE { ?s t:82 ?v FILTER(?v = 'a') }" 2
   s" urn:test:41" [: LIST-PAIR-IN ;] ARENA:WITH
   s" PREFIX rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> SELECT ?f WHERE { ?f rdf:predicate t:82 ; rdf:object ?v FILTER(?v IN ('a', 'c')) }"
   3 s" urn:test:804" [: LIST-PAIR-IN ;] ARENA:WITH
   s" PREFIX rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> SELECT ?f WHERE { ?f rdf:object ?v ; rdf:predicate t:82 FILTER(?v = 'a') }"
   2 s" urn:test:804" [: LIST-PAIR-IN ;] ARENA:WITH
   s" SELECT ?s WHERE { ?s t:82 ?v FILTER(?v IN ('a', 'b')) FILTER(?v = 'a') }"
   [: KEPT-PAIR-IN ;] ARENA:WITH ;

\ A value's `only` binds it to the one listing set's column, else to all;
\ without `only`, a native binding meets the value by its root's column.
: ONLY-COLUMNS ( -- )
   s" SELECT ?s (SUM(?w) AS ?t) (MIN(?w) AS ?lo) WHERE { ?s t:81 ?w } GROUP BY ?s"
   false s" sparql.sum( sparql.min(" ONLY
   s" SELECT ?s (MIN(?w) AS ?lo) (MAX(?w) AS ?hi) WHERE { ?s t:82 ?w } GROUP BY ?s"
   false s" sparql.min( sparql.max(" ONLY
   s" PREFIX rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> SELECT (SUM(?w) AS ?t) WHERE { ?f rdf:predicate t:81 ; rdf:object ?w }"
   false s" sparql.sum(" ONLY
   s" SELECT ?s ?w WHERE { ?s rdfs:label ?l OPTIONAL { ?s t:81 ?w } }"
   false s" o_text" ONLY
   s" SELECT (MIN(?w) AS ?lo) WHERE { ?s t:83 ?w }" true s" sparql.min(" ONLY
   s" SELECT (MIN(?w) AS ?lo) WHERE { ?s t:84 ?w }" true s" sparql.min(" ONLY
   s" SELECT ?s ?w WHERE { ?s t:84 ?w }" true s" o_text" SUBJECT-ONLY
   s" SELECT ?s ?x WHERE { ?s t:82 ?w OPTIONAL { { SELECT ?x ?w WHERE { ?x rdfs:label ?w } } } }"
   s" ON t3.v1 = t4.o_text WHERE" s" sparql_test.string(COALESCE("
   s" {'head':{'vars':['s','x']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'x':{'type':'uri','value':'urn:test:40'}},{'s':{'type':'uri','value':'urn:test:41'},'x':{'type':'uri','value':'urn:test:42'}}]}}"
   ONLY-ALONE
   s" SELECT ?s ?p ?w WHERE { ?s ?p ?w }" ONLY-SAME
   s" SELECT ?s ?p ?w WHERE { ?s t:81 3 . ?s ?p ?w }" ONLY-SAME ;

\ An earlier joined triple's pins and shapes narrow a nested group, one
\ level down, the earlier triple keeping its choices.
: NESTED-ONLY ( -- )
   \ The OPTIONAL binds ?w to t:81's numeric column alone.
   s" PREFIX rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> SELECT ?f ?w WHERE { ?f rdf:predicate t:81 OPTIONAL { ?f rdf:object ?w } }"
   false s" o_text" ONLY
   \ It narrows a MINUS's group and a UNION's branch too.
   s" PREFIX rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> SELECT ?f WHERE { ?f rdf:predicate t:81 MINUS { ?f rdf:object ?w FILTER(?w > 3) } }"
   false s" o_text" ONLY
   s" PREFIX rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> SELECT ?f ?w WHERE { ?f rdf:predicate t:81 { ?f rdf:object ?w } UNION { ?f rdf:predicate ?w } }"
   false s" o_text" ONLY
   \ The earlier triple keeps the choices the nested group would kill.
   s" PREFIX rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> SELECT ?f ?w WHERE { ?f rdf:object ?w OPTIONAL { ?f rdf:predicate t:81 } }"
   true s" o_text" ONLY
   \ The outer group's items do not narrow a group nested in the nested
   \ group.
   s" PREFIX rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> SELECT ?f ?w WHERE { ?f rdf:predicate t:81 OPTIONAL { ?f rdf:predicate ?p OPTIONAL { ?f rdf:object ?w } } }"
   true s" o_text" ONLY
   \ A text ?l kills the class choice of the OPTIONAL's triple.
   s" SELECT ?l ?t WHERE { t:1 rdfs:label ?l OPTIONAL { ?t a ?l } }"
   s" kind" 0
   s" {'head':{'vars':['l','t']},'results':{'bindings':[{'l':{'type':'literal','value':'Lathe'}}]}}"
   ON-NODES
   \ And that of a UNION branch's triple.
   s" SELECT ?l ?t WHERE { t:1 rdfs:label ?l { ?t a ?l } UNION { ?t rdfs:label ?l } }"
   s" kind" 0
   s" {'head':{'vars':['l','t']},'results':{'bindings':[{'l':{'type':'literal','value':'Lathe'},'t':{'type':'uri','value':'urn:test:1'}}]}}"
   ON-NODES
   \ A later triple does not narrow a nested group: its ?w, never text,
   \ would leave 41 unextended to join it.
   s" SELECT ?s ?w WHERE { ?s a t:12 OPTIONAL { ?s t:80 ?w } t:1 a ?w }"
   s" {'head':{'vars':['s','w']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:43'},'w':{'type':'uri','value':'urn:test:10'}}]}}"
   EXPECT ;

\ The query answers the expected document on the store; its statement.
: EXPECT-ON ( str str ^texts ^ARENA:arena -- ^VEC:vector<u8> )
   {: q:str w:str store:^ a:^ :}
   q store a ANSWER-ON {: sql:^ doc:^ :}
   doc $ w a UNQUOTE $ a false SAME? TTRUE sql ;

: UNKEPT-CONSTANTS-IN ( ^ARENA:arena -- )
   {: a:^ :}
   s" SELECT ?s WHERE { ?s t:79 '1'^^<http://www.w3.org/2001/XMLSchema#boolean> }"
   s" {'head':{'vars':['s']},'results':{'bindings':[]}}"
   TYPED-SQL a EDGE-STORE a EXPECT-ON drop ;

\ A constant a native column's shape does not keep, a boolean written `1` or
\ an integer written `012`, matches no row holding its value.
: UNKEPT-CONSTANTS ( -- )
   [: UNKEPT-CONSTANTS-IN ;] ARENA:WITH
   s" SELECT ?s WHERE { ?s t:30 '012'^^<http://www.w3.org/2001/XMLSchema#integer> }"
   s" {'head':{'vars':['s']},'results':{'bindings':[]}}" EXPECT ;

\ Appends a source of from's rows, predicate p, objects of the shape.
: +NAMED-EDGE ( str str str ^VEC:vector<u8> -- )
   {: from:str p:str shape:str out:^ :}
   s" {'from':'" out VEC:APPEND from out VEC:APPEND
   s" ','graph':null,'s':{'col':'s','shape':'id','indexed':true}," out VEC:APPEND
   s" 'p':{'term':{'type':'uri','value':'" out VEC:APPEND p out VEC:APPEND
   s" '}},'o':{'col':'x','shape':'" out VEC:APPEND
   shape out VEC:APPEND s" ','indexed':true}}" out VEC:APPEND ;

\ <urn:n>, <urn:w> and <urn:c> of urn:test:1 "x", 1 and 2, of urn:test:2
\ "y", 3 and 3, and of urn:test:3 "z" alone.
: EARLY-SOURCES ( ^ARENA:arena -- ^VEC:vector<u8> )
   {: a:^ :}
   a TEXT-VEC {: out:^ :}
   s" [" out VEC:APPEND
   s" (SELECT * FROM (VALUES (1::bigint,$$x$$),(2,$$y$$),(3,$$z$$)) t(s,x))"
   s" urn:n" s" string" out +NAMED-EDGE s" ," out VEC:APPEND
   s" (SELECT * FROM (VALUES (1::bigint,1::numeric),(2,3)) t(s,x))"
   s" urn:w" s" number" out +NAMED-EDGE s" ," out VEC:APPEND
   s" (SELECT * FROM (VALUES (1::bigint,2::numeric),(2,3)) t(s,x))"
   s" urn:c" s" number" out +NAMED-EDGE s" ]" out VEC:APPEND
   out $ a UNQUOTE ;

: EARLY-EXISTS-IN ( ^ARENA:arena -- )
   {: a:^ :}
   TYPED-SQL a EARLY-SOURCES a SOURCES-STORE {: store:^ :}
   s" SELECT ?s ?u WHERE { ?s <urn:c> ?t2 OPTIONAL { ?s <urn:n> ?o FILTER EXISTS { ?s <urn:w> ?t2 } BIND(UCASE(?o) AS ?u) } }"
   s" {'head':{'vars':['s','u']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:2'},'u':{'type':'literal','value':'Y'}}]}}"
   store a EXPECT-ON drop
   s" SELECT ?s ?u WHERE { ?s <urn:n> ?o FILTER EXISTS { ?s <urn:w> ?t } BIND(UCASE(?o) AS ?u) ?s <urn:c> ?t }"
   s" {'head':{'vars':['s','u']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:2'},'u':{'type':'literal','value':'Y'}}]}}"
   store a EXPECT-ON drop
   s" SELECT ?s WHERE { ?s <urn:c> ?t FILTER EXISTS { ?x <urn:n> ?o FILTER EXISTS { ?x <urn:w> ?t } BIND(UCASE(?o) AS ?u) FILTER(?u != '') } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:2'}}]}}"
   store a EXPECT-ON drop
   s" SELECT ?s ?u WHERE { ?s <urn:n> ?o FILTER EXISTS { ?s <urn:w> ?t } BIND(UCASE(?o) AS ?u) { SELECT ?s ?t WHERE { ?s <urn:c> ?t } } }"
   s" {'head':{'vars':['s','u']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:2'},'u':{'type':'literal','value':'Y'}}]}}"
   store a EXPECT-ON drop
   s" SELECT ?s ?u WHERE { ?s <urn:n> ?o FILTER EXISTS { ?s <urn:w> ?t } BIND(UCASE(?o) AS ?u) VALUES ?t { 3 } }"
   s" {'head':{'vars':['s','u']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:2'},'u':{'type':'literal','value':'Y'}}]}}"
   store a EXPECT-ON drop
   s" SELECT ?s ?u WHERE { ?s <urn:n> ?o FILTER EXISTS { ?s <urn:w> ?t } BIND(UCASE(?o) AS ?u) OPTIONAL { ?s <urn:c> ?t } }"
   s" {'head':{'vars':['s','u']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:2'},'u':{'type':'literal','value':'Y'}}]}}"
   store a EXPECT-ON drop ;

\ A FILTER EXISTS keeps the rows it keeps at the end, whether it holds
\ before a built BIND or after: a variable bound later, or around an
\ OPTIONAL, keeps it late; one bound nowhere it sees, or substituted, not.
: EARLY-EXISTS ( -- ) [: EARLY-EXISTS-IN ;] ARENA:WITH ;

\ The three texts one after another.
: THREE$ ( str str str ^ARENA:arena -- str )
   {: x:str y:str z:str a:^ :}
   a TEXT-VEC {: out:^ :}
   x out VEC:APPEND y out VEC:APPEND z out VEC:APPEND out $ ;

\ Whether the statement tests a split spread as an OR of its columns' arms,
\ with no CASE.
: ORED? ( ^VEC:vector<u8> -- bool )
   {: sql:^ :}
   sql $ s" (CASE WHEN" STR:COUNT-SUB 0= sql $ s" ) OR (" STR:CONTAINS? and ;

\ Test t of ?o, t:84's object on held, over o_num and o_text, answers w in
\ a FILTER, v in an OPTIONAL's and u after the OPTIONAL, ?o maybe unbound;
\ split, w's and u's FILTERs are ORED?.
: SPREAD-TEST ( str bool str str str ^texts ^ARENA:arena -- )
   {: t:str split:bool w:str v:str u:str store:^ a:^ :}
   s" SELECT ?s ?o WHERE { ?s t:84 ?o FILTER(" t s" ) }" a THREE$
   w store a EXPECT-ON {: sql:^ :}
   split if sql ORED? TTRUE then
   s" SELECT ?s ?o WHERE { VALUES ?s { t:40 t:42 t:43 } OPTIONAL { ?s t:84 ?o FILTER("
   t s" ) } }" a THREE$ v store a EXPECT-ON drop
   s" SELECT ?s ?o WHERE { VALUES ?s { t:40 t:42 t:43 } OPTIONAL { ?s t:84 ?o } FILTER("
   t s" ) }" a THREE$ u store a EXPECT-ON {: after:^ :}
   split if after ORED? TTRUE then ;

: SPREAD-USES-IN ( ^ARENA:arena -- )
   {: a:^ :} false false a HELD-STORE {: store:^ :}
   s" isIRI(?o)" true
   s" {'head':{'vars':['s','o']},'results':{'bindings':[]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s': {'type': 'uri', 'value': 'urn:test:40'}},{'s': {'type': 'uri', 'value': 'urn:test:42'}},{'s': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[]}}"
   store a SPREAD-TEST
   s" isURI(?o)" true
   s" {'head':{'vars':['s','o']},'results':{'bindings':[]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s': {'type': 'uri', 'value': 'urn:test:40'}},{'s': {'type': 'uri', 'value': 'urn:test:42'}},{'s': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[]}}"
   store a SPREAD-TEST
   s" isBlank(?o)" true
   s" {'head':{'vars':['s','o']},'results':{'bindings':[]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s': {'type': 'uri', 'value': 'urn:test:40'}},{'s': {'type': 'uri', 'value': 'urn:test:42'}},{'s': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[]}}"
   store a SPREAD-TEST
   s" isLiteral(?o)" true
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s': {'type': 'uri', 'value': 'urn:test:40'}},{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   store a SPREAD-TEST
   s" isNumeric(?o)" true
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s': {'type': 'uri', 'value': 'urn:test:40'}},{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}},{'s': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}}]}}"
   store a SPREAD-TEST
   s" DATATYPE(?o) = <http://www.w3.org/2001/XMLSchema#string>" true
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s': {'type': 'uri', 'value': 'urn:test:40'}},{'s': {'type': 'uri', 'value': 'urn:test:42'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   store a SPREAD-TEST
   s" LANG(?o) = ''" true
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s': {'type': 'uri', 'value': 'urn:test:40'}},{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   store a SPREAD-TEST
   s" STR(?o) = 'd'" false
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s': {'type': 'uri', 'value': 'urn:test:40'}},{'s': {'type': 'uri', 'value': 'urn:test:42'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   store a SPREAD-TEST
   s" sameTerm(?o, 'd')" false
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s': {'type': 'uri', 'value': 'urn:test:40'}},{'s': {'type': 'uri', 'value': 'urn:test:42'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   store a SPREAD-TEST
   s" CONTAINS(?o, 'd')" true
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s': {'type': 'uri', 'value': 'urn:test:40'}},{'s': {'type': 'uri', 'value': 'urn:test:42'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   store a SPREAD-TEST
   s" STRSTARTS(?o, 'd')" true
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s': {'type': 'uri', 'value': 'urn:test:40'}},{'s': {'type': 'uri', 'value': 'urn:test:42'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   store a SPREAD-TEST
   s" STRENDS(?o, 'd')" true
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s': {'type': 'uri', 'value': 'urn:test:40'}},{'s': {'type': 'uri', 'value': 'urn:test:42'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   store a SPREAD-TEST
   s" LCASE(?o) = 'd'" false
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s': {'type': 'uri', 'value': 'urn:test:40'}},{'s': {'type': 'uri', 'value': 'urn:test:42'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   store a SPREAD-TEST
   s" UCASE(?o) = 'D'" false
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s': {'type': 'uri', 'value': 'urn:test:40'}},{'s': {'type': 'uri', 'value': 'urn:test:42'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   store a SPREAD-TEST
   s" CONCAT(?o, 'b') = 'db'" false
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s': {'type': 'uri', 'value': 'urn:test:40'}},{'s': {'type': 'uri', 'value': 'urn:test:42'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   store a SPREAD-TEST
   s" ?o = 'd'" false
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s': {'type': 'uri', 'value': 'urn:test:40'}},{'s': {'type': 'uri', 'value': 'urn:test:42'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   store a SPREAD-TEST
   s" ?o != 'd'" true
   s" {'head':{'vars':['s','o']},'results':{'bindings':[]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s': {'type': 'uri', 'value': 'urn:test:40'}},{'s': {'type': 'uri', 'value': 'urn:test:42'}},{'s': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[]}}"
   store a SPREAD-TEST
   s" ?o < 3" true
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s': {'type': 'uri', 'value': 'urn:test:40'}},{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}},{'s': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}}]}}"
   store a SPREAD-TEST
   s" ?o <= 2" true
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s': {'type': 'uri', 'value': 'urn:test:40'}},{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}},{'s': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}}]}}"
   store a SPREAD-TEST
   s" ?o > 1" true
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s': {'type': 'uri', 'value': 'urn:test:40'}},{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}},{'s': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}}]}}"
   store a SPREAD-TEST
   s" ?o >= 2" true
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s': {'type': 'uri', 'value': 'urn:test:40'}},{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}},{'s': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}}]}}"
   store a SPREAD-TEST
   s" ?o IN ('d', 2)" false
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s': {'type': 'uri', 'value': 'urn:test:40'}},{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   store a SPREAD-TEST
   s" ?o NOT IN ('d')" true
   s" {'head':{'vars':['s','o']},'results':{'bindings':[]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s': {'type': 'uri', 'value': 'urn:test:40'}},{'s': {'type': 'uri', 'value': 'urn:test:42'}},{'s': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[]}}"
   store a SPREAD-TEST
   s" SELECT * WHERE { ?s t:84 ?o BIND(isIRI(?o) AS ?b0) BIND(isURI(?o) AS ?b1) BIND(isBlank(?o) AS ?b2) BIND(isLiteral(?o) AS ?b3) BIND(isNumeric(?o) AS ?b4) BIND(DATATYPE(?o) = <http://www.w3.org/2001/XMLSchema#string> AS ?b5) BIND(LANG(?o) = '' AS ?b6) BIND(STR(?o) = 'd' AS ?b7) BIND(sameTerm(?o, 'd') AS ?b8) BIND(CONTAINS(?o, 'd') AS ?b9) }"
   s" {'head':{'vars':['s','o','b0','b1','b2','b3','b4','b5','b6','b7','b8','b9']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}, 'b0': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b1': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b2': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b3': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b4': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b5': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b6': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b7': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b8': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}, 'b0': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b1': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b2': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b3': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b4': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b5': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b6': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b7': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b8': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b9': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}}]}}"
   store a EXPECT-ON drop
   s" SELECT * WHERE { VALUES ?s { t:40 t:42 t:43 } OPTIONAL { ?s t:84 ?o } BIND(isIRI(?o) AS ?b0) BIND(isURI(?o) AS ?b1) BIND(isBlank(?o) AS ?b2) BIND(isLiteral(?o) AS ?b3) BIND(isNumeric(?o) AS ?b4) BIND(DATATYPE(?o) = <http://www.w3.org/2001/XMLSchema#string> AS ?b5) BIND(LANG(?o) = '' AS ?b6) BIND(STR(?o) = 'd' AS ?b7) BIND(sameTerm(?o, 'd') AS ?b8) BIND(CONTAINS(?o, 'd') AS ?b9) }"
   s" {'head':{'vars':['s','o','b0','b1','b2','b3','b4','b5','b6','b7','b8','b9']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}, 'b0': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b1': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b2': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b3': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b4': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b5': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b6': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b7': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b8': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}, 'b0': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b1': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b2': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b3': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b4': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b5': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b6': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b7': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b8': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b9': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}},{'s': {'type': 'uri', 'value': 'urn:test:40'}}]}}"
   store a EXPECT-ON drop
   s" SELECT * WHERE { ?s t:84 ?o BIND(STRSTARTS(?o, 'd') AS ?b10) BIND(STRENDS(?o, 'd') AS ?b11) BIND(LCASE(?o) = 'd' AS ?b12) BIND(UCASE(?o) = 'D' AS ?b13) BIND(CONCAT(?o, 'b') = 'db' AS ?b14) BIND(?o = 'd' AS ?b15) BIND(?o != 'd' AS ?b16) BIND(?o < 3 AS ?b17) BIND(?o <= 2 AS ?b18) BIND(?o > 1 AS ?b19) }"
   s" {'head':{'vars':['s','o','b10','b11','b12','b13','b14','b15','b16','b17','b18','b19']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}, 'b17': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b18': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b19': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}, 'b10': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b11': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b12': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b13': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b14': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b15': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b16': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}}]}}"
   store a EXPECT-ON drop
   s" SELECT * WHERE { VALUES ?s { t:40 t:42 t:43 } OPTIONAL { ?s t:84 ?o } BIND(STRSTARTS(?o, 'd') AS ?b10) BIND(STRENDS(?o, 'd') AS ?b11) BIND(LCASE(?o) = 'd' AS ?b12) BIND(UCASE(?o) = 'D' AS ?b13) BIND(CONCAT(?o, 'b') = 'db' AS ?b14) BIND(?o = 'd' AS ?b15) BIND(?o != 'd' AS ?b16) BIND(?o < 3 AS ?b17) BIND(?o <= 2 AS ?b18) BIND(?o > 1 AS ?b19) }"
   s" {'head':{'vars':['s','o','b10','b11','b12','b13','b14','b15','b16','b17','b18','b19']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}, 'b17': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b18': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b19': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}, 'b10': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b11': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b12': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b13': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b14': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b15': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b16': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}},{'s': {'type': 'uri', 'value': 'urn:test:40'}}]}}"
   store a EXPECT-ON drop
   s" SELECT * WHERE { ?s t:84 ?o BIND(?o >= 2 AS ?b20) BIND(?o IN ('d', 2) AS ?b21) BIND(?o NOT IN ('d') AS ?b22) BIND(DATATYPE(?o) AS ?b23) BIND(LANG(?o) AS ?b24) BIND(STR(?o) AS ?b25) BIND(LCASE(?o) AS ?b26) BIND(UCASE(?o) AS ?b27) BIND(CONCAT(?o, 'b') AS ?b28) }"
   s" {'head':{'vars':['s','o','b20','b21','b22','b23','b24','b25','b26','b27','b28']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}, 'b20': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b21': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b23': {'type': 'uri', 'value': 'http://www.w3.org/2001/XMLSchema#integer'}, 'b24': {'type': 'literal', 'value': ''}, 'b25': {'type': 'literal', 'value': '2'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}, 'b21': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b22': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b23': {'type': 'uri', 'value': 'http://www.w3.org/2001/XMLSchema#string'}, 'b24': {'type': 'literal', 'value': ''}, 'b25': {'type': 'literal', 'value': 'd'}, 'b26': {'type': 'literal', 'value': 'd'}, 'b27': {'type': 'literal', 'value': 'D'}, 'b28': {'type': 'literal', 'value': 'db'}}]}}"
   store a EXPECT-ON drop
   s" SELECT * WHERE { VALUES ?s { t:40 t:42 t:43 } OPTIONAL { ?s t:84 ?o } BIND(?o >= 2 AS ?b20) BIND(?o IN ('d', 2) AS ?b21) BIND(?o NOT IN ('d') AS ?b22) BIND(DATATYPE(?o) AS ?b23) BIND(LANG(?o) AS ?b24) BIND(STR(?o) AS ?b25) BIND(LCASE(?o) AS ?b26) BIND(UCASE(?o) AS ?b27) BIND(CONCAT(?o, 'b') AS ?b28) }"
   s" {'head':{'vars':['s','o','b20','b21','b22','b23','b24','b25','b26','b27','b28']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}, 'b20': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b21': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b23': {'type': 'uri', 'value': 'http://www.w3.org/2001/XMLSchema#integer'}, 'b24': {'type': 'literal', 'value': ''}, 'b25': {'type': 'literal', 'value': '2'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}, 'b21': {'type': 'literal', 'value': 'true', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b22': {'type': 'literal', 'value': 'false', 'datatype': 'http://www.w3.org/2001/XMLSchema#boolean'}, 'b23': {'type': 'uri', 'value': 'http://www.w3.org/2001/XMLSchema#string'}, 'b24': {'type': 'literal', 'value': ''}, 'b25': {'type': 'literal', 'value': 'd'}, 'b26': {'type': 'literal', 'value': 'd'}, 'b27': {'type': 'literal', 'value': 'D'}, 'b28': {'type': 'literal', 'value': 'db'}},{'s': {'type': 'uri', 'value': 'urn:test:40'}}]}}"
   store a EXPECT-ON drop
   \ A BIND in an OPTIONAL spread over a number and a text part reads both
   \ through its lateral columns: 42's value is a number, 43's a text.
   s" SELECT ?s ?k WHERE { VALUES ?s { t:40 t:42 t:43 } OPTIONAL { ?s t:84 ?o BIND(COALESCE(?o, ?s) AS ?k) } }"
   s" {'head':{'vars':['s','k']},'results':{'bindings':[{'k': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}},{'k': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}},{'s': {'type': 'uri', 'value': 'urn:test:40'}}]}}"
   store a EXPECT-ON $ s" CROSS JOIN LATERAL (SELECT" STR:COUNT-SUB 1 T= ;

\ Each kind test, comparison and term of a variable bound to several
\ columns answers as its generic form does, the variable bound or not.
: SPREAD-USES ( -- ) [: SPREAD-USES-IN ;] ARENA:WITH ;

\ A variable bound to several columns answers through a union, a subquery,
\ DISTINCT, a VALUES join and GROUP BY as it does bound to a term.
: CARRIED-IN ( ^ARENA:arena -- )
   {: a:^ :} false false a HELD-STORE {: store:^ :}
   s" SELECT ?o WHERE { { ?s t:84 ?o } UNION { ?o t:84 ?x } UNION { BIND('z' AS ?o) } }"
   s" {'head':{'vars':['o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}},{'o': {'type': 'literal', 'value': 'd'}},{'o': {'type': 'uri', 'value': 'urn:test:42'}},{'o': {'type': 'uri', 'value': 'urn:test:43'}},{'o': {'type': 'literal', 'value': 'z'}}]}}"
   store a EXPECT-ON drop
   s" SELECT ?s ?o WHERE { { ?s t:83 ?o } UNION { ?s t:84 ?o } FILTER(isLiteral(?o)) }"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '7', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:40'}},{'o': {'type': 'literal', 'value': 'c'}, 's': {'type': 'uri', 'value': 'urn:test:41'}},{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   store a EXPECT-ON drop
   s" SELECT ?s ?o WHERE { { SELECT ?s ?o WHERE { ?s t:84 ?o } LIMIT 5 } FILTER(isNumeric(?o)) }"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}}]}}"
   store a EXPECT-ON drop
   s" SELECT DISTINCT ?o WHERE { { ?s t:84 ?o } UNION { ?s t:84 ?o } }"
   s" {'head':{'vars':['o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': 'd'}},{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   store a EXPECT-ON drop
   s" SELECT ?s ?o WHERE { VALUES ?o { 2 'd' 'e' } ?s t:84 ?o }"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}},{'o': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   store a EXPECT-ON drop
   s" SELECT ?o (COUNT(*) AS ?n) WHERE { { ?s t:84 ?o } UNION { ?s t:84 ?o } } GROUP BY ?o"
   s" {'head':{'vars':['o','n']},'results':{'bindings':[{'n': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 'o': {'type': 'literal', 'value': 'd'}},{'n': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 'o': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   store a EXPECT-ON drop
   \ Grouped branch by branch, an aggregate reads the term of the
   \ spread each branch presents.
   s" SELECT ?s (COUNT(?o) AS ?n) WHERE { { ?s t:83 ?o } UNION { ?s t:84 ?o } } GROUP BY ?s"
   s" {'head':{'vars':['s','n']},'results':{'bindings':[{'n': {'type': 'literal', 'value': '1', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:40'}},{'n': {'type': 'literal', 'value': '1', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:41'}},{'n': {'type': 'literal', 'value': '1', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}},{'n': {'type': 'literal', 'value': '1', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   store a EXPECT-ON drop
   s" SELECT ?s (SAMPLE(?o) AS ?x) WHERE { { ?s t:83 ?o } UNION { ?s t:84 ?o } } GROUP BY ?s"
   s" {'head':{'vars':['s','x']},'results':{'bindings':[{'x': {'type': 'literal', 'value': '7', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:40'}},{'x': {'type': 'literal', 'value': 'c'}, 's': {'type': 'uri', 'value': 'urn:test:41'}},{'x': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}},{'x': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   store a EXPECT-ON drop
   s" SELECT ?s (MIN(?o) AS ?x) WHERE { { ?s t:83 ?o } UNION { ?s t:84 ?o } } GROUP BY ?s"
   s" {'head':{'vars':['s','x']},'results':{'bindings':[{'x': {'type': 'literal', 'value': '7', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:40'}},{'x': {'type': 'literal', 'value': 'c'}, 's': {'type': 'uri', 'value': 'urn:test:41'}},{'x': {'type': 'literal', 'value': '2', 'datatype': 'http://www.w3.org/2001/XMLSchema#integer'}, 's': {'type': 'uri', 'value': 'urn:test:42'}},{'x': {'type': 'literal', 'value': 'd'}, 's': {'type': 'uri', 'value': 'urn:test:43'}}]}}"
   store a EXPECT-ON drop ;

: CARRIED ( -- ) [: CARRIED-IN ;] ARENA:WITH ;

\ The node label and rdf:type sources, then two copies of the rdf:type
\ source, their objects the constants t:10 and 'Lathe'.
: MIXED-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(s,'{sources}',jsonb_build_array(s#>'{sources,0}',s#>'{sources,1}',jsonb_set(s#>'{sources,1}','{o}','{\"term\":{\"type\":\"uri\",\"value\":\"urn:test:10\"}}'),jsonb_set(s#>'{sources,1}','{o}','{\"term\":{\"type\":\"literal\",\"value\":\"Lathe\"}}')))::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ urn:p from note's id to the part st of id, which lists t:1 and t:3, and
\ to the constant t:2, and urn:r from mark's o to its s.
: LISTED-PART-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(jsonb_set(s,'{shapes,st}','{\"within\":\"id\",\"values\":[\"urn:test:1\",\"urn:test:3\"]}'),'{sources}','[{\"from\":\"sparql_test.note\",\"graph\":null,\"s\":{\"col\":\"id\",\"shape\":\"id\",\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:p\"}},\"o\":{\"col\":\"id\",\"shape\":\"st\",\"indexed\":true}},{\"from\":\"sparql_test.note\",\"graph\":null,\"s\":{\"col\":\"id\",\"shape\":\"id\",\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:p\"}},\"o\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:test:2\"}}},{\"from\":\"sparql_test.mark\",\"graph\":null,\"s\":{\"col\":\"o\",\"shape\":\"id\",\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:r\"}},\"o\":{\"col\":\"s\",\"shape\":\"id\",\"indexed\":true}}]')::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

: CARRIED-CONSTANTS-IN ( ^ARENA:arena -- )
   {: a:^ :} a MIXED-STORE {: store:^ :}
   s" SELECT DISTINCT ?k WHERE { ?s a ?k }"
   s" {'head':{'vars':['k']},'results':{'bindings':[{'k':{'type':'uri','value':'urn:test:10'}},{'k':{'type':'uri','value':'urn:test:11'}},{'k':{'type':'uri','value':'urn:test:12'}},{'k':{'type':'literal','value':'Lathe'}}]}}"
   store a EXPECT-ON $ s"  AS v1_1" STR:CONTAINS? TTRUE
   s" SELECT ?l (COUNT(*) AS ?n) WHERE { ?s a ?k . ?k rdfs:label ?l } GROUP BY ?l"
   s" {'head':{'vars':['l','n']},'results':{'bindings':[{'l':{'type':'literal','value':'Machine'},'n':{'type':'literal','value':'15','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'l':{'type':'literal','value':'Part'},'n':{'type':'literal','value':'3','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   store a EXPECT-ON drop
   s" SELECT ?x (COUNT(*) AS ?n) WHERE { ?s a ?k . ?x rdfs:label ?k } GROUP BY ?x"
   s" {'head':{'vars':['x','n']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'},'n':{'type':'literal','value':'13','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   store a EXPECT-ON drop
   a LISTED-PART-STORE {: listed:^ :}
   s" SELECT ?z ?o WHERE { { SELECT DISTINCT ?o WHERE { ?s <urn:p> ?o } } ?z <urn:r> ?o }"
   s" {'head':{'vars':['z','o']},'results':{'bindings':[{'z':{'type':'uri','value':'urn:test:7'},'o':{'type':'uri','value':'urn:test:1'}},{'z':{'type':'uri','value':'urn:test:8'},'o':{'type':'uri','value':'urn:test:2'}}]}}"
   listed a EXPECT-ON drop ;

\ A union carries constants beside its native column, and answers DISTINCT
\ and joins as terms would, one its shape's `values` leave out included.
: CARRIED-CONSTANTS ( -- ) [: CARRIED-CONSTANTS-IN ;] ARENA:WITH ;

: HELD-ALIKE-IN ( str str str ^ARENA:arena -- )
   {: q:str g:str call:str a:^ :}
   q g call false false a HELD-STORE false a GENERIC-ON ;

\ GENERIC-ON on held, the value's entries without their `only`: ?o is a
\ spread of a number and a text column, unbound for t:40.
: HELD-ALIKE ( str str str -- ) [: HELD-ALIKE-IN ;] ARENA:WITH ;

\ Each expression decided one native form answers as its generic form
\ does: without the shapes' types, with a computed spread or a volatile
\ IF before a COALESCE's last argument, or with an IF's test unsettled or
\ volatile.
: CHOICE-FORMS ( -- )
   s" SELECT ?s ?k WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(COALESCE(STR(?w), '') AS ?k) }"
   false s" sparql.str(" TYPED
   s" SELECT ?s ?o WHERE { ?s t:84 ?o BIND(STR(?o) AS ?x) FILTER(?x != 'd') }"
   s" SELECT ?s ?o WHERE { ?s t:84 ?o BIND(STR(COALESCE(IF(BOUND(?o), ?o, ?nope), 'z')) AS ?x) FILTER(?x != 'd') }"
   s" sparql.equal(" HELD-ALIKE
   s" SELECT ?s ?c WHERE { ?s t:96 ?x BIND(CONCAT(SUBSTR(STR(?s), 1, 10), 'x') AS ?c) }"
   false s" sparql.str( sparql.substr(" TYPED
   s" SELECT ?s WHERE { ?s t:96 ?x FILTER(CONTAINS(SUBSTR(STR(?s), 5, 6), 'st:1')) }"
   false s" sparql.contains( sparql.substr(" TYPED
   s" SELECT ?s ?c WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(CONCAT(IF(BOUND(?w), STR(?w), STR(?s)), 'x') AS ?c) }"
   false s" sparql.str(" TYPED
   s" SELECT ?s WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } FILTER(CONTAINS(IF(BOUND(?w), STR(?w), STR(?s)), 'st:3')) }"
   false s" sparql.contains( sparql.str(" TYPED
   s" SELECT ?s ?a WHERE { VALUES ?s { t:40 t:42 t:43 } OPTIONAL { ?s t:84 ?o } BIND(IF(BOUND(?o), IF(BOUND(?o), ?o, ?s), ?s) AS ?a) }"
   s" SELECT ?s ?a WHERE { VALUES ?s { t:40 t:42 t:43 } OPTIONAL { ?s t:84 ?o } BIND(IF(BOUND(?o), IF(BOUND(?o), COALESCE(IF(BOUND(?o), ?o, ?nope), 'z'), ?s), ?s) AS ?a) }"
   s" coalesce((CASE" HELD-ALIKE
   s" SELECT ?s ?a WHERE { VALUES ?s { t:40 t:42 t:43 } OPTIONAL { ?s t:84 ?o } BIND(COALESCE(?o, COALESCE(?o, ?s), 'z') AS ?a) }"
   s" SELECT ?s ?a WHERE { VALUES ?s { t:40 t:42 t:43 } OPTIONAL { ?s t:84 ?o } BIND(COALESCE(IF(BOUND(?o), ?o, ?nope), COALESCE(?o, ?s), 'z') AS ?a) }"
   s" coalesce((CASE" HELD-ALIKE
   s" SELECT ?s ?b WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(?w < 'm' AS ?b) }"
   false s" sparql.relation(" TYPED
   \ A constant keeps its exact term in a choice.
   s" SELECT ?s ?k WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(COALESCE(?w, '01'^^<http://www.w3.org/2001/XMLSchema#integer>) AS ?k) }"
   s" SELECT ?s ?k WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(COALESCE(IF(RAND() < 2, ?w, ?w), '01'^^<http://www.w3.org/2001/XMLSchema#integer>) AS ?k) }"
   s" coalesce((CASE" GENERIC-ALIKE
   s" SELECT ?s ?k WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(COALESCE(?w, 'a'@en) AS ?k) }"
   s" SELECT ?s ?k WHERE { ?s t:97 ?x OPTIONAL { ?s t:96 ?w } BIND(COALESCE(IF(RAND() < 2, ?w, ?w), 'a'@en) AS ?k) }"
   s" coalesce((CASE" GENERIC-ALIKE
   s" SELECT ?s ?a WHERE { VALUES ?s { t:40 t:42 t:43 } OPTIONAL { ?s t:84 ?o } BIND(IF(BOUND(?o), ?o, ?none) AS ?a) }"
   s" SELECT ?s ?a WHERE { VALUES ?s { t:40 t:42 t:43 } OPTIONAL { ?s t:84 ?o } BIND(IF(BOUND(?o), COALESCE(IF(BOUND(?o), ?o, ?nope), 'z'), ?none) AS ?a) }"
   s" coalesce((CASE" HELD-ALIKE
   \ The branch an IF leaves unselected would error.
   s" SELECT ?s ?z WHERE { ?s t:97 ?x BIND(IF(isNumeric(?x), ?x, 1/0) AS ?z) }"
   s" SELECT ?s ?z WHERE { ?s t:97 ?x BIND(IF(isNumeric(COALESCE(?x, ?nope)), ?x, 1/0) AS ?z) }"
   s" sparql.arithmetic(" GENERIC-ALIKE
   \ An IF of one root whose test reads EXISTS, an aggregate or two spreads.
   s" SELECT ?s ?k WHERE { ?s t:98 ?w BIND(IF(EXISTS { ?s t:97 ?n }, 'a', 'b') AS ?k) }"
   s" SELECT ?s ?k WHERE { ?s t:98 ?w BIND(IF(EXISTS { ?s t:97 ?n } && RAND() < 2, 'a', 'b') AS ?k) }"
   s" WHEN true THEN $" GENERIC-ALIKE
   s" SELECT ?s (IF(COUNT(?x) > 3, 'a', 'b') AS ?k) WHERE { ?s t:96 ?x } GROUP BY ?s"
   s" SELECT ?s (IF(COUNT(?x) > 3 && RAND() < 2, 'a', 'b') AS ?k) WHERE { ?s t:96 ?x } GROUP BY ?s"
   s" WHEN true THEN $" GENERIC-ALIKE
   s" SELECT ?s ?x ?k WHERE { ?s t:84 ?v . ?x t:84 ?w BIND(IF(STR(?v) = STR(?w), 'a', 'b') AS ?k) }"
   s" SELECT ?s ?x ?k WHERE { ?s t:84 ?v . ?x t:84 ?w BIND(IF(STR(?v) = STR(?w) && RAND() < 2, 'a', 'b') AS ?k) }"
   s" WHEN true THEN $" HELD-ALIKE
   s" SELECT ?s (COALESCE(MAX(?x), 0) AS ?k) WHERE { ?s t:98 ?w OPTIONAL { ?s t:97 ?x } } GROUP BY ?s"
   s" SELECT ?s (COALESCE(MAX(?x), IF(RAND() < 2, 0, 0)) AS ?k) WHERE { ?s t:98 ?w OPTIONAL { ?s t:97 ?x } } GROUP BY ?s"
   s" sparql.rand(" GENERIC-ALIKE ;

: ROOTED-SOURCES ( ^ARENA:arena -- ^VEC:vector<u8> )
   {: a:^ :}
   a TEXT-VEC {: out:^ :}
   s" [" out VEC:APPEND
   EDGE-NUMBERS s" 97" s" number" out +EDGE s" ," out VEC:APPEND
   EDGE-STRINGS s" 96" s" string" out +EDGE
   s" 2" s" 24" s" {'type':'uri','value':'urn:test:3'}" out +CONSTANT-EDGE
   s" 1" s" 25" s" {'type':'literal','value':'a'}" out +CONSTANT-EDGE
   s" 1" s" 26" s" {'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#double'}"
   out +CONSTANT-EDGE
   s" ]" out VEC:APPEND out $ a UNQUOTE ;

: ROOTED-CHOICES-IN ( ^ARENA:arena -- )
   {: a:^ :} TYPED-SQL a ROOTED-SOURCES a SOURCES-STORE {: store:^ :}
   s" SELECT DISTINCT ?x ?k WHERE { ?x t:96 ?w BIND(IF(?w = 'z', ?x, t:3) AS ?k) ?k t:97 ?n }"
   s" {'head':{'vars':['x','k']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'},'k':{'type':'uri','value':'urn:test:3'}},{'x':{'type':'uri','value':'urn:test:2'},'k':{'type':'uri','value':'urn:test:3'}},{'x':{'type':'uri','value':'urn:test:2'},'k':{'type':'uri','value':'urn:test:2'}}]}}"
   store a EXPECT-ON drop
   s" SELECT DISTINCT ?x ?y WHERE { ?x t:96 ?w BIND(IF(?w = 'z', 4, 0.1) AS ?k) ?y t:97 ?k }"
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'},'y':{'type':'uri','value':'urn:test:3'}},{'x':{'type':'uri','value':'urn:test:2'},'y':{'type':'uri','value':'urn:test:2'}},{'x':{'type':'uri','value':'urn:test:2'},'y':{'type':'uri','value':'urn:test:3'}}]}}"
   store a EXPECT-ON drop
   s" SELECT DISTINCT ?x ?y WHERE { ?x t:97 ?n OPTIONAL { ?x t:96 ?w FILTER(?w = 'z') } ?z t:25 ?c BIND(COALESCE(?w, ?c) AS ?k) ?y t:96 ?k }"
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'},'y':{'type':'uri','value':'urn:test:1'}},{'x':{'type':'uri','value':'urn:test:2'},'y':{'type':'uri','value':'urn:test:2'}},{'x':{'type':'uri','value':'urn:test:3'},'y':{'type':'uri','value':'urn:test:1'}},{'x':{'type':'uri','value':'urn:test:6'},'y':{'type':'uri','value':'urn:test:1'}},{'x':{'type':'uri','value':'urn:test:7'},'y':{'type':'uri','value':'urn:test:1'}},{'x':{'type':'uri','value':'urn:test:8'},'y':{'type':'uri','value':'urn:test:1'}}]}}"
   store a EXPECT-ON drop
   \ The inner IF's test is settled: ?w's shape holds xsd:string alone.
   s" SELECT DISTINCT ?x ?k WHERE { ?x t:96 ?w BIND(IF(?w = 'z', ?x, IF(DATATYPE(?w) = <http://www.w3.org/2001/XMLSchema#string>, t:3, ?x)) AS ?k) ?k t:97 ?n }"
   s" {'head':{'vars':['x','k']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'},'k':{'type':'uri','value':'urn:test:3'}},{'x':{'type':'uri','value':'urn:test:2'},'k':{'type':'uri','value':'urn:test:3'}},{'x':{'type':'uri','value':'urn:test:2'},'k':{'type':'uri','value':'urn:test:2'}}]}}"
   store a EXPECT-ON drop
   \ ?d, bound to a term no root holds, and ?c, bound to one a root holds,
   \ are known terms alike but for that.
   s" SELECT DISTINCT ?x ?k WHERE { ?x t:97 ?n OPTIONAL { ?x t:26 ?d } OPTIONAL { ?x t:24 ?c } BIND(COALESCE(?d, ?c, ?x) AS ?k) ?k t:97 ?m }"
   s" {'head':{'vars':['x','k']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:2'},'k':{'type':'uri','value':'urn:test:3'}},{'x':{'type':'uri','value':'urn:test:3'},'k':{'type':'uri','value':'urn:test:3'}},{'x':{'type':'uri','value':'urn:test:6'},'k':{'type':'uri','value':'urn:test:6'}},{'x':{'type':'uri','value':'urn:test:7'},'k':{'type':'uri','value':'urn:test:7'}},{'x':{'type':'uri','value':'urn:test:8'},'k':{'type':'uri','value':'urn:test:8'}}]}}"
   store a EXPECT-ON drop
   \ An IF of several roots whose test reads EXISTS is the generic CASE.
   s" SELECT ?s ?k WHERE { ?s t:97 ?n FILTER(?n < 0) BIND(IF(EXISTS { ?s t:96 ?w }, ?s, ?n) AS ?k) }"
   s" {'head':{'vars':['s','k']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'k':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:3'},'k':{'type':'literal','value':'-0.1','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}}]}}"
   store a EXPECT-ON $ s" WHEN true THEN sparql_test.id_term(" STR:CONTAINS? TTRUE ;

\ A choice of a term some root holds, a constant or a variable bound to
\ one, answers as the generic choice: a spread joins on its root part.
: ROOTED-CHOICES ( -- ) [: ROOTED-CHOICES-IN ;] ARENA:WITH ;

\ The query of ?s, ?k and use u of ?k bound as ?r after pattern g.
: BIND-QUERY ( str str ^ARENA:arena -- str )
   {: g:str u:str a:^ :}
   s" SELECT ?s ?k ?r WHERE { " g s"  BIND((" a THREE$
   u s" ) AS ?r) }" a THREE$ ;

\ The query of ?s and ?k after pattern g, filtered by use u of ?k.
: FILTER-QUERY ( str str ^ARENA:arena -- str )
   {: g:str u:str a:^ :}
   s" SELECT ?s ?k WHERE { " g s"  FILTER(" a THREE$ u s" ) }" a THREE$ ;

\ Queries n and e answer alike on the store; their statements.
: ANSWER-ALIKE ( str str ^texts ^ARENA:arena
      -- ^VEC:vector<u8> ^VEC:vector<u8> )
   {: n:str e:str store:^ a:^ :}
   n store a ANSWER-ON {: nsql:^ ndoc:^ :}
   e store a ANSWER-ON {: esql:^ edoc:^ :}
   ndoc $ edoc $ a false SAME? dup TTRUE
   0= if ndoc $ type cr edoc $ type cr then nsql esql ;

\ Use p ?k q, bound to ?r and in a FILTER after pattern g, answers as the
\ generic p COALESCE(?k,?k) q does; bound to ?r, its statement names m
\ and the generic's not.
: AS-GENERIC ( str str str str ^texts ^ARENA:arena -- )
   {: g:str p:str q:str m:str store:^ a:^ :}
   p s" ?k" q a THREE$ {: n:str :}
   p s" COALESCE(?k,?k)" q a THREE$ {: e:str :}
   g n a BIND-QUERY g e a BIND-QUERY store a ANSWER-ALIKE
   {: nsql:^ esql:^ :}
   nsql $ m STR:CONTAINS? TTRUE esql $ m STR:CONTAINS? TFALSE
   g n a FILTER-QUERY g e a FILTER-QUERY store a ANSWER-ALIKE 2drop ;

\ The text after a native IRI compare of ?k, false or true where negated,
\ then t.
: COMPARE-END ( bool str ^ARENA:arena -- str )
   {: negated:bool t:str a:^ :}
   s" )," negated if s" true) " else s" false) " then t a THREE$ ;

\ AS-GENERIC of `=`, `!=`, IN, NOT IN and sameTerm of ?k and constant c
\ after pattern g; t follows the native compare in the bound use.
: COMPARES ( str str str ^texts ^ARENA:arena -- )
   {: g:str c:str t:str store:^ a:^ :}
   false t a COMPARE-END {: equal:str :}
   true t a COMPARE-END {: unequal:str :}
   g s" " s"  = " c s" " a THREE$ equal store a AS-GENERIC
   g s" " s"  != " c s" " a THREE$ unequal store a AS-GENERIC
   g s" " s"  IN (" c s" , t:11)" a THREE$ equal store a AS-GENERIC
   g s" " s"  NOT IN (" c s" , t:11)" a THREE$ unequal store a AS-GENERIC
   g s" sameTerm(" s" , " c s" )" a THREE$ equal store a AS-GENERIC ;

\ COMPARES of an IRI held and present, and held and absent with an id and
\ without; `=` and IN of ?k and a literal answer as the generic does, and
\ neither bound statement names the native compare.
: CONSTANTS-COMPARE ( str str ^texts ^ARENA:arena -- )
   {: g:str t:str store:^ a:^ :}
   g s" t:10" t store a COMPARES
   g s" t:99" t store a COMPARES
   g s" <urn:x>" t store a COMPARES
   false t a COMPARE-END {: m:str :}
   g s" ?k = 'Lathe'" a BIND-QUERY
   g s" COALESCE(?k,?k) = 'Lathe'" a BIND-QUERY store a ANSWER-ALIKE
   drop $ m STR:CONTAINS? TFALSE
   g s" ?k = 'Lathe'" a FILTER-QUERY
   g s" COALESCE(?k,?k) = 'Lathe'" a FILTER-QUERY store a ANSWER-ALIKE 2drop
   g s" ?k IN ('Lathe', t:11)" a BIND-QUERY
   g s" COALESCE(?k,?k) IN ('Lathe', t:11)" a BIND-QUERY store a ANSWER-ALIKE
   drop $ m STR:CONTAINS? TFALSE
   g s" ?k IN ('Lathe', t:11)" a FILTER-QUERY
   g s" COALESCE(?k,?k) IN ('Lathe', t:11)" a FILTER-QUERY
   store a ANSWER-ALIKE 2drop ;

: IRI-COMPARES-IN ( ^ARENA:arena -- )
   {: a:^ :}
   s" VALUES ?s { t:1 t:10 } OPTIONAL { ?s a ?k }" s" END" a NODE-STORE
   a CONSTANTS-COMPARE
   s" VALUES ?s { t:1 t:3 t:99 } OPTIONAL { SELECT DISTINCT ?s ?k WHERE { ?s a ?k } }"
   s" ELSE" a MIXED-STORE a CONSTANTS-COMPARE ;

\ A compare of an IRI column, plain or a union's native part beside its
\ terms, with a constant answers as the generic compare, ?k bound or not.
: IRI-COMPARES ( -- ) [: IRI-COMPARES-IN ;] ARENA:WITH ;

\ A union grouped branch by branch answers as the whole union does when a
\ branch has an error or no solution. STRLEN of an IRI is an error.
: BRANCH-GROUPING ( -- )
   \ ?g is apart: each graph's branch holds its own groups.
   s" SELECT ?g (SUM(STRLEN(?o)) AS ?n) WHERE { GRAPH ?g { ?s ?p ?o } } GROUP BY ?g"
   s"  GROUP BY " 2
   s" {'head':{'vars':['g','n']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'},'n':{'type':'literal','value':'9','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'g':{'type':'uri','value':'urn:test:7'}}]}}"
   TIMES
   s" SELECT ?g (COUNT(*) AS ?n) WHERE { GRAPH ?g { ?s ?p ?o FILTER(?s = t:3) } } GROUP BY ?g"
   s"  GROUP BY " 2
   s" {'head':{'vars':['g','n']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'},'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   TIMES
   \ HAVING drops urn:test:7's group of one.
   s" SELECT ?g (COUNT(*) AS ?n) WHERE { GRAPH ?g { ?s ?p ?o FILTER(?s != t:2) } } GROUP BY ?g HAVING (COUNT(*) > 1)"
   s"  GROUP BY " 2
   s" {'head':{'vars':['g','n']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'},'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   TIMES
   \ The second branch leaves ?o unbound: its solutions are one group.
   s" SELECT ?o (COUNT(*) AS ?n) WHERE { { ?s t:20 ?o } UNION { ?s t:30 ?w } } GROUP BY ?o"
   s"  GROUP BY " 3
   s" {'head':{'vars':['o','n']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:1'},'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'o':{'type':'uri','value':'urn:test:2'},'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'n':{'type':'literal','value':'4','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   TIMES
   \ The label branch groups on its native column, which the union
   \ presents as a term.
   s" SELECT ?o (COUNT(*) AS ?n) WHERE { { ?s t:20 ?o } UNION { t:1 rdfs:label ?o } } GROUP BY ?o"
   s" SELECT sparql_test.string_term(u.label), count(*) FROM sparql_test.node AS u WHERE u.id = sparql_test.id($3) AND u.label IS NOT NULL GROUP BY u.label)"
   s" {'head':{'vars':['o','n']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:1'},'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'o':{'type':'uri','value':'urn:test:2'},'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'o':{'type':'literal','value':'Lathe'},'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   HOLDS
   \ A group of ?s spans both graphs: the partials combine.
   s" SELECT ?s (MIN(STRLEN(?o)) AS ?lo) (MAX(STRLEN(?o)) AS ?hi) WHERE { GRAPH ?g { ?s ?p ?o } } GROUP BY ?s"
   s"  GROUP BY " 3
   s" {'head':{'vars':['s','lo','hi']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'hi':{'type':'literal','value':'5','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:3'},'lo':{'type':'literal','value':'4','datatype':'http://www.w3.org/2001/XMLSchema#integer'},'hi':{'type':'literal','value':'4','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   TIMES
   s" SELECT (COUNT(*) AS ?n) (MIN(?o) AS ?lo) WHERE { GRAPH ?g { ?s ?p ?o FILTER(?s = t:3) } }"
   s"  HAVING count(*)>0" 2
   s" {'head':{'vars':['n','lo']},'results':{'bindings':[{'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'},'lo':{'type':'literal','value':'worn'}}]}}"
   TIMES
   s" SELECT (COUNT(*) AS ?n) (MIN(?o) AS ?lo) WHERE { GRAPH ?g { ?s ?p ?o FILTER(?s = t:9) } }"
   s"  HAVING count(*)>0" 2
   s" {'head':{'vars':['n','lo']},'results':{'bindings':[{'n':{'type':'literal','value':'0','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   TIMES ;

\ The query's plan hashes an aggregate when hashed, else none.
: HASHES-ON ( str bool ^texts ^ARENA:arena -- )
   {: q:str hashed:bool store:^ a:^ :}
   s" COSTS OFF" q store a PLAN-ON {: plan:^ :}
   plan $ s\" \"Hashed\"" STR:CONTAINS? hashed xor
   dup TFALSE if plan $ type cr then ;

\ With sorting off the planner hashes whatever it may: grouped COUNT(*)
\ does, and no grouping with a GROUP_CONCAT does.
: UNHASHED-ON ( ^ARENA:arena -- )
   {: a:^ :}
   s" 1048576" a STORE {: store:^ :}
   s" SET enable_sort = off" a SETTING
   s" SELECT ?k (COUNT(*) AS ?n) WHERE { ?s a ?k ; rdfs:label ?l } GROUP BY ?k"
   true store a HASHES-ON
   s" SELECT ?k (GROUP_CONCAT(?l) AS ?c) WHERE { ?s a ?k ; rdfs:label ?l } GROUP BY ?k"
   false store a HASHES-ON
   s" RESET enable_sort" a SETTING ;

: UNHASHED-GROUPS ( -- ) [: UNHASHED-ON ;] ARENA:WITH ;

: ONE-SORT-ON ( ^ARENA:arena -- )
   {: a:^ :}
   s" COSTS OFF" s" SELECT ?s ?w WHERE { ?s t:30 ?w } ORDER BY ?w"
   s" 1048576" a STORE a PLAN-ON {: plan:^ :}
   plan $ s\" \"Node Type\": \"Sort\"" STR:COUNT-SUB dup 1 T=
   1 <> if plan $ type cr then ;

\ An ordered document sorts its solutions once.
: ONE-SORT ( -- ) [: ONE-SORT-ON ;] ARENA:WITH ;

\ An IF of a RAND test binds exactly one of its native branches in each
\ of 90 solutions.
: VOLATILE-CHOICE ( -- )
   s" SELECT (COUNT(*) AS ?n) WHERE { VALUES ?k { 1 2 3 4 5 } ?s t:97 ?x . ?s t:96 ?w BIND(IF(RAND() < 0.5, ?x, ?w) AS ?z) FILTER(BOUND(?z) && sameTerm(?z, ?x) != sameTerm(?z, ?w)) }"
   s" {'head':{'vars':['n']},'results':{'bindings':[{'n':{'type':'literal','value':'90','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   TYPED-ORDERED ;

: PLACED ( str str str ^ARENA:arena -- )
   {: pattern:str key:str w:str a:^ :}
   a TEXT-VEC {: q:^ :}
   s" SELECT ?n WHERE { " q VEC:APPEND pattern q VEC:APPEND
   s"  } ORDER BY " q VEC:APPEND key q VEC:APPEND
   q $ true false a HELD-STORE a ANSWER-ON nip {: doc:^ :}
   doc $ w a UNQUOTE $ a true SAME? dup TTRUE
   0= if doc $ type cr then ;

: UNBOUND-LOWEST-IN ( str ^ARENA:arena -- )
   {: pattern:str a:^ :}
   pattern s" ?x"
   s" {'head':{'vars':['n']},'results':{'bindings':[{'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'n':{'type':'literal','value':'3','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   a PLACED
   pattern s" DESC(?x)"
   s" {'head':{'vars':['n']},'results':{'bindings':[{'n':{'type':'literal','value':'3','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   a PLACED ;

\ The pattern, on held, leaves ?x unbound where ?n is 1 and binds it to a
\ number where 2 and a string where 3: ?x orders ?n so, and back descending.
: UNBOUND-LOWEST ( str -- ) [: UNBOUND-LOWEST-IN ;] ARENA:WITH ;

\ ORDER BY, then OFFSET and LIMIT; strings order by code point.
: ORDERS ( -- )
   s" SELECT ?s ?w WHERE { ?s t:30 ?w } ORDER BY DESC(?w) LIMIT 2 OFFSET 1"
   s" {'head':{'vars':['s','w']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:2'},'w':{'type':'literal','value':'950.5','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}},{'s':{'type':'uri','value':'urn:test:3'},'w':{'type':'literal','value':'12','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   ORDERED
   s" SELECT ?l WHERE { ?s a t:12 . ?s rdfs:label ?l } ORDER BY ?l"
   s" {'head':{'vars':['l']},'results':{'bindings':[{'l':{'type':'literal','value':'B'}},{'l':{'type':'literal','value':'a'}},{'l':{'type':'literal','value':'b'}},{'l':{'type':'literal','value':'é'}}]}}"
   ORDERED
   \ A number or an IRI that may be unbound orders unbound first, and
   \ last descending, in GROUP_CONCAT too.
   s" SELECT ?s ?k WHERE { ?s rdfs:label ?l OPTIONAL { GRAPH t:7 { ?s t:23 ?k } } FILTER(?s IN (t:1, t:2, t:3)) } ORDER BY ?k"
   s" {'head':{'vars':['s','k']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:1'},'k':{'type':'uri','value':'urn:test:7'}},{'s':{'type':'uri','value':'urn:test:2'},'k':{'type':'uri','value':'urn:test:8'}}]}}"
   ORDERED
   s" SELECT (GROUP_CONCAT(STR(?s); SEPARATOR=','; ORDER BY ?k) AS ?c) WHERE { ?s rdfs:label ?l OPTIONAL { GRAPH t:7 { ?s t:23 ?k } } FILTER(?s IN (t:1, t:2, t:3)) }"
   s" {'head':{'vars':['c']},'results':{'bindings':[{'c':{'type':'literal','value':'urn:test:3,urn:test:1,urn:test:2'}}]}}"
   ORDERED
   s" SELECT ?s ?x WHERE { ?s t:87 ?t OPTIONAL { ?s t:97 ?x FILTER(?x > -1 && ?x < 1) } } ORDER BY DESC(?x) ?s"
   s" {'head':{'vars':['s','x']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'x':{'type':'literal','value':'0.1','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}},{'s':{'type':'uri','value':'urn:test:3'},'x':{'type':'literal','value':'-0.1','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}},{'s':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:4'}},{'s':{'type':'uri','value':'urn:test:5'}},{'s':{'type':'uri','value':'urn:test:9'}}]}}"
   TYPED-ORDERED
   \ A term, a spread and two choices of several types.
   s" VALUES (?n ?x) { (3 'a') (1 UNDEF) (2 3) }" UNBOUND-LOWEST
   s" VALUES (?n ?s) { (3 t:43) (1 t:40) (2 t:42) } OPTIONAL { ?s t:84 ?x }"
   UNBOUND-LOWEST
   s" VALUES (?n ?s) { (3 t:41) (1 t:42) (2 t:40) } OPTIONAL { ?s t:81 ?a FILTER(?a = 3) } OPTIONAL { ?s t:82 ?b } BIND(COALESCE(?a, ?b) AS ?x)"
   UNBOUND-LOWEST
   s" VALUES (?n ?s) { (3 t:41) (1 t:42) (2 t:40) } OPTIONAL { ?s t:81 ?a FILTER(?a = 3) } OPTIONAL { ?s t:82 ?b } BIND(IF(?n = 3, ?b, ?a) AS ?x)"
   UNBOUND-LOWEST
   \ A variable an earlier key sorts by adds no key.
   s" SELECT ?k ?l WHERE { ?s a ?k ; rdfs:label ?l } ORDER BY ?k ?l DESC(?k) ?l"
   s" SELECT ?k ?l WHERE { ?s a ?k ; rdfs:label ?l } ORDER BY ?k ?l"
   SAME-STATEMENT ;

: DISTINCTS ( -- )
   s" SELECT DISTINCT ?o WHERE { ?s t:20 ?o }"
   s" {'head':{'vars':['o']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:1'}},{'o':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   s" SELECT DISTINCT ?o WHERE { ?s t:20 ?o } ORDER BY DESC(?o)"
   s" {'head':{'vars':['o']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:2'}},{'o':{'type':'uri','value':'urn:test:1'}}]}}"
   ORDERED
   \ DISTINCT of variables ordered by them alone is GROUP BY of them.
   s" SELECT DISTINCT ?o WHERE { ?s t:20 ?o } ORDER BY DESC(?o)"
   s" SELECT ?o WHERE { ?s t:20 ?o } GROUP BY ?o ORDER BY DESC(?o)"
   SAME-STATEMENT
   s" SELECT DISTINCT ?o WHERE { ?s t:20 ?o }"
   s" SELECT ?o WHERE { ?s t:20 ?o } GROUP BY ?o"
   SAME-STATEMENT
   \ An unbound value is one group, ordered first.
   s" SELECT DISTINCT ?o ?l WHERE { ?s t:20 ?o OPTIONAL { ?s rdfs:label ?l } } ORDER BY ?o ?l"
   s" {'head':{'vars':['o','l']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:1'}},{'o':{'type':'uri','value':'urn:test:1'},'l':{'type':'literal','value':'Spindle'}},{'o':{'type':'uri','value':'urn:test:2'},'l':{'type':'literal','value':'Bolt'}}]}}"
   ORDERED
   \ An alias or * keeps DISTINCT, ordered by projected names alone.
   s" SELECT DISTINCT ?o (STR(?o) AS ?t) WHERE { ?s t:20 ?o } ORDER BY DESC(?t)"
   s" {'head':{'vars':['o','t']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:2'},'t':{'type':'literal','value':'urn:test:2'}},{'o':{'type':'uri','value':'urn:test:1'},'t':{'type':'literal','value':'urn:test:1'}}]}}"
   ORDERED
   s" SELECT DISTINCT * WHERE { { ?s t:20 ?o } UNION { ?s t:20 ?o } } ORDER BY DESC(?o) ?s"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:4'},'o':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:3'},'o':{'type':'uri','value':'urn:test:1'}},{'s':{'type':'uri','value':'urn:test:5'},'o':{'type':'uri','value':'urn:test:1'}}]}}"
   ORDERED
   \ Ordered by another variable or an aggregate, each value keeps its
   \ first place.
   s" SELECT DISTINCT ?o WHERE { ?s t:20 ?o FILTER(?s != t:3) } ORDER BY ?s"
   s" {'head':{'vars':['o']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:2'}},{'o':{'type':'uri','value':'urn:test:1'}}]}}"
   ORDERED
   s" SELECT DISTINCT (STR(?o) AS ?t) WHERE { ?s t:20 ?o } GROUP BY ?o ORDER BY COUNT(?s)"
   s" {'head':{'vars':['t']},'results':{'bindings':[{'t':{'type':'literal','value':'urn:test:2'}},{'t':{'type':'literal','value':'urn:test:1'}}]}}"
   ORDERED
   \ A volatile key may differ between solutions of one value.
   s" SELECT DISTINCT ?o WHERE { ?s t:20 ?o } ORDER BY RAND() LIMIT 1"
   s" SELECT ?o WHERE { ?s t:20 ?o } GROUP BY ?o ORDER BY RAND() LIMIT 1"
   OTHER-STATEMENT
   \ Each branch's scan is grouped, then their union once.
   s" SELECT DISTINCT ?o WHERE { { ?s t:20 ?o } UNION { ?s t:20 ?o } UNION { t:1 rdfs:label ?o } UNION { ?s t:30 ?w } } ORDER BY ?o"
   s" {'head':{'vars':['o']},'results':{'bindings':[{},{'o':{'type':'uri','value':'urn:test:1'}},{'o':{'type':'uri','value':'urn:test:2'}},{'o':{'type':'literal','value':'Lathe'}}]}}"
   ORDERED
   s" SELECT DISTINCT ?o WHERE { { ?s t:20 ?o } UNION { ?s t:20 ?o } UNION { t:1 rdfs:label ?o } UNION { ?s t:30 ?w } } ORDER BY ?o"
   s"  GROUP BY " 6
   s" {'head':{'vars':['o']},'results':{'bindings':[{},{'o':{'type':'uri','value':'urn:test:1'}},{'o':{'type':'uri','value':'urn:test:2'}},{'o':{'type':'literal','value':'Lathe'}}]}}"
   TIMES
   \ A source binding ?p to a constant probes for one row of it, the two
   \ of table node each; one with none at run time, as t:80 of t:5,
   \ answers none.
   s" SELECT DISTINCT ?p WHERE { ?s ?p ?o } ORDER BY ?p"
   s" EXISTS (" 4
   s" {'head':{'vars':['p']},'results':{'bindings':[{'p':{'type':'uri','value':'http://www.w3.org/1999/02/22-rdf-syntax-ns#type'}},{'p':{'type':'uri','value':'http://www.w3.org/2000/01/rdf-schema#label'}},{'p':{'type':'uri','value':'urn:test:20'}},{'p':{'type':'uri','value':'urn:test:21'}},{'p':{'type':'uri','value':'urn:test:22'}},{'p':{'type':'uri','value':'urn:test:25'}},{'p':{'type':'uri','value':'urn:test:26'}},{'p':{'type':'uri','value':'urn:test:30'}},{'p':{'type':'uri','value':'urn:test:31'}},{'p':{'type':'uri','value':'urn:test:70'}},{'p':{'type':'uri','value':'urn:test:71'}},{'p':{'type':'uri','value':'urn:test:80'}},{'p':{'type':'uri','value':'urn:test:85'}}]}}"
   TIMES
   s" SELECT DISTINCT ?p WHERE { t:5 ?p ?o }"
   s" EXISTS (" 4
   s" {'head':{'vars':['p']},'results':{'bindings':[{'p':{'type':'uri','value':'http://www.w3.org/1999/02/22-rdf-syntax-ns#type'}},{'p':{'type':'uri','value':'urn:test:20'}}]}}"
   TIMES
   s" SELECT DISTINCT ?p WHERE { ?s ?p ?o } ORDER BY ?p LIMIT 3 OFFSET 10"
   s" EXISTS (" 4
   s" {'head':{'vars':['p']},'results':{'bindings':[{'p':{'type':'uri','value':'urn:test:71'}},{'p':{'type':'uri','value':'urn:test:80'}},{'p':{'type':'uri','value':'urn:test:85'}}]}}"
   TIMES ;

\ A DISTINCT over solutions already distinct answers as its GROUP BY of the
\ projection does, and so does one that projects no key or joins the groups.
: GROUPED-DISTINCTS ( -- )
   s" SELECT DISTINCT ?x ?c WHERE { { SELECT ?x (COUNT(?y) AS ?c) WHERE { ?x ?p ?y } GROUP BY ?x } } ORDER BY DESC(?c) ?x"
   s" SELECT ?x ?c WHERE { { SELECT ?x (COUNT(?y) AS ?c) WHERE { ?x ?p ?y } GROUP BY ?x } } GROUP BY ?x ?c ORDER BY DESC(?c) ?x"
   ORDERED-ALIKE
   s" SELECT DISTINCT ?x (COUNT(?y) AS ?c) WHERE { ?x ?p ?y } GROUP BY ?x ORDER BY DESC(?c) ?x"
   s" SELECT ?x ?c WHERE { { SELECT ?x (COUNT(?y) AS ?c) WHERE { ?x ?p ?y } GROUP BY ?x } } GROUP BY ?x ?c ORDER BY DESC(?c) ?x"
   ORDERED-ALIKE
   s" SELECT DISTINCT ?c WHERE { { SELECT ?x (COUNT(?y) AS ?c) WHERE { ?x ?p ?y } GROUP BY ?x } } ORDER BY ?c"
   s" SELECT ?c WHERE { { SELECT ?x (COUNT(?y) AS ?c) WHERE { ?x ?p ?y } GROUP BY ?x } } GROUP BY ?c ORDER BY ?c"
   ORDERED-ALIKE
   s" SELECT DISTINCT ?x ?c WHERE { { SELECT ?x (COUNT(?y) AS ?c) WHERE { ?x ?p ?y } GROUP BY ?x } ?x ?q ?z } ORDER BY DESC(?c) ?x"
   s" SELECT ?x ?c WHERE { { SELECT ?x (COUNT(?y) AS ?c) WHERE { ?x ?p ?y } GROUP BY ?x } ?x ?q ?z } GROUP BY ?x ?c ORDER BY DESC(?c) ?x"
   ORDERED-ALIKE ;

\ COUNT(DISTINCT *) counts the named variables only: the path meets t:1
\ from t:1 through t:3 and through t:5, and _:b binds t:3 and t:5.
: STAR-COUNTS ( -- )
   s" SELECT (COUNT(DISTINCT *) AS ?n) WHERE { ?s ^t:20/t:20 ?o FILTER(?s = t:1) }"
   s" {'head':{'vars':['n']},'results':{'bindings':[{'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   EXPECT
   s" SELECT (COUNT(DISTINCT *) AS ?n) WHERE { _:b t:20 ?o FILTER(?o = t:1) }"
   s" {'head':{'vars':['n']},'results':{'bindings':[{'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   EXPECT ;

\ A subquery binds only what it projects; its ?s below is not the outer ?s.
: SUBQUERIES ( -- )
   s" SELECT ?s ?l WHERE { ?s rdfs:label ?l { SELECT ?s WHERE { ?s a t:10 } } }"
   s" {'head':{'vars':['s','l']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'l':{'type':'literal','value':'Lathe'}},{'s':{'type':'uri','value':'urn:test:2'},'l':{'type':'literal','value':'Mill'}}]}}"
   EXPECT
   s" SELECT ?l ?n WHERE { ?o rdfs:label ?l { SELECT ?o (COUNT(?s) AS ?n) WHERE { ?s t:20 ?o } GROUP BY ?o } }"
   s" {'head':{'vars':['l','n']},'results':{'bindings':[{'l':{'type':'literal','value':'Lathe'},'n':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'l':{'type':'literal','value':'Mill'},'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   EXPECT
   s" SELECT ?l WHERE { ?s rdfs:label ?l { SELECT ?s WHERE { ?s t:30 ?w } ORDER BY DESC(?w) LIMIT 2 OFFSET 1 } }"
   s" {'head':{'vars':['l']},'results':{'bindings':[{'l':{'type':'literal','value':'Mill'}},{'l':{'type':'literal','value':'Spindle'}}]}}"
   EXPECT
   \ EXISTS meets the outer ?s with the sliced rows: Spindle and Bolt weigh
   \ less than the first two.
   s" SELECT ?l WHERE { ?s rdfs:label ?l FILTER EXISTS { { SELECT ?s WHERE { ?s t:30 ?w } ORDER BY DESC(?w) LIMIT 2 } } }"
   s" {'head':{'vars':['l']},'results':{'bindings':[{'l':{'type':'literal','value':'Lathe'}},{'l':{'type':'literal','value':'Mill'}}]}}"
   EXPECT
   s" SELECT ?s ?k WHERE { ?s t:20 ?o { SELECT ?k WHERE { ?s a ?k FILTER(?s = t:1) } } }"
   s" {'head':{'vars':['s','k']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'k':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:4'},'k':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:5'},'k':{'type':'uri','value':'urn:test:10'}}]}}"
   EXPECT
   \ The body, met by the outer ?s, sees no outer ?l: !bound(?l) holds in it.
   s" SELECT ?s ?k WHERE { ?s rdfs:label ?l { SELECT ?s ?k WHERE { ?s a ?k FILTER(!bound(?l)) } } }"
   s" {'head':{'vars':['s','k']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'k':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:2'},'k':{'type':'uri','value':'urn:test:10'}},{'s':{'type':'uri','value':'urn:test:3'},'k':{'type':'uri','value':'urn:test:11'}},{'s':{'type':'uri','value':'urn:test:4'},'k':{'type':'uri','value':'urn:test:11'}},{'s':{'type':'uri','value':'urn:test:40'},'k':{'type':'uri','value':'urn:test:12'}},{'s':{'type':'uri','value':'urn:test:41'},'k':{'type':'uri','value':'urn:test:12'}},{'s':{'type':'uri','value':'urn:test:42'},'k':{'type':'uri','value':'urn:test:12'}},{'s':{'type':'uri','value':'urn:test:43'},'k':{'type':'uri','value':'urn:test:12'}}]}}"
   EXPECT ;

: NEST-ONCE-IN ( ^ARENA:arena -- )
   {: a:^ :}
   s" SELECT ?x WHERE { ?x t:26 ?y FILTER EXISTS { ?x t:26+ ?a FILTER EXISTS { ?a t:26+ t:62 } } }"
   s" SELECT ?x WHERE { ?x t:26 ?y FILTER EXISTS { ?x t:26+ ?a FILTER(BOUND(?y)) FILTER EXISTS { ?a t:26+ t:62 } } }"
   s" 1048576" a STORE a ANSWER-ALIKE {: once:^ each:^ :}
   once $ s" EXISTS (" STR:CONTAINS? TFALSE
   each $ s" EXISTS (" STR:CONTAINS? TTRUE ;

\ A nest of walks to a constant, answered once, answers as the nest tested
\ per row does, which its FILTER reading the row's ?y keeps.
: NEST-ONCE ( -- )
   [: NEST-ONCE-IN ;] ARENA:WITH
   s" SELECT ?x WHERE { ?x t:26 ?y FILTER EXISTS { ?x t:26+ ?a FILTER EXISTS { ?a t:26+ t:62 } } }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:60'}}]}}"
   EXPECT ;

: STAR-NEST-ONCE-IN ( ^ARENA:arena -- )
   {: a:^ :}
   s" SELECT ?x WHERE { ?x t:26 ?y FILTER EXISTS { ?x t:26* ?a FILTER EXISTS { ?a t:26* t:62 } } }"
   s" SELECT ?x WHERE { ?x t:26 ?y FILTER EXISTS { ?x t:26* ?a FILTER(BOUND(?y)) FILTER EXISTS { ?a t:26* t:62 } } }"
   s" 1048576" a STORE a ANSWER-ALIKE {: once:^ each:^ :}
   once $ s" EXISTS (" STR:CONTAINS? TFALSE
   each $ s" EXISTS (" STR:CONTAINS? TTRUE ;

\ A `*` nest answered once answers as tested per row; from t:99, of no
\ triple, the row is kept where each `*` has a substituted end, else dropped.
: STAR-NEST-ONCE ( -- )
   [: STAR-NEST-ONCE-IN ;] ARENA:WITH
   s" {'head':{'vars':['x']},'results':{'bindings':[]}}" {: nothing:str :}
   s" SELECT ?x WHERE { VALUES ?x { t:99 t:60 } FILTER EXISTS { ?x t:26* ?a FILTER EXISTS { ?a t:26* t:99 } } }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:99'}}]}}"
   EXPECT
   s" SELECT ?x WHERE { VALUES ?x { t:99 } FILTER EXISTS { ?x t:26* ?m . ?m t:26* ?a FILTER EXISTS { ?a t:26* t:99 } } }"
   nothing EXPECT
   s" SELECT ?x WHERE { VALUES ?x { t:99 } FILTER EXISTS { ?x t:26* ?a FILTER EXISTS { ?a t:26* ?m . ?m t:26* ?b FILTER EXISTS { ?b t:26* t:99 } } } }"
   nothing EXPECT ;

\ urn:a: cycle 1-2-3, 9 and 15 each with an edge to 9; chains 4-5-6, 10-12-13
\ and 11-14-15; 7 has no edge. urn:k's objects are the keys.
: BOUND-ONCE-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s" {'bytes':1048576,'shapes':{'id':{'in':'sparql_test.id','out':'sparql_test.id_term','holds':'uri'}},'keys':{},'sources':[{'from':'(SELECT * FROM (VALUES (1::bigint,2::bigint),(2,3),(3,1),(1,9),(2,9),(3,9),(9,9),(4,5),(5,6),(10,12),(12,13),(11,14),(14,15),(15,9)) t(s,o))','graph':null,'s':{'col':'s','shape':'id','indexed':true},'p':{'term':{'type':'uri','value':'urn:a'}},'o':{'col':'o','shape':'id','indexed':true}},{'from':'(SELECT * FROM (VALUES (101::bigint,1::bigint),(104,4),(105,5),(107,7),(110,10),(111,11),(112,4),(113,1),(113,4)) t(s,o))','graph':null,'s':{'col':'s','shape':'id','indexed':true},'p':{'term':{'type':'uri','value':'urn:k'}},'o':{'col':'o','shape':'id','indexed':true}}]}"
   a UNQUOTE s" {}" a UNQUOTE a STORE-TEXTS ;

\ The query and its per-row twin answer w on the store; the query's
\ statement is the once form, the twin's tests EXISTS per row.
: BOUND-ONCE-ASK ( str str str ^texts ^ARENA:arena -- )
   {: q:str each:str w:str store:^ a:^ :}
   q w store a EXPECT-ON {: once:^ :}
   each w store a EXPECT-ON {: per:^ :}
   once $ s"  LEFT JOIN (WITH " STR:COUNT-SUB 1 T=
   once $ s" EXISTS (WITH RECURSIVE" STR:COUNT-SUB 0 T=
   per $ s"  LEFT JOIN (WITH " STR:COUNT-SUB 0 T=
   per $ s" EXISTS (WITH RECURSIVE" STR:COUNT-SUB 0 > TTRUE ;

: BOUND-ONCE-IN ( ^ARENA:arena -- )
   {: a:^ :}
   a BOUND-ONCE-STORE {: store:^ :}
   s" SELECT ?s WHERE { ?s <urn:k> ?o0 FILTER EXISTS { ?o0 <urn:a>+ ?o1 FILTER EXISTS { ?o1 <urn:a>+ ?o2 FILTER NOT EXISTS { ?o2 <urn:a> <urn:test:9> } } } }"
   s" SELECT ?s WHERE { ?s <urn:k> ?o0 FILTER EXISTS { ?o0 <urn:a>+ ?o1 FILTER(BOUND(?s)) FILTER EXISTS { ?o1 <urn:a>+ ?o2 FILTER NOT EXISTS { ?o2 <urn:a> <urn:test:9> } } } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:104'}},{'s':{'type':'uri','value':'urn:test:110'}},{'s':{'type':'uri','value':'urn:test:112'}},{'s':{'type':'uri','value':'urn:test:113'}}]}}"
   store a BOUND-ONCE-ASK
   s" SELECT ?s WHERE { ?s <urn:k> ?o0 FILTER NOT EXISTS { ?o0 <urn:a>+ ?o1 FILTER EXISTS { ?o1 <urn:a>+ ?o2 FILTER NOT EXISTS { ?o2 <urn:a> <urn:test:9> } } } }"
   s" SELECT ?s WHERE { ?s <urn:k> ?o0 FILTER NOT EXISTS { ?o0 <urn:a>+ ?o1 FILTER(BOUND(?s)) FILTER EXISTS { ?o1 <urn:a>+ ?o2 FILTER NOT EXISTS { ?o2 <urn:a> <urn:test:9> } } } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:101'}},{'s':{'type':'uri','value':'urn:test:105'}},{'s':{'type':'uri','value':'urn:test:107'}},{'s':{'type':'uri','value':'urn:test:111'}},{'s':{'type':'uri','value':'urn:test:113'}}]}}"
   store a BOUND-ONCE-ASK
   s" SELECT ?s WHERE { ?s <urn:k> ?o0 FILTER EXISTS { ?o0 <urn:a>* ?o1 FILTER EXISTS { ?o1 <urn:a>+ ?o2 FILTER NOT EXISTS { ?o2 <urn:a> <urn:test:9> } } } }"
   s" SELECT ?s WHERE { ?s <urn:k> ?o0 FILTER EXISTS { ?o0 <urn:a>* ?o1 FILTER(BOUND(?s)) FILTER EXISTS { ?o1 <urn:a>+ ?o2 FILTER NOT EXISTS { ?o2 <urn:a> <urn:test:9> } } } }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:104'}},{'s':{'type':'uri','value':'urn:test:105'}},{'s':{'type':'uri','value':'urn:test:110'}},{'s':{'type':'uri','value':'urn:test:111'}},{'s':{'type':'uri','value':'urn:test:112'}},{'s':{'type':'uri','value':'urn:test:113'}}]}}"
   store a BOUND-ONCE-ASK ;

\ A nest of `+` walks to an end only NOT EXISTS tests, answered once, answers
\ as per row, around cycles and from keys with no edge or private witnesses.
: BOUND-ONCE ( -- ) [: BOUND-ONCE-IN ;] ARENA:WITH ;

: PATHS ( -- )
   \ ^p swaps the ends; p/q joins on a hidden variable; p|q is a UNION.
   s" SELECT ?s WHERE { t:1 ^t:20 ?s }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:5'}}]}}"
   EXPECT
   s" SELECT ?x WHERE { t:3 t:20/t:21 ?x }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   s" SELECT ?x WHERE { t:1 t:21|t:30 ?x }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:2'}},{'x':{'type':'literal','value':'1200','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   EXPECT
   \ A member outside a column's shape excludes nothing there.
   s" SELECT ?o WHERE { t:4 !(t:20|rdfs:label) ?o }"
   s" {'head':{'vars':['o']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:4'}},{'o':{'type':'uri','value':'urn:test:11'}},{'o':{'type':'literal','value':'0.25','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}}]}}"
   EXPECT
   s" SELECT ?s WHERE { t:2 !(^t:20) ?s }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}}]}}"
   EXPECT
   \ Each node once, around the cycle too.
   s" SELECT ?x WHERE { t:50 t:25+ ?x }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:51'}},{'x':{'type':'uri','value':'urn:test:52'}},{'x':{'type':'uri','value':'urn:test:50'}}]}}"
   EXPECT
   s" SELECT ?x WHERE { t:50 t:25* ?x }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:50'}},{'x':{'type':'uri','value':'urn:test:51'}},{'x':{'type':'uri','value':'urn:test:52'}}]}}"
   EXPECT
   s" SELECT ?x WHERE { ?x t:26* t:62 }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:62'}},{'x':{'type':'uri','value':'urn:test:61'}},{'x':{'type':'uri','value':'urn:test:60'}}]}}"
   EXPECT
   s" SELECT ?x WHERE { t:60 t:26? ?x }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:60'}},{'x':{'type':'uri','value':'urn:test:61'}}]}}"
   EXPECT
   s" SELECT ?x WHERE { t:99 t:26* ?x }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:99'}}]}}"
   EXPECT
   s" SELECT ?x ?y WHERE { ?x t:26+ ?y }"
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:60'},'y':{'type':'uri','value':'urn:test:61'}},{'x':{'type':'uri','value':'urn:test:60'},'y':{'type':'uri','value':'urn:test:62'}},{'x':{'type':'uri','value':'urn:test:61'},'y':{'type':'uri','value':'urn:test:62'}}]}}"
   EXPECT
   \ A `+` read only for existence: 60 and 61 step on the chain, 62 does not.
   s" SELECT ?x WHERE { VALUES ?x { t:60 t:61 t:62 } FILTER EXISTS { ?x t:26+ ?y } }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:60'}},{'x':{'type':'uri','value':'urn:test:61'}}]}}"
   EXPECT
   s" SELECT ?x WHERE { VALUES ?x { t:60 t:61 t:62 } FILTER NOT EXISTS { ?x t:26+ ?y } }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:62'}}]}}"
   EXPECT
   s" SELECT ?x WHERE { VALUES ?x { t:60 t:61 t:62 } MINUS { ?x t:26+ ?y } }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:62'}}]}}"
   EXPECT
   \ From neither end bound, the first steps are all the pairs: a self loop,
   \ a cycle and its pairs repeated, of a union.
   s" SELECT ?x ?y WHERE { ?x (t:22|t:25|t:25)+ ?y }"
   s" SELECT p.a AS k,p.b AS e" s" SELECT DISTINCT p.a"
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:4'},'y':{'type':'uri','value':'urn:test:4'}},{'x':{'type':'uri','value':'urn:test:50'},'y':{'type':'uri','value':'urn:test:50'}},{'x':{'type':'uri','value':'urn:test:50'},'y':{'type':'uri','value':'urn:test:51'}},{'x':{'type':'uri','value':'urn:test:50'},'y':{'type':'uri','value':'urn:test:52'}},{'x':{'type':'uri','value':'urn:test:51'},'y':{'type':'uri','value':'urn:test:50'}},{'x':{'type':'uri','value':'urn:test:51'},'y':{'type':'uri','value':'urn:test:51'}},{'x':{'type':'uri','value':'urn:test:51'},'y':{'type':'uri','value':'urn:test:52'}},{'x':{'type':'uri','value':'urn:test:52'},'y':{'type':'uri','value':'urn:test:50'}},{'x':{'type':'uri','value':'urn:test:52'},'y':{'type':'uri','value':'urn:test:51'}},{'x':{'type':'uri','value':'urn:test:52'},'y':{'type':'uri','value':'urn:test:52'}}]}}"
   ALONE
   s" SELECT ?x WHERE { t:50 (t:25/t:25)+ ?x }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:52'}},{'x':{'type':'uri','value':'urn:test:51'}},{'x':{'type':'uri','value':'urn:test:50'}}]}}"
   EXPECT
   \ A walk of a walk: written once, however deep.
   s" SELECT ?x WHERE { t:50 ((((((((((((((((t:25+)+)+)+)+)+)+)+)+)+)+)+)+)+)+)+) ?x }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:51'}},{'x':{'type':'uri','value':'urn:test:52'}},{'x':{'type':'uri','value':'urn:test:50'}}]}}"
   EXPECT
   s" SELECT ?x WHERE { t:50 ((((((((((((((((((((((((((((((((((((((((((((((((((((((((((((((((t:25)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)* ?x }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:50'}},{'x':{'type':'uri','value':'urn:test:51'}},{'x':{'type':'uri','value':'urn:test:52'}}]}}"
   EXPECT
   s" SELECT ?x WHERE { t:60 ((((((((((((((((((((((((((((((((((((((((((((((((((((((((((((((((!t:25)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)* ?x }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:60'}},{'x':{'type':'uri','value':'urn:test:61'}},{'x':{'type':'uri','value':'urn:test:62'}}]}}"
   EXPECT
   s" SELECT ?x WHERE { t:60 ^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|^(t:26|t:26)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)* ?x }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:60'}},{'x':{'type':'uri','value':'urn:test:61'}},{'x':{'type':'uri','value':'urn:test:62'}}]}}"
   EXPECT
   s" SELECT ?x WHERE { t:50 (t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|(t:26|t:25*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)*)* ?x }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:50'}},{'x':{'type':'uri','value':'urn:test:51'}},{'x':{'type':'uri','value':'urn:test:52'}}]}}"
   EXPECT
   s" SELECT ?x ?y WHERE { ?x (t:26/t:26?)+ ?y }"
   s" SELECT p.a AS k,p.b AS e" s" SELECT DISTINCT p.a"
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:60'},'y':{'type':'uri','value':'urn:test:61'}},{'x':{'type':'uri','value':'urn:test:60'},'y':{'type':'uri','value':'urn:test:62'}},{'x':{'type':'uri','value':'urn:test:61'},'y':{'type':'uri','value':'urn:test:62'}}]}}"
   ALONE
   s" SELECT ?x WHERE { ?m t:26 t:62 . ?m ^(t:26|t:26*)+ ?x }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:61'}},{'x':{'type':'uri','value':'urn:test:60'}}]}}"
   EXPECT
   \ t:99 is in no triple: a + that can take no step answers it.
   s" SELECT ?x WHERE { t:99 (t:25?)+ ?x }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:99'}}]}}"
   EXPECT
   s" SELECT ?x WHERE { t:99 (t:26|t:25?)+ ?x }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:99'}}]}}"
   EXPECT
   s" SELECT ?x WHERE { t:99 (^(t:26|t:25?))+ ?x }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:99'}}]}}"
   EXPECT
   s" SELECT ?x WHERE { t:99 (t:25?/t:26?)+ ?x }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:99'}}]}}"
   EXPECT
   \ The walk starts from the ?m the triple before it binds.
   s" SELECT ?m ?y WHERE { t:60 t:26 ?m . ?m t:26* ?y }"
   s" {'head':{'vars':['m','y']},'results':{'bindings':[{'m':{'type':'uri','value':'urn:test:61'},'y':{'type':'uri','value':'urn:test:61'}},{'m':{'type':'uri','value':'urn:test:61'},'y':{'type':'uri','value':'urn:test:62'}}]}}"
   EXPECT
   s" SELECT ?m ?y WHERE { t:60 t:26 ?m { ?m t:26* ?y } }"
   s" SELECT ?m ?y WHERE { t:60 t:26 ?m . ?m t:26* ?y }"
   s" {'head':{'vars':['m','y']},'results':{'bindings':[{'m':{'type':'uri','value':'urn:test:61'},'y':{'type':'uri','value':'urn:test:61'}},{'m':{'type':'uri','value':'urn:test:61'},'y':{'type':'uri','value':'urn:test:62'}}]}}"
   ALIKE
   \ Under a DISTINCT that reads only its far end, the walk carries no seed.
   s" SELECT DISTINCT ?z WHERE { ?a t:26 ?m . ?m t:26+ ?z }" s" w.k"
   s" {'head':{'vars':['z']},'results':{'bindings':[{'z':{'type':'uri','value':'urn:test:62'}}]}}"
   WITHOUT
   s" SELECT DISTINCT ?z WHERE { ?a t:26 ?m . ?m t:26* ?z }" s" w.k"
   s" {'head':{'vars':['z']},'results':{'bindings':[{'z':{'type':'uri','value':'urn:test:61'}},{'z':{'type':'uri','value':'urn:test:62'}}]}}"
   WITHOUT
   \ A walk folds before the patterns only its far end connects to its seed,
   \ and before a pattern nothing connects, and a FILTER may read both sides.
   s" SELECT ?m ?y WHERE { ?z t:31 ?y . ?o rdfs:label ?m . ?s a t:10 . ?s t:21* ?o }"
   s" {'head':{'vars':['m','y']},'results':{'bindings':[{'m':{'type':'literal','value':'Lathe'},'y':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'m':{'type':'literal','value':'Mill'},'y':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'m':{'type':'literal','value':'Mill'},'y':{'type':'literal','value':'2','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   EXPECT
   s" SELECT ?n ?c ?m WHERE { ?c rdfs:label ?m . ?b a ?k . ?a rdfs:label ?n . ?b t:21+ ?c . ?a t:20+ ?b }"
   s" {'head':{'vars':['n','c','m']},'results':{'bindings':[{'n':{'type':'literal','value':'Spindle'},'c':{'type':'uri','value':'urn:test:2'},'m':{'type':'literal','value':'Mill'}}]}}"
   EXPECT
   s" SELECT ?o WHERE { ?s ?p ?l . ?s t:21+ ?o . ?o rdfs:label ?m FILTER(?l < ?m) }"
   s" {'head':{'vars':['o']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:2'}}]}}"
   EXPECT
   s" SELECT ?x ?s WHERE { ?x a t:10 . ?s t:20+ ?x . ?s a t:11 }"
   s" {'head':{'vars':['x','s']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'},'s':{'type':'uri','value':'urn:test:3'}},{'x':{'type':'uri','value':'urn:test:1'},'s':{'type':'uri','value':'urn:test:5'}},{'x':{'type':'uri','value':'urn:test:2'},'s':{'type':'uri','value':'urn:test:4'}}]}}"
   EXPECT
   \ A walk of a GRAPH's group steps in that graph, from the solutions of
   \ the group the GRAPH is in.
   s" SELECT ?x ?y WHERE { t:3 t:20 ?x GRAPH t:7 { ?x t:23+ ?y } }"
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'},'y':{'type':'uri','value':'urn:test:7'}}]}}"
   EXPECT
   s" SELECT ?x ?y WHERE { t:3 t:20 ?x GRAPH t:7 { ?x t:23* ?y } }"
   s"  WHERE (EXISTS (SELECT 1"
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'},'y':{'type':'uri','value':'urn:test:1'}},{'x':{'type':'uri','value':'urn:test:1'},'y':{'type':'uri','value':'urn:test:7'}}]}}"
   HOLDS
   \ A zero-length path from a seed the group binds answers it only when
   \ it is a node of the active graph: t:999 is in no triple.
   s" SELECT ?v WHERE { VALUES ?v { t:1 t:999 } ?v t:25? ?v }"
   s" {'head':{'vars':['v']},'results':{'bindings':[{'v':{'type':'uri','value':'urn:test:1'}}]}}"
   EXPECT
   \ So does one a FILTER pins the seed to.
   s" SELECT * WHERE { VALUES ?z { t:999 } ?v t:25* ?z FILTER(?v = t:999) }"
   s" {'head':{'vars':['z','v']},'results':{'bindings':[]}}"
   EXPECT
   s" SELECT * WHERE { VALUES ?z { t:999 } ?v t:25? ?z FILTER(?v = t:999) }"
   s" {'head':{'vars':['z','v']},'results':{'bindings':[]}}"
   EXPECT
   \ A walk from a VALUES' variable keeps the VALUES' table, though a
   \ triple reads the variable at one slot.
   s" SELECT ?y WHERE { VALUES ?s { t:3 } ?s t:30 12 . ?s t:25* ?y }"
   s" FROM (VALUES"
   s" {'head':{'vars':['y']},'results':{'bindings':[{'y':{'type':'uri','value':'urn:test:3'}}]}}"
   HOLDS
   \ So does one in a nested joined group.
   s" SELECT ?y WHERE { VALUES ?s { t:3 } ?s t:30 12 { ?s t:25* ?y } }"
   s" FROM (VALUES"
   s" {'head':{'vars':['y']},'results':{'bindings':[{'y':{'type':'uri','value':'urn:test:3'}}]}}"
   HOLDS
   \ So does one beside the joined group the VALUES is in: before it,
   \ after it or in a sibling group.
   s" SELECT ?y WHERE { ?s t:25* ?y { VALUES ?s { t:3 } ?s t:30 12 } }"
   s" FROM (VALUES"
   s" {'head':{'vars':['y']},'results':{'bindings':[{'y':{'type':'uri','value':'urn:test:3'}}]}}"
   HOLDS
   s" SELECT ?y WHERE { { VALUES ?s { t:3 } ?s t:30 12 } ?s t:25* ?y }"
   s" FROM (VALUES"
   s" {'head':{'vars':['y']},'results':{'bindings':[{'y':{'type':'uri','value':'urn:test:3'}}]}}"
   HOLDS
   s" SELECT ?y WHERE { { VALUES ?s { t:3 } ?s t:30 12 } { ?s t:25* ?y } }"
   s" FROM (VALUES"
   s" {'head':{'vars':['y']},'results':{'bindings':[{'y':{'type':'uri','value':'urn:test:3'}}]}}"
   HOLDS
   \ Neither a predicate position nor an OPTIONAL's subject proves its
   \ variable a node: t:25 is in no triple's subject or object.
   s" SELECT ?p WHERE { t:50 ?p t:51 OPTIONAL { ?p t:20 ?o } ?p t:25? ?p }"
   s" {'head':{'vars':['p']},'results':{'bindings':[]}}"
   EXPECT
   \ With neither end bound, each of the default graph's 42 nodes, the
   \ labels and numbers included, answers itself once; the cycle adds 6.
   s" SELECT (COUNT(*) AS ?n) WHERE { ?x t:25* ?y }"
   s" {'head':{'vars':['n']},'results':{'bindings':[{'n':{'type':'literal','value':'48','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   EXPECT
   \ From neither end bound, the first steps are all the pairs, and each
   \ node answers itself once beside them: the self loop's and the cycle's too.
   s" SELECT ?x ?y WHERE { ?x (t:22|t:25)* ?y FILTER(?x IN (t:4, t:50)) }"
   s" SELECT p.a AS k,p.b AS e" s"  UNION SELECT k,k"
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:4'},'y':{'type':'uri','value':'urn:test:4'}},{'x':{'type':'uri','value':'urn:test:50'},'y':{'type':'uri','value':'urn:test:50'}},{'x':{'type':'uri','value':'urn:test:50'},'y':{'type':'uri','value':'urn:test:51'}},{'x':{'type':'uri','value':'urn:test:50'},'y':{'type':'uri','value':'urn:test:52'}}]}}"
   ALONE
   \ The nodes of urn:test:7, where no t:25 triple is.
   s" SELECT ?x ?y WHERE { GRAPH t:7 { ?x t:25* ?y } }"
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'},'y':{'type':'uri','value':'urn:test:1'}},{'x':{'type':'uri','value':'urn:test:2'},'y':{'type':'uri','value':'urn:test:2'}},{'x':{'type':'uri','value':'urn:test:7'},'y':{'type':'uri','value':'urn:test:7'}},{'x':{'type':'uri','value':'urn:test:8'},'y':{'type':'uri','value':'urn:test:8'}}]}}"
   EXPECT
   \ Under GRAPH ?g a walk steps in each named graph; its zero-length
   \ path answers the seed in every one.
   s" SELECT ?g ?y WHERE { GRAPH ?g { t:1 t:23* ?y } }"
   s" {'head':{'vars':['g','y']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:notes'},'y':{'type':'uri','value':'urn:test:1'}},{'g':{'type':'uri','value':'urn:test:7'},'y':{'type':'uri','value':'urn:test:1'}},{'g':{'type':'uri','value':'urn:test:7'},'y':{'type':'uri','value':'urn:test:7'}}]}}"
   EXPECT
   s" SELECT ?g ?x ?y WHERE { GRAPH ?g { ?x t:23+ ?y } }"
   s" {'head':{'vars':['g','x','y']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:7'},'x':{'type':'uri','value':'urn:test:1'},'y':{'type':'uri','value':'urn:test:7'}},{'g':{'type':'uri','value':'urn:test:7'},'x':{'type':'uri','value':'urn:test:2'},'y':{'type':'uri','value':'urn:test:8'}}]}}"
   EXPECT
   \ Inside EXISTS the outer ?x seeds the walk, or meets its far end.
   s" SELECT ?x WHERE { ?x t:26 ?y FILTER EXISTS { ?x t:26+ t:61 } }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:60'}}]}}"
   EXPECT
   s" SELECT ?x WHERE { ?x t:26 ?y FILTER EXISTS { t:60 t:26+ ?x } }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:61'}}]}}"
   EXPECT
   \ Met only at the walk's far end, the EXISTS is answered once, by a join.
   s" SELECT ?x WHERE { ?x t:26 ?y FILTER EXISTS { ?y t:26+ t:62 } }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:60'}}]}}"
   EXPECT
   s" SELECT ?x WHERE { ?x t:26 ?y FILTER NOT EXISTS { ?y t:26+ t:62 } }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:61'}}]}}"
   EXPECT
   s" SELECT ?x WHERE { ?x t:26 ?y FILTER(EXISTS { ?y t:26+ t:62 } || ?x = t:61) }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:60'}},{'x':{'type':'uri','value':'urn:test:61'}}]}}"
   EXPECT
   \ The EXISTS's walk equals the outer one: both read its CTEs, written once.
   s" SELECT ?x WHERE { t:60 t:26+ ?x FILTER EXISTS { t:60 t:26+ ?x } }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:61'}},{'x':{'type':'uri','value':'urn:test:62'}}]}}"
   EXPECT
   \ The outer ?y seeds a walk whose steps hold a walk; from t:62 no step leads.
   s" SELECT ?x ?y WHERE { ?x t:26 ?y FILTER EXISTS { ?y (t:26/t:26*)+ ?z FILTER(BOUND(?z)) } }"
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:60'},'y':{'type':'uri','value':'urn:test:61'}}]}}"
   EXPECT
   \ Each ?m an outer ?x reaches seeds a walk of its own.
   s" SELECT ?x WHERE { ?x t:26 ?y FILTER EXISTS { ?x t:26 ?m . ?m t:26+ ?z FILTER(?z != t:61) FILTER EXISTS { ?m t:26 ?w } } }"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:60'}}]}}"
   EXPECT
   \ Seeded from ?m, which nothing reads after it, the walk is spent: it
   \ carries no seed, and `*` answers each seed itself too.
   s" SELECT ?x WHERE { ?x t:26 ?y FILTER EXISTS { ?a t:26 ?m . ?m t:26+ ?z FILTER(?z = ?y) } }"
   s" w.k"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:61'}}]}}"
   WITHOUT
   s" SELECT ?x WHERE { ?x t:26 ?y FILTER EXISTS { ?a t:26 ?m . ?m t:26* ?z FILTER(?z = ?y) } }"
   s" w.k"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:60'}},{'x':{'type':'uri','value':'urn:test:61'}}]}}"
   WITHOUT
   \ t:25, in no triple's subject or object, seeds no path of length zero.
   s" SELECT ?x WHERE { ?x t:25 t:51 FILTER EXISTS { ?x ?p t:51 . ?p t:26* ?z FILTER(BOUND(?z)) } }"
   s" {'head':{'vars':['x']},'results':{'bindings':[]}}"
   EXPECT
   \ A BIND reads the end of the walk before it.
   s" SELECT ?x ?z WHERE { t:60 t:26+ ?x BIND(STR(?x) AS ?z) }"
   s" {'head':{'vars':['x','z']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:61'},'z':{'type':'literal','value':'urn:test:61'}},{'x':{'type':'uri','value':'urn:test:62'},'z':{'type':'literal','value':'urn:test:62'}}]}}"
   EXPECT
   \ A walk over typed's slot, whose columns span roots, steps by its
   \ column of the end's root.
   s" SELECT ?x WHERE { ?x t:80+ t:1 }" s" p.an = w.e" s" w.n"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:40'}}]}}"
   TYPED-ALONE
   \ Its first step from a seed of that root compares that column too.
   s" SELECT ?x ?s WHERE { ?x a t:10 . ?s t:80+ ?x }"
   s" p.an = s.k" s" sparql_test.id(p.a)"
   s" {'head':{'vars':['x','s']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'},'s':{'type':'uri','value':'urn:test:40'}}]}}"
   KIND-TYPED-ALONE
   \ So does its first step from a constant only that column may hold.
   s" SELECT ?x WHERE { ?x t:80* t:1 }"
   s" .o_kind = sparql_test.id($1)" s" p.a = s.k"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'}},{'x':{'type':'uri','value':'urn:test:40'}}]}}"
   TYPED-ALONE
   \ A seed that no `in` takes still answers itself at length zero.
   s" SELECT ?x WHERE { ?x t:80* <urn:other:1> }"
   s" .o_kind = sparql_test.id($1)" s" p.a = s.k"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:other:1'}}]}}"
   TYPED-ALONE
   \ From neither end bound, its first steps are typed's pairs, less the row
   \ whose object is NULL.
   s" SELECT ?x ?y WHERE { ?x (^t:80)+ ?y }"
   s" SELECT p.a AS k,p.b AS e" s" SELECT DISTINCT p.a"
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'},'y':{'type':'uri','value':'urn:test:40'}},{'x':{'type':'literal','value':'a'},'y':{'type':'uri','value':'urn:test:41'}},{'x':{'type':'literal','value':'0.25','datatype':'http://www.w3.org/2001/XMLSchema#decimal'},'y':{'type':'uri','value':'urn:test:42'}},{'x':{'type':'uri','value':'urn:test:10'},'y':{'type':'uri','value':'urn:test:43'}}]}}"
   TYPED-ALONE
   \ Steps a union of sources reads, each with a column of the end's root,
   \ compare those columns.
   s" SELECT ?x WHERE { ?x (t:71|t:80)+ t:1 }" s" p.an = w.e" s" w.n"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:40'}},{'x':{'type':'uri','value':'urn:test:43'}}]}}"
   FACT-TYPED-ALONE
   \ So do those of a longer alternation, however its `|` nests.
   s" SELECT ?x WHERE { ?x (t:71|t:80|t:70)+ t:1 }" s" p.an = w.e" s" w.n"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:40'}},{'x':{'type':'uri','value':'urn:test:42'}},{'x':{'type':'uri','value':'urn:test:43'}}]}}"
   FACT-TYPED-ALONE
   s" SELECT ?x WHERE { ?x (t:71|(t:80|t:70))+ t:1 }" s" p.an = w.e" s" w.n"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:40'}},{'x':{'type':'uri','value':'urn:test:42'}},{'x':{'type':'uri','value':'urn:test:43'}}]}}"
   FACT-TYPED-ALONE ;

\ The store's rdf:type source, its object keyed on kind through the set
\ kinds, its keyed fact source and typed, alone.
: KINDS-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(jsonb_set(s,'{sources}',jsonb_build_array(s#>'{sources,1}',s#>'{sources,6}',s#>'{sources,7}')),'{sources,0,o,key}','{\"col\":\"kind\",\"set\":\"kinds\"}')::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ KINDS-STORE whose fact source states `carries` rdf:type on s by s_kind and
\ on o by o_kind, and typed beside its o's `cols` by o_type.
: CARRIES-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(jsonb_set(jsonb_set(jsonb_set(jsonb_set(s,'{sources}',jsonb_build_array(s#>'{sources,1}',s#>'{sources,6}',s#>'{sources,7}')),'{sources,0,o,key}','{\"col\":\"kind\",\"set\":\"kinds\"}'),'{sources,1,s,carries}','{\"p\":{\"type\":\"uri\",\"value\":\"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"},\"key\":{\"col\":\"s_kind\",\"set\":\"kinds\"}}'),'{sources,1,o,carries}','{\"p\":{\"type\":\"uri\",\"value\":\"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"},\"key\":{\"col\":\"o_kind\",\"set\":\"kinds\"}}'),'{sources,2,o,carries}','{\"p\":{\"type\":\"uri\",\"value\":\"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"},\"key\":{\"col\":\"o_type\",\"set\":\"kinds\"}}')::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ On the second store the query answers what it answers on the first, the
\ expected document, and its statement names node n times.
: CARRIES-ANSWERS ( str n str ^texts ^texts ^ARENA:arena -- )
   {: q:str n:n w:str plain:^ carries:^ a:^ :}
   q plain a ANSWER-ON {: sql:^ doc:^ :}
   doc $ w a UNQUOTE $ a false SAME? TTRUE
   q carries a ANSWER-ON {: sql2:^ doc2:^ :}
   sql2 $ s" sparql_test.node" STR:COUNT-SUB n T=
   doc2 $ doc $ a false SAME? TTRUE ;

: TYPE-CARRIES-IN ( str n str ^ARENA:arena -- )
   {: a:^ :} a KINDS-STORE a CARRIES-STORE a CARRIES-ANSWERS ;

\ CARRIES-ANSWERS on KINDS-STORE and CARRIES-STORE.
: TYPE-CARRIES-ON ( str n str -- ) [: TYPE-CARRIES-IN ;] ARENA:WITH ;

\ KINDS-STORE's rdf:type source and its fact source in urn:test:facts.
: GRAPH-KINDS-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(jsonb_set(jsonb_set(s,'{sources}',jsonb_build_array(s#>'{sources,1}',s#>'{sources,6}')),'{sources,0,o,key}','{\"col\":\"kind\",\"set\":\"kinds\"}'),'{sources,1,graph}','{\"type\":\"uri\",\"value\":\"urn:test:facts\"}')::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ GRAPH-KINDS-STORE whose fact source states `carries` of the default graph's
\ rdf:type on s by s_kind and on o by o_kind.
: GRAPH-CARRIES-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(jsonb_set(jsonb_set(jsonb_set(jsonb_set(s,'{sources}',jsonb_build_array(s#>'{sources,1}',s#>'{sources,6}')),'{sources,0,o,key}','{\"col\":\"kind\",\"set\":\"kinds\"}'),'{sources,1,graph}','{\"type\":\"uri\",\"value\":\"urn:test:facts\"}'),'{sources,1,s,carries}','{\"p\":{\"type\":\"uri\",\"value\":\"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"},\"graph\":null,\"key\":{\"col\":\"s_kind\",\"set\":\"kinds\"}}'),'{sources,1,o,carries}','{\"p\":{\"type\":\"uri\",\"value\":\"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"},\"graph\":null,\"key\":{\"col\":\"o_kind\",\"set\":\"kinds\"}}')::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

: GRAPH-CARRIES-IN ( str n str ^ARENA:arena -- )
   {: a:^ :} a GRAPH-KINDS-STORE a GRAPH-CARRIES-STORE a CARRIES-ANSWERS ;

\ CARRIES-ANSWERS on GRAPH-KINDS-STORE and GRAPH-CARRIES-STORE.
: GRAPH-CARRIES-ON ( str n str -- ) [: GRAPH-CARRIES-IN ;] ARENA:WITH ;

\ Types and facts, whose s `carries` its own graph's type, in two graphs: t:g1
\ the node and fact tables; t:g2 t:40 of t:11 and t:1 of t:12, each t:70 t:41.
: TWO-GRAPH-KINDS-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(s,'{sources}',jsonb_build_array(k||g1,f||g1,k||g2||'{\"from\":\"(SELECT * FROM (VALUES (40::bigint,11::bigint),(1,12)) t(id,kind))\"}',f||g2||'{\"from\":\"(SELECT * FROM (VALUES (40::bigint,70::bigint,700::bigint,41::bigint,11::bigint),(1,70,700,41,12)) t(s,p,pid,o,s_kind))\"}'))::text from (select s,jsonb_set(s#>'{sources,1}','{o,key}','{\"col\":\"kind\",\"set\":\"kinds\"}') k,jsonb_set(s#>'{sources,6}','{s,carries}','{\"p\":{\"type\":\"uri\",\"value\":\"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"},\"key\":{\"col\":\"s_kind\",\"set\":\"kinds\"}}') f,'{\"graph\":{\"type\":\"uri\",\"value\":\"urn:test:g1\"}}'::jsonb g1,'{\"graph\":{\"type\":\"uri\",\"value\":\"urn:test:g2\"}}'::jsonb g2 from sparql_test.store($1::bigint) s) x"
   s" 1048576" a KEYED-STORE ;

\ A constant type on a variable a fact row carries, in a column slot or a
\ `cols`, is that row's key match; a variable type still reads node.
: TYPE-CARRIES ( -- )
   s" SELECT ?s ?o WHERE { ?s a t:12 . ?s t:70 ?o }" 0
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'o':{'type':'uri','value':'urn:test:41'}},{'s':{'type':'uri','value':'urn:test:42'},'o':{'type':'uri','value':'urn:test:43'}}]}}"
   TYPE-CARRIES-ON
   s" SELECT ?s ?o WHERE { ?o a t:12 . ?s t:70 ?o }" 0
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'o':{'type':'uri','value':'urn:test:41'}},{'s':{'type':'uri','value':'urn:test:42'},'o':{'type':'uri','value':'urn:test:43'}}]}}"
   TYPE-CARRIES-ON
   s" SELECT ?s ?o WHERE { ?s a t:11 . ?s t:70 ?o }" 0
   s" {'head':{'vars':['s','o']},'results':{'bindings':[]}}"
   TYPE-CARRIES-ON
   s" SELECT ?s ?k WHERE { ?s a ?k . ?s t:71 ?o }" 1
   s" {'head':{'vars':['s','k']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:43'},'k':{'type':'uri','value':'urn:test:12'}}]}}"
   TYPE-CARRIES-ON
   s" SELECT ?x ?o WHERE { ?x t:80 ?o . ?o a t:10 }" 0
   s" {'head':{'vars':['x','o']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:40'},'o':{'type':'uri','value':'urn:test:1'}}]}}"
   TYPE-CARRIES-ON
   s" SELECT ?x ?o WHERE { ?x t:80 ?o . ?o a t:12 }" 0
   s" {'head':{'vars':['x','o']},'results':{'bindings':[]}}"
   TYPE-CARRIES-ON
   s" SELECT ?x ?k WHERE { ?x t:80 ?o . ?o a ?k }" 1
   s" {'head':{'vars':['x','k']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:40'},'k':{'type':'uri','value':'urn:test:10'}}]}}"
   TYPE-CARRIES-ON
   \ A named graph's fact row carries the default graph's types.
   s" SELECT ?s ?o WHERE { GRAPH <urn:test:facts> { ?s t:70 ?o } ?s a t:12 . ?o a t:12 }" 0
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'o':{'type':'uri','value':'urn:test:41'}},{'s':{'type':'uri','value':'urn:test:42'},'o':{'type':'uri','value':'urn:test:43'}}]}}"
   GRAPH-CARRIES-ON
   s" SELECT ?s ?o WHERE { GRAPH <urn:test:facts> { ?s t:70 ?o } ?s a t:11 }" 0
   s" {'head':{'vars':['s','o']},'results':{'bindings':[]}}"
   GRAPH-CARRIES-ON
   \ t:g1 answers the type from its own row, t:g2 from t:g1's types alone:
   \ t:40, there of t:11, answers, and t:1, of t:12 only there, does not.
   s" SELECT ?g ?s ?o WHERE { GRAPH ?g { ?s t:70 ?o . GRAPH t:g1 { ?s a t:12 } } }"
   s" .s_kind = "
   s" {'head':{'vars':['g','s','o']},'results':{'bindings':[{'g':{'type':'uri','value':'urn:test:g1'},'s':{'type':'uri','value':'urn:test:40'},'o':{'type':'uri','value':'urn:test:41'}},{'g':{'type':'uri','value':'urn:test:g1'},'s':{'type':'uri','value':'urn:test:42'},'o':{'type':'uri','value':'urn:test:43'}},{'g':{'type':'uri','value':'urn:test:g2'},'s':{'type':'uri','value':'urn:test:40'},'o':{'type':'uri','value':'urn:test:41'}}]}}"
   [: TWO-GRAPH-KINDS-STORE ;] HOLDS-ON ;

\ A walk's node test and node table leave out a read implying another.
: NODE-READS ( -- )
   \ Equal subject reads of two sources: one EXISTS.
   s" SELECT ?v WHERE { VALUES ?v { t:1 t:999 } ?v t:91? ?v }"
   s" FROM t4 AS u WHERE u.id = " 1
   s" {'head':{'vars':['v']},'results':{'bindings':[{'v':{'type':'uri','value':'urn:test:1'}}]}}"
   SPELLED-TIMES
   \ A subject and object on one column: one EXISTS.
   s" SELECT ?v WHERE { VALUES ?v { t:601 t:603 } ?v t:91? ?v }"
   s" FROM t7 AS u WHERE u.id = " 1
   s" {'head':{'vars':['v']},'results':{'bindings':[{'v':{'type':'uri','value':'urn:test:601'}}]}}"
   SPELLED-TIMES
   \ A node read testing no column absorbs the label read.
   s" SELECT ?v WHERE { VALUES ?v { t:1 t:5 t:999 } ?v t:91? ?v }"
   s\" FROM \"sparql_test\".node AS u WHERE u.id = " s" .label IS NOT NULL"
   s" {'head':{'vars':['v']},'results':{'bindings':[{'v':{'type':'uri','value':'urn:test:1'}},{'v':{'type':'uri','value':'urn:test:5'}}]}}"
   SPELLED-ALONE
   \ One column under a part and under its root: one EXISTS.
   s" SELECT ?v WHERE { VALUES ?v { t:7 t:999 } ?v t:91? ?v }"
   s" FROM t7 AS u WHERE u.id = " 1
   s" {'head':{'vars':['v']},'results':{'bindings':[{'v':{'type':'uri','value':'urn:test:7'}}]}}"
   SPELLED-TIMES
   \ An equal read of another graph absorbs none of o'k's: t:1 stays.
   s" SELECT ?v WHERE { VALUES ?v { t:1 t:999 } GRAPH <urn:test:o'k> { ?v t:91? ?v } }"
   s" FROM t3 AS u WHERE u.id = " 1
   s" {'head':{'vars':['v']},'results':{'bindings':[{'v':{'type':'uri','value':'urn:test:1'}}]}}"
   SPELLED-TIMES
   \ 30 nodes, one t:91 step: 13 node branches for 24 reads, the two constants
   \ over `(SELECT 1::bigint AS id)` one list; one UNION ALL more for the step.
   s" SELECT (COUNT(*) AS ?n) WHERE { ?x t:91* ?y }"
   s"  UNION ALL " 13
   s" {'head':{'vars':['n']},'results':{'bindings':[{'n':{'type':'literal','value':'31','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   SPELLED-TIMES ;

\ A table's constant objects are nodes once each, only where a row passes
\ their source's tests: t:812 is none.
: NODE-LISTS ( -- )
   s" SELECT ?x ?y WHERE { ?x t:98? ?y }"
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:801'},'y':{'type':'uri','value':'urn:test:801'}},{'x':{'type':'uri','value':'urn:test:802'},'y':{'type':'uri','value':'urn:test:802'}},{'x':{'type':'uri','value':'urn:test:810'},'y':{'type':'uri','value':'urn:test:810'}},{'x':{'type':'uri','value':'urn:test:811'},'y':{'type':'uri','value':'urn:test:811'}},{'x':{'type':'uri','value':'urn:test:801'},'y':{'type':'uri','value':'urn:test:810'}},{'x':{'type':'uri','value':'urn:test:801'},'y':{'type':'uri','value':'urn:test:811'}},{'x':{'type':'uri','value':'urn:test:802'},'y':{'type':'uri','value':'urn:test:810'}},{'x':{'type':'uri','value':'urn:test:802'},'y':{'type':'uri','value':'urn:test:811'}}]}}"
   LISTED
   s" SELECT ?x ?y WHERE { ?x t:98* ?y }"
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:801'},'y':{'type':'uri','value':'urn:test:801'}},{'x':{'type':'uri','value':'urn:test:802'},'y':{'type':'uri','value':'urn:test:802'}},{'x':{'type':'uri','value':'urn:test:810'},'y':{'type':'uri','value':'urn:test:810'}},{'x':{'type':'uri','value':'urn:test:811'},'y':{'type':'uri','value':'urn:test:811'}},{'x':{'type':'uri','value':'urn:test:801'},'y':{'type':'uri','value':'urn:test:810'}},{'x':{'type':'uri','value':'urn:test:801'},'y':{'type':'uri','value':'urn:test:811'}},{'x':{'type':'uri','value':'urn:test:802'},'y':{'type':'uri','value':'urn:test:810'}},{'x':{'type':'uri','value':'urn:test:802'},'y':{'type':'uri','value':'urn:test:811'}}]}}"
   LISTED
   \ Seeds of a term: the VALUES'.
   s" SELECT ?v ?y WHERE { VALUES ?v { t:810 t:812 t:999 } ?v t:98? ?y }"
   s" {'head':{'vars':['v','y']},'results':{'bindings':[{'v':{'type':'uri','value':'urn:test:810'},'y':{'type':'uri','value':'urn:test:810'}}]}}"
   LISTED
   \ Seeds of a native column: t:g's subjects.
   s" SELECT ?v ?y WHERE { GRAPH t:g { ?v t:96 ?o } ?v t:98* ?y }"
   s" {'head':{'vars':['v','y']},'results':{'bindings':[{'v':{'type':'uri','value':'urn:test:810'},'y':{'type':'uri','value':'urn:test:810'}}]}}"
   LISTED ;

\ A materialized CTE writes only the columns read after it.
: CTE-COLUMNS ( -- )
   \ A rest walk's CTE drops ?p, which nothing after the walk reads, and
   \ ?l and ?m, which only the FILTER in it reads.
   s" SELECT ?o WHERE { ?s ?p ?l . ?s rdfs:label ?m . ?s t:21+ ?o FILTER(?l <= ?m) }"
   s" t8r AS (SELECT t7.v0 AS v0 FROM" s" t2.v1 AS v1"
   s" {'head':{'vars':['o']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:2'}}]}}"
   ALONE
   \ A walk from a given seed writes no k into W.
   s" SELECT ?x WHERE { t:60 t:26+ ?x }"
   s" t1w AS (SELECT p.b AS e," s" s.k AS k"
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:61'}},{'x':{'type':'uri','value':'urn:test:62'}}]}}"
   ALONE
   \ A rooted `?` over an operand holding a walk steps once from a seed of the
   \ end's root; its P writes an and no a, so ` AS a,` is only the inner walk's.
   s" SELECT ?x WHERE { ?x (t:70/t:71*/t:80)? t:1 }" {: q:str :}
   s" {'head':{'vars':['x']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'}},{'x':{'type':'uri','value':'urn:test:42'}}]}}"
   {: w:str :}
   q s" AS p ON p.an = sparql_test.id(" s" AS p ON p.a = sparql_test.id(" w
   FACT-TYPED-ALONE
   q s"  AS a," 2 w FACT-TYPED-TIMES
   \ SELECT * reads every variable.
   s" SELECT * WHERE { ?s a ?k . ?s t:21+ ?o }"
   s" t2r AS (SELECT t1.v0 AS v0, t1.v1 AS v1 FROM"
   s" {'head':{'vars':['s','k','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'k':{'type':'uri','value':'urn:test:10'},'o':{'type':'uri','value':'urn:test:2'}}]}}"
   HOLDS
   \ So does COUNT(DISTINCT *).
   s" SELECT (COUNT(DISTINCT *) AS ?n) WHERE { ?s a ?k . ?s t:21+ ?o }"
   s" t2r AS (SELECT t1.v0 AS v0, t1.v1 AS v1 FROM"
   s" {'head':{'vars':['n']},'results':{'bindings':[{'n':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   HOLDS
   \ ASK reads only its GROUP BY, HAVING and trailing VALUES.
   s" ASK { ?s a ?k . ?s t:21+ ?o }"
   s" t2r AS (SELECT t1.v0 AS v0 FROM" s" t1.v1 AS v1"
   s" {'head':{},'boolean':true}"
   ALONE
   s" ASK { ?s a ?k . ?s t:21+ ?o } VALUES ?k { t:11 }"
   s" t2r AS (SELECT t1.v0 AS v0, t1.v1 AS v1 FROM"
   s" {'head':{},'boolean':false}"
   HOLDS
   \ A subquery's ?k, which it does not project, is not the outer ?k.
   s" SELECT ?s ?k WHERE { ?s a ?k { SELECT ?s WHERE { ?s a ?k . ?s t:21+ ?o } } }"
   s" t3r AS (SELECT t2.v2 AS v2 FROM" s" t2.v3 AS v3"
   s" {'head':{'vars':['s','k']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'},'k':{'type':'uri','value':'urn:test:10'}}]}}"
   ALONE
   \ A DISTINCT subquery reads every name it projects; its FILTER names ?o,
   \ so the walk is no one step.
   s" SELECT ?s WHERE { { SELECT DISTINCT ?s ?k WHERE { ?s a ?k . ?s t:21+ ?o FILTER(BOUND(?o)) } } }"
   s" t3r AS (SELECT t2.v0 AS v0, t2.v1 AS v1 FROM"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:1'}}]}}"
   HOLDS
   \ A MINUS after the walk reads the variables it shares.
   s" SELECT ?o WHERE { ?s a ?k . ?s t:21+ ?o MINUS { ?k rdfs:label 'Machine' } }"
   s" t2r AS (SELECT t1.v0 AS v0, t1.v1 AS v1 FROM"
   s" {'head':{'vars':['o']},'results':{'bindings':[]}}"
   HOLDS
   \ One before it reads nothing after it.
   s" SELECT ?o WHERE { ?s a ?k MINUS { ?k rdfs:label 'Part' } ?s t:21+ ?o }"
   s" t3r AS (SELECT t1.v0 AS v0 FROM" s" t1.v1 AS v1"
   s" {'head':{'vars':['o']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:2'}}]}}"
   ALONE
   \ A later group's FILTER reads its own ?k, not the outer one.
   s" SELECT ?o WHERE { { ?s a ?k . ?s t:21+ ?o FILTER(true) } { ?o rdfs:label ?m FILTER(!BOUND(?k)) } }"
   s" t3r AS (SELECT t2.v2 AS v2 FROM" s" t1.v1 AS v1"
   s" {'head':{'vars':['o']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:2'}}]}}"
   ALONE
   \ A later OPTIONAL's FILTER reads the outer ?k.
   s" SELECT ?o ?m WHERE { { ?s a ?k . ?s t:21+ ?o FILTER(true) } OPTIONAL { ?o rdfs:label ?m FILTER(?k = t:10) } }"
   s" t2r AS (SELECT t1.v0 AS v0, t1.v1 AS v1 FROM"
   s" {'head':{'vars':['o','m']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:2'},'m':{'type':'literal','value':'Mill'}}]}}"
   HOLDS
   \ A path union's branch walks after a step: it keeps the step's fresh
   \ `/` variable and drops ?s, which nothing reads.
   s" SELECT ?o WHERE { ?s (t:22|t:20/t:21+) ?o }"
   s" t2r AS (SELECT t1.v2 AS v2 FROM" s" t1.v0 AS v0"
   s" {'head':{'vars':['o']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:4'}},{'o':{'type':'uri','value':'urn:test:2'}},{'o':{'type':'uri','value':'urn:test:2'}}]}}"
   ALONE
   \ GRAPH ?g reads the ?g its group binds.
   s" SELECT ?x ?y WHERE { GRAPH ?g { ?x t:23 ?g . ?x t:23+ ?y } }"
   s" t2r AS (SELECT t1.s AS v0, t1.o AS v1 FROM"
   s" {'head':{'vars':['x','y']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'},'y':{'type':'uri','value':'urn:test:7'}}]}}"
   HOLDS
   \ A union joined branch by branch: c keeps ?c, which only a branch's
   \ meeting reads, and m drops it.
   s" SELECT ?s ?w ?l WHERE { ?s t:20 ?c OPTIONAL { { ?s t:30 ?w } UNION { ?c rdfs:label ?l } } }"
   s" t2 AS MATERIALIZED (SELECT t1.v0 AS v0, t1.v1 AS v1, row_number() OVER () AS rn FROM"
   s" t6.v1 AS v1"
   s" {'head':{'vars':['s','w','l']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'w':{'type':'literal','value':'12','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:3'},'l':{'type':'literal','value':'Lathe'}},{'s':{'type':'uri','value':'urn:test:4'},'w':{'type':'literal','value':'0.25','datatype':'http://www.w3.org/2001/XMLSchema#decimal'}},{'s':{'type':'uri','value':'urn:test:4'},'l':{'type':'literal','value':'Mill'}},{'s':{'type':'uri','value':'urn:test:5'},'l':{'type':'literal','value':'Lathe'}}]}}"
   ALONE
   \ c's rows carry the FILTER on the ?c they bind.
   s" SELECT ?s ?w ?m WHERE { ?s t:20 ?c OPTIONAL { { ?s t:30 ?w } UNION { ?c rdfs:label ?m } } FILTER(?c IN (t:1, t:10)) }"
   s" row_number() OVER ()" s" t1.o IN (sparql_test.id(" s"  AS MATERIALIZED ("
   s" {'head':{'vars':['s','w','m']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'w':{'type':'literal','value':'12','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:3'},'m':{'type':'literal','value':'Lathe'}},{'s':{'type':'uri','value':'urn:test:5'},'m':{'type':'literal','value':'Lathe'}}]}}"
   BETWEEN
   \ An evaluated BIND's CTE drops ?o, which nothing after it reads.
   s" SELECT ?s ?r WHERE { ?s t:20 ?o BIND(IF(RAND() < 2, 1, 0) AS ?r) }"
   s" WITH t2 AS MATERIALIZED (SELECT t1.v0 AS v0, (CASE" s" t1.v1 AS v1"
   s" {'head':{'vars':['s','r']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'r':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:4'},'r':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:5'},'r':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   ALONE
   \ One whose variable nothing reads writes no CTE.
   s" SELECT ?s WHERE { ?s t:20 ?o BIND(RAND() AS ?r) }"
   s" MATERIALIZED"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}},{'s':{'type':'uri','value':'urn:test:4'}},{'s':{'type':'uri','value':'urn:test:5'}}]}}"
   WITHOUT
   \ Inside an EXISTS, the outer ?w meets the BIND's: its CTE keeps ?w
   \ alone.
   s" SELECT ?s WHERE { ?s t:30 ?w FILTER EXISTS { ?s a ?k BIND(IF(RAND() < 2, 12, 0) AS ?w) } }"
   s" AS MATERIALIZED (SELECT (CASE" s" END) AS v1, "
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'}}]}}"
   ALONE
   \ A union's first branch drops ?z, which nothing after it reads; the
   \ second, whose FILTER reads it and the walk's end, keeps it.
   s" SELECT ?o WHERE { { ?s a ?z . ?s t:21+ ?o } UNION { ?s a ?z . ?s t:21+ ?o FILTER(?z != ?o) } }"
   s" t7r AS (SELECT t6.v0 AS v0, t6.v1 AS v1 FROM" s" t1.v1 AS v1"
   s" {'head':{'vars':['o']},'results':{'bindings':[{'o':{'type':'uri','value':'urn:test:2'}},{'o':{'type':'uri','value':'urn:test:2'}}]}}"
   ALONE
   \ A SELECT expression's CTE drops ?o, which nothing after it reads.
   s" SELECT ?s (IF(RAND() < 2, 1, 0) AS ?r) WHERE { ?s t:20 ?o }"
   s" WITH t2 AS MATERIALIZED (SELECT t1.v0 AS v0, (CASE" s" t1.v1 AS v1"
   s" {'head':{'vars':['s','r']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:3'},'r':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:4'},'r':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}},{'s':{'type':'uri','value':'urn:test:5'},'r':{'type':'literal','value':'1','datatype':'http://www.w3.org/2001/XMLSchema#integer'}}]}}"
   ALONE ;

0 constant P-TRIPLE
1 constant P-FILTER
2 constant P-OPTIONAL
3 constant P-UNION
4 constant P-NESTED

\ Terms index TERMS: 0-2 node variables, 3-9 node IRIs, then the label and
\ weight variables, four labels and four numbers.
10 constant LABEL-VAR
11 constant WEIGHT-VAR
12 constant LABELS
16 constant NUMBERS

: TERMS ( -- str )
   s" ?a ?b ?c t:1 t:2 t:3 t:4 t:5 t:10 t:11 ?l ?w 'Lathe' 'Mill' 'Spindle' 'Bolt' 1 12 100 1000" ;

: VERBS ( -- str ) s" t:20 t:21 a rdfs:label t:30 t:80" ;
6 constant VERB-COUNT
3 constant LABEL-VERB
4 constant WEIGHT-VERB

: OPS ( -- str ) s" = != < >" ;

: CODE+ ( n ^VEC:vector<n> -- ) VEC:PUSH ! ;

: DRAW-NODE ( -- n )
   3 PROP:RND% 2 < if 3 PROP:RND% exit then
   7 PROP:RND% 3 + ;

: LABEL-OBJECT ( -- n )
   2 PROP:RND% 0= if LABEL-VAR exit then 4 PROP:RND% LABELS + ;

: WEIGHT-OBJECT ( -- n )
   2 PROP:RND% 0= if WEIGHT-VAR exit then 4 PROP:RND% NUMBERS + ;

\ The object of the verb: a label of rdfs:label, a number of t:30, else
\ a node.
: DRAW-OBJECT ( n -- n )
   {: verb:n :}
   verb LABEL-VERB = if LABEL-OBJECT exit then
   verb WEIGHT-VERB = if WEIGHT-OBJECT exit then
   DRAW-NODE ;

\ A verb code is p + 8q + 64form over VERBS' p and q: form 0 is p, the
\ others the paths p+, p*, p/q, ^p and p|q.
1 constant V-PLUS
2 constant V-STAR
3 constant V-SEQ
4 constant V-INVERSE
5 constant V-ALT

: CODE-P ( n -- n ) 8 mod ;
: CODE-Q ( n -- n ) 8 / 8 mod ;
: CODE-FORM ( n -- n ) 64 / ;

\ A path: + and * walk t:20 or t:21, p/q starts on a node's verb.
: DRAW-PATH ( -- n )
   5 PROP:RND% 1+ {: form:n :}
   form V-SEQ > if VERB-COUNT else form V-SEQ = if 3 else 2 then then
   PROP:RND%  VERB-COUNT PROP:RND% 8 * +  form 64 * + ;

: DRAW-VERB ( -- n )
   3 PROP:RND% 2 < if VERB-COUNT PROP:RND% exit then DRAW-PATH ;

\ The verb a drawn object suits: q of p/q, else p.
: LAST-VERB ( n -- n )
   dup CODE-FORM V-SEQ = if CODE-Q else CODE-P then ;

\ The variables triples drawn before bind in the group being drawn and the
\ groups enclosing it, a bit per term.
variable BOUND

: BOUND? ( n n -- bool ) rshift 1 and 0<> ;

\ Marks the term bound when it is a variable.
: BOUND+ ( n -- )
   {: t:n :}
   t 3 <  t LABEL-VAR =  or  t WEIGHT-VAR =  or if
      BOUND @  1 t lshift  or BOUND !
   then ;

\ The store's triples whose verb is in VERBS and whose ends are in TERMS,
\ as their indices; LOAD-FACTS fills it before a property draws.
STRUCTURE fact DERIVE addr
   FIELD verb n FIELD subject n FIELD object n
;STRUCTURE
64 constant FACT-CAP
FACT-CAP TYPED-BUFFER FACTS fact
variable FACT-COUNT

: END-OF ( n -- n )
   {: t:n :}
   3 PROP:RND% 0= if t exit then
   t LABELS < if 3 PROP:RND% exit then
   t NUMBERS < if LABEL-VAR else WEIGHT-VAR then ;

\ A triple of the store: its verb and an end of each.
: FACT-TRIPLE ( -- n n n )
   FACT-COUNT @ PROP:RND% FACTS {: f:^ :}
   f FACT-VERB @  f FACT-SUBJECT @ END-OF  f FACT-OBJECT @ END-OF ;

\ Of ^p the subject is p's object and the object a node.
: DRAW-ENDS ( n -- n n )
   {: verb:n :}
   verb CODE-FORM V-INVERSE = if
      verb CODE-P DRAW-OBJECT  DRAW-NODE exit
   then DRAW-NODE  verb LAST-VERB DRAW-OBJECT ;

: DRAW-TRIPLE ( ^VEC:vector<n> -- )
   {: q:^ :}
   DRAW-VERB {: verb:n :}
   verb CODE-FORM 0= if 3 PROP:RND% 2 < else false then
   if FACT-TRIPLE else verb dup DRAW-ENDS then {: v:n s:n o:n :}
   P-TRIPLE q CODE+  v q CODE+  s q CODE+  o q CODE+
   s BOUND+  o BOUND+ ;

\ A comparison of the variable: a weight with a number, a label with a
\ label, a node variable with a node.
: TEST-OF ( ^VEC:vector<n> n -- )
   {: q:^ v:n :}
   v WEIGHT-VAR = if
      4 PROP:RND% q CODE+  v q CODE+
      4 PROP:RND% NUMBERS + q CODE+ exit
   then
   4 PROP:RND% 0<> if 1 else 0 then q CODE+  v q CODE+
   v LABEL-VAR = if 4 PROP:RND% LABELS + else DRAW-NODE then q CODE+ ;

: DRAW-TEST ( ^VEC:vector<n> -- )
   {: q:^ :}
   3 PROP:RND% {: kind:n :}
   kind 1 = if WEIGHT-VAR else
      kind 2 = if LABEL-VAR else 3 PROP:RND% then
   then {: v:n :}  q v TEST-OF ;

\ How many variables the set holds; their terms are below LABELS.
: BOUND-COUNT ( n -- n )
   {: set:n :}
   0 LABELS 0 ?do set i BOUND? if 1+ then loop ;

\ The kth variable the set holds, for k below their count.
: BOUND-AT ( n n -- n )
   {: set:n k:n :}
   k LABELS 0 ?do
      set i BOUND? if dup 0= if drop i unloop exit then 1- then
   loop ;

\ A comparison of one of the variables BOUND holds.
: BOUND-TEST ( ^VEC:vector<n> -- )
   {: q:^ :}
   BOUND @ {: set:n :}
   set  set BOUND-COUNT PROP:RND%  BOUND-AT {: v:n :}  q v TEST-OF ;

\ A FILTER of at most three comparisons the quotation draws.
: FILTER-OF ( ^VEC:vector<n> [ ^VEC:vector<n> -- ] -- )
   {: q:^ test :}
   P-FILTER q CODE+  q VEC:COUNT {: at:n :}  0 q CODE+
   0 begin
      q test execute 1+
      dup 3 < if 2 PROP:RND% 0<> else false then
   0= until
   q at VEC:AT ! ;

\ A group's FILTER: for three draws in four, when BOUND holds a variable,
\ each comparison's left side is one BOUND holds.
: GROUP-FILTER ( ^VEC:vector<n> -- )
   {: q:^ :}
   BOUND @ 0<> if 4 PROP:RND% 0<> else false then
   if q [: BOUND-TEST ;] FILTER-OF exit then
   q [: DRAW-TEST ;] FILTER-OF ;

\ The parts a query may still draw; past them each group ends at its first
\ part, a triple, so a draw stays within the compiler's size limit.
variable PARTS-LEFT

\ A draw of 3 or more, less two, is the kind, so P-FILTER to P-NESTED keep
\ their order; at depth 4 only a triple or a FILTER.
: PART-KIND ( n -- n )
   PARTS-LEFT @ 1 < if drop P-TRIPLE exit then
   4 < if 7 else 4 then PROP:RND%
   dup 3 < if drop P-TRIPLE exit then 2 - ;

\ A nested group of one to three triples and a FILTER drawn over the
\ variables bound before it, which are out of its scope.
: DRAW-NESTED ( ^VEC:vector<n> -- )
   {: q:^ :}
   BOUND @ {: outer:n :}
   P-NESTED q CODE+  3 PROP:RND% 1+ {: len:n :}
   len 1+ q CODE+  len 0 ?do q DRAW-TRIPLE loop
   outer BOUND !  q GROUP-FILTER
   len 1+ negate PARTS-LEFT +!  outer BOUND ! ;

\ For one draw of three, an OPTIONAL's group of one nested group.
: LONE-NESTED? ( ^VEC:vector<n> -- bool )
   {: q:^ :}
   3 PROP:RND% 0<> if false exit then
   1 q CODE+  q DRAW-NESTED  true ;

: DRAW-GROUP ( ^VEC:vector<n> n -- )
   {: q:^ depth:n :}
   BOUND @ {: outer:n :}
   q VEC:COUNT {: at:n :}  0 q CODE+
   depth 1 = if 6 else 3 then {: most:n :}
   0 begin
      depth PART-KIND {: part:n :}
      dup 0= part P-FILTER = and if P-TRIPLE else part then {: kind:n :}
      kind P-TRIPLE = if q DRAW-TRIPLE then
      kind P-FILTER = if q GROUP-FILTER then
      kind P-OPTIONAL = if
         P-OPTIONAL q CODE+
         q LONE-NESTED? 0= if q depth 1+ RECURSE then
      then
      kind P-NESTED = if q DRAW-NESTED then
      kind P-UNION = if
         P-UNION q CODE+  2 PROP:RND% 2 + dup q CODE+
         0 ?do q depth 1+ RECURSE loop
      then
      -1 PARTS-LEFT +!
      1+ dup most <  PARTS-LEFT @ 0 >  and
      if 3 PROP:RND% 0<> else false then
   0= until q at VEC:AT !  outer BOUND ! ;

: NTH-WORD ( str n -- str )
   {: s:str k:n :}
   0 k 0 ?do s STR:SPACE rot STR:SPLIT-NEXT drop nip loop
   s STR:SPACE rot STR:SPLIT-NEXT 2drop ;

: TERM+ ( n ^VEC:vector<u8> -- )
   {: t:n out:^ :}
   s"  " out VEC:APPEND  TERMS t NTH-WORD out VEC:APPEND ;

: VERB-NAME+ ( n ^VEC:vector<u8> -- )
   {: k:n out:^ :} VERBS k NTH-WORD out VEC:APPEND ;

\ Appends the verb or path the code names.
: VERB+ ( n ^VEC:vector<u8> -- )
   {: code:n out:^ :}
   code CODE-FORM {: form:n :}
   form V-INVERSE = if s" ^" out VEC:APPEND then
   code CODE-P out VERB-NAME+
   form V-PLUS = if s" +" out VEC:APPEND then
   form V-STAR = if s" *" out VEC:APPEND then
   form V-SEQ = if s" /" out VEC:APPEND code CODE-Q out VERB-NAME+ then
   form V-ALT = if s" |" out VEC:APPEND code CODE-Q out VERB-NAME+ then ;

\ Appends the triple whose part is at the offset.
: TRIPLE+ ( ^VEC:vector<n> n ^VEC:vector<u8> -- )
   {: q:^ at:n out:^ :}
   q at 2 + VEC:AT @ out TERM+
   s"  " out VEC:APPEND  q at 1+ VEC:AT @ out VERB+
   q at 3 + VEC:AT @ out TERM+  s"  ." out VEC:APPEND ;

\ Rewrites: a run's triples or a union's branches reordered, a run nested,
\ a FILTER split in two, an empty group joined after every part.
0 constant R-ORDER
1 constant R-SWAP
2 constant R-NEST
3 constant R-SPLIT
4 constant R-EMPTY
5 constant REWRITE-KINDS

variable SITE-KIND      \ the rewrite a rendering makes, -1 for none
variable SITE-AT        \ the index of its site among that kind's
REWRITE-KINDS TYPED-BUFFER SITE-COUNTS n

\ Whether the rendering makes the kind's rewrite; counts a site of it.
: KIND? ( n -- bool )
   {: kind:n :}
   1 kind SITE-COUNTS +!  kind SITE-KIND @ = ;

\ Whether the next site of the kind is the one to rewrite; counts it.
: SITE? ( n -- bool )
   {: kind:n :}
   kind SITE-COUNTS @ {: k:n :}  kind KIND?  k SITE-AT @ =  and ;

\ The next rendering rewrites site at of kind; it counts sites from 0.
: AIM-AT ( n n -- )
   SITE-AT ! SITE-KIND !  REWRITE-KINDS 0 ?do 0 i SITE-COUNTS ! loop ;

\ A kind with a site in the last rendering and the index of one.
: DRAW-SITE ( -- n n )
   REWRITE-KINDS PROP:RND%
   begin dup SITE-COUNTS @ 0= while 1+ REWRITE-KINDS mod repeat
   dup SITE-COUNTS @ PROP:RND% ;

\ A rotation of n places and, for three or more, a reversal that together
\ change their order.
: DRAW-ORDER ( n -- n bool )
   {: len:n :}
   len 3 < if 1 false exit then
   2 PROP:RND% 0<> {: rev:bool :}
   rev if len PROP:RND% else len 1- PROP:RND% 1+ then rev ;

\ Which of len places goes jth, rotated by d and reversed when rev.
: ORDERED-AT ( n n bool n -- n )
   {: len:n d:n rev:bool j:n :}
   rev if len 1- j - else j then d + len mod ;

\ Joins an empty group here when the rendering makes R-EMPTY's rewrite,
\ which rewrites every site and reads no site index.
: EMPTY+ ( ^VEC:vector<u8> -- )
   {: out:^ :} R-EMPTY KIND? if s"  { }" out VEC:APPEND then ;

: TRIPLES+ ( ^VEC:vector<n> n n ^VEC:vector<u8> -- )
   {: q:^ at:n len:n out:^ :}
   len 1 > if R-ORDER SITE? else false then
   if len DRAW-ORDER else 0 false then {: d:n rev:bool :}
   R-NEST SITE? {: nest:bool :}
   nest if s"  {" out VEC:APPEND then
   len 0 ?do
      len d rev i ORDERED-AT 4 * at +  q swap out TRIPLE+
      i len 1- < if out EMPTY+ then
   loop
   nest if s"  }" out VEC:APPEND then ;

\ How many of the left parts from the offset are triples in a row.
: RUN-LEN ( ^VEC:vector<n> n n -- n )
   {: q:^ at:n left:n :}
   0 begin
      dup left < if q over 4 * at + VEC:AT @ P-TRIPLE = else false then
   while 1+ repeat ;

\ Appends the run of triples at the offset; the parts left after it and
\ its end.
: RUN-PART ( ^VEC:vector<n> n n ^VEC:vector<u8> -- n n )
   {: q:^ left:n at:n out:^ :}
   q at left RUN-LEN {: len:n :}
   q at len out TRIPLES+
   left len -  at len 4 * + ;

\ Appends comparison k of the FILTER at the offset.
: TEST+ ( ^VEC:vector<n> n n ^VEC:vector<u8> -- )
   {: q:^ at:n k:n out:^ :}
   at 2 + k 3 * + {: c:n :}
   q c 1+ VEC:AT @ out TERM+
   s"  " out VEC:APPEND  OPS q c VEC:AT @ NTH-WORD out VEC:APPEND
   q c 2 + VEC:AT @ out TERM+ ;

\ Appends the FILTER at the offset; its end.
: FILTER+ ( ^VEC:vector<n> n ^VEC:vector<u8> -- n )
   {: q:^ at:n out:^ :}
   q at 1+ VEC:AT @ {: len:n :}
   len 1 > if R-SPLIT SITE? else false then
   if len 1- PROP:RND% 1+ else len then {: cut:n :}
   s"  FILTER(" out VEC:APPEND
   len 0 ?do
      i cut = if s"  ) FILTER(" out VEC:APPEND
      else i 0<> if s"  &&" out VEC:APPEND then then
      q at i out TEST+
   loop s"  )" out VEC:APPEND
   at 2 + len 3 * + ;

\ The end of the group at the offset.
: GROUP-END ( ^VEC:vector<n> n -- n )
   {: q:^ at:n :}
   at 1+  q at VEC:AT @ 0 ?do
      q over VEC:AT @ {: kind:n :}
      kind P-TRIPLE = if 4 + then
      kind P-FILTER = if q over 1+ VEC:AT @ 3 * 2 + + then
      kind P-OPTIONAL =  kind P-NESTED =  or if q swap 1+ RECURSE then
      kind P-UNION = if
         q over 1+ VEC:AT @ swap 2 + swap 0 ?do q swap RECURSE loop
      then
   loop ;

\ The offset of branch k of the union at the offset, its end for k its
\ count.
: BRANCH-AT ( ^VEC:vector<n> n n -- n )
   {: q:^ at:n k:n :}
   at 2 +  k 0 ?do q swap GROUP-END loop ;

\ Appends the group at the offset; its end.
: GROUP+ ( ^VEC:vector<n> n ^VEC:vector<u8> -- n )
   {: q:^ at:n out:^ :}
   s"  {" out VEC:APPEND
   q at VEC:AT @  at 1+
   begin over 0 > while
      q over VEC:AT @ {: kind:n :}
      kind P-TRIPLE = if q -rot out RUN-PART else
         swap 1- swap
         kind P-FILTER = if q swap out FILTER+ then
         kind P-OPTIONAL = if
            s"  OPTIONAL" out VEC:APPEND  1+ q swap out RECURSE
         then
         kind P-NESTED = if 1+ q swap out RECURSE then
         kind P-UNION = if
            q over 1+ VEC:AT @ {: ways:n :}
            ways 1 > if R-SWAP SITE? else false then
            if ways DRAW-ORDER else 0 false then {: d:n rev:bool :}
            ways 0 ?do
               i 0<> if s"  UNION" out VEC:APPEND then
               q over ways d rev i ORDERED-AT BRANCH-AT
               q swap out RECURSE drop
            loop
            q swap ways BRANCH-AT
         then
      then
      out EMPTY+
   repeat nip
   s"  }" out VEC:APPEND ;

: DRAW-SLICE ( ^VEC:vector<n> -- )
   {: q:^ :}
   3 PROP:RND% 2 < if 0 q CODE+ 0 q CODE+ exit then
   4 PROP:RND% 1+ q CODE+
   2 PROP:RND% 0= if 3 PROP:RND% 1+ else 0 then q CODE+ ;

: DIGIT+ ( n ^VEC:vector<u8> -- )
   {: k:n out:^ :} s" 0 1 2 3 4" k NTH-WORD out VEC:APPEND ;

\ Ordering by every variable makes the slice one set: ORDER BY tells apart
\ every two terms the store binds, none of them language-tagged.
: SLICE+ ( ^VEC:vector<n> ^VEC:vector<u8> -- )
   {: q:^ out:^ :}
   q 0 VEC:AT @ {: limit:n :}  q 1 VEC:AT @ {: offset:n :}
   limit 0= if exit then
   s"  ORDER BY ?a ?b ?c ?l ?w LIMIT " out VEC:APPEND  limit out DIGIT+
   offset 0= if exit then
   s"  OFFSET " out VEC:APPEND  offset out DIGIT+ ;

: QUERY+ ( ^VEC:vector<n> ^VEC:vector<u8> -- )
   {: q:^ out:^ :}
   s" SELECT ?a ?b ?c ?l ?w WHERE" out VEC:APPEND
   q 2 out GROUP+ drop  q out SLICE+ ;

\ A drawn query: its tape and, rendered with no rewrite, its text.
: DRAW-QUERY ( ^ARENA:arena -- ^VEC:vector<n> ^VEC:vector<u8> )
   {: a:^ :}
   a ARENA:ALLOCATOR 0 [type] n VEC:NEW {: q:^ :}
   16 PARTS-LEFT !  0 BOUND !  q DRAW-SLICE  q 1 DRAW-GROUP
   -1 0 AIM-AT  a TEXT-VEC {: text:^ :}  q text QUERY+
   q text ;

\ The query's document on the store, empty when it does not compile.
: DOC ( str ^ARENA:arena -- ^VEC:vector<u8> )
   {: q:str a:^ :}
   q a QUERY-SQL {: sql:^ ok:bool :}
   a TEXT-VEC {: doc:^ :}
   ok if sql $ doc RUN drop then doc ;

\ The term TERMS holds at t, an IRI, label or number, as an answer's.
: TERM-JSON ( n ^ARENA:arena -- ^VEC:vector<u8> )
   {: t:n a:^ :}
   TERMS t NTH-WORD {: w:str :}  a TEXT-VEC {: out:^ :}
   t LABELS < if
      s" {'type':'uri','value':'urn:test:" out VEC:APPEND
      w 2 w STR:LEN 2 - STR:SLICE out VEC:APPEND  s" '}" out VEC:APPEND
   else t NUMBERS < if
      s" {'type':'literal','value':" out VEC:APPEND  w out VEC:APPEND
      s" }" out VEC:APPEND
   else
      s" {'type':'literal','value':'" out VEC:APPEND  w out VEC:APPEND
      s" ','datatype':'http://www.w3.org/2001/XMLSchema#integer'}"
      out VEC:APPEND
   then then
   out $ a UNQUOTE ;

\ The index in TERMS of an answer's term, -1 when TERMS lacks it.
: TERM-INDEX ( JSON:value ^ARENA:arena -- n )
   {: v a:^ :}
   v JSON:TEXT$ {: got:str :}
   NUMBERS 4 + 3 ?do
      i LABEL-VAR <  i WEIGHT-VAR >  or if
         i a TERM-JSON $ got JSON:VALUE= if i unloop exit then
      then
   loop -1 ;

\ Keeps the binding's triple of verb k when TERMS holds both its ends.
: FACT+ ( n JSON:value ^ARENA:arena -- )
   {: k:n b a:^ :}
   b s" s" JSON:GET a TERM-INDEX {: s:n :}
   b s" o" JSON:GET a TERM-INDEX {: o:n :}
   s 0<  o 0<  or  FACT-COUNT @ FACT-CAP =  or if exit then
   FACT-COUNT @ FACTS {: f:^ :}
   k f FACT-VERB !  s f FACT-SUBJECT !  o f FACT-OBJECT !
   1 FACT-COUNT +! ;

\ Keeps the store's triples of verb k.
: VERB-FACTS ( n ^ARENA:arena -- )
   {: k:n a:^ :}
   a TEXT-VEC {: q:^ :}
   s" SELECT ?s ?o WHERE { ?s " q VEC:APPEND  k q VERB-NAME+
   s"  ?o } ORDER BY ?s ?o" q VEC:APPEND
   q $ a DOC $ JSON:PARSE s" results" JSON:GET s" bindings" JSON:GET
   [: k swap a FACT+ ;] JSON:EACH ;

: FACTS-ON ( ^ARENA:arena -- )
   {: a:^ :}
   0 FACT-COUNT !  VERB-COUNT 0 ?do i a VERB-FACTS loop ;

\ Fills FACTS from the store; the table holds them all.
: LOAD-FACTS ( -- )
   [: FACTS-ON ;] ARENA:WITH
   FACT-COUNT @ 0 >  FACT-COUNT @ FACT-CAP <  and TTRUE ;

\ A drawn query and a rewrite SPARQL's algebra says keeps its meaning
\ answer the same rows, in the same order when sliced.
: KEEPS? ( ^ARENA:arena -- bool )
   {: a:^ :}
   a DRAW-QUERY {: q:^ one:^ :}
   DRAW-SITE AIM-AT  a TEXT-VEC {: two:^ :}  q two QUERY+
   one $ PROP:NOTE  s"  / " PROP:NOTE  two $ PROP:NOTE
   one $ a DOC $  two $ a DOC $  a  q 0 VEC:AT @ 0<>  SAME? ;

: DELIMITER? ( n -- bool )
   {: c:n :}
   c [char] { =  c [char] } =  or  c [char] ( =  or  c [char] ) =  or
   c [char] ' =  or ;

: DELIMITERS ( str -- n )
   {: s:str :}
   0 s STR:LEN 0 ?do s STR:DATA i + c@ DELIMITER? if 1+ then loop ;

\ The text without its kth bracket or quote.
: UNDELIMITED ( str n ^ARENA:arena -- ^VEC:vector<u8> )
   {: s:str k:n a:^ :}
   a TEXT-VEC {: out:^ :}
   0 s STR:LEN 0 ?do
      s STR:DATA i + c@ {: c:n :}
      c DELIMITER? if
         dup k <> if c out VEC:PUSH c! then 1+
      else c out VEC:PUSH c! then
   loop drop out ;

\ t:86's objects in one `cols`: o_id under object_ok, o_name under
\ measure_ok; 42 holds o_id 1 outside its guard, 43 holds no value.
: GUARD-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(s,'{sources}',jsonb_path_query_array(s,'$.sources[0 to 1]')||'[{\"from\": \"(SELECT * FROM (VALUES (40::bigint,2::bigint,NULL::text,true,false),(42,1,''weight'',false,true),(43,2,''x'',false,false)) v(s,o_id,o_name,object_ok,measure_ok))\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:test:86\"}}, \"o\": {\"cols\": [{\"col\": \"o_id\", \"shape\": \"thing\", \"indexed\": true, \"guard\": \"object_ok\"}, {\"col\": \"o_name\", \"shape\": \"string\", \"indexed\": true, \"guard\": \"measure_ok\"}]}}]'::jsonb)::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

: GUARDED-IN ( str str ^ARENA:arena -- )
   {: q:str w:str a:^ :} q w a GUARD-STORE a EXPECT-ON drop ;

\ The query answers the expected document on GUARD-STORE.
: GUARDED ( str str -- ) [: GUARDED-IN ;] ARENA:WITH ;

\ A guarded entry holds its column's value only where its guard is true,
\ read by a variable, a constant, a FILTER, a subquery and a walk.
: GUARDED-COLS ( -- )
   s" SELECT ?s ?o WHERE { ?s t:86 ?o }"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'o':{'type':'uri','value':'urn:test:2'}},{'s':{'type':'uri','value':'urn:test:42'},'o':{'type':'literal','value':'weight'}}]}}"
   GUARDED
   s" SELECT ?s WHERE { ?s t:86 t:2 }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'}}]}}"
   GUARDED
   s" SELECT ?s WHERE { ?s t:86 t:1 }"
   s" {'head':{'vars':['s']},'results':{'bindings':[]}}"
   GUARDED
   s" SELECT ?s WHERE { ?s t:86 'weight' }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:42'}}]}}"
   GUARDED
   s" SELECT ?s WHERE { ?s t:86 'x' }"
   s" {'head':{'vars':['s']},'results':{'bindings':[]}}"
   GUARDED
   s" SELECT ?s ?o WHERE { ?s t:86 ?o FILTER(isIRI(?o)) }"
   s" {'head':{'vars':['s','o']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'o':{'type':'uri','value':'urn:test:2'}}]}}"
   GUARDED
   s" SELECT ?s ?k WHERE { ?s t:86 ?o . ?o a ?k }"
   s" {'head':{'vars':['s','k']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'k':{'type':'uri','value':'urn:test:10'}}]}}"
   GUARDED
   s" SELECT ?s ?k WHERE { { SELECT ?s ?o WHERE { ?s t:86 ?o } } ?o a ?k }"
   s" {'head':{'vars':['s','k']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'},'k':{'type':'uri','value':'urn:test:10'}}]}}"
   GUARDED
   s" SELECT ?s WHERE { t:2 ^t:86+ ?s }"
   s" {'head':{'vars':['s']},'results':{'bindings':[{'s':{'type':'uri','value':'urn:test:40'}}]}}"
   GUARDED ;

\ t:87 the predicate and t:88 the object of rows 40-43, read by a unique s:
\ t:70's o_id under valued, which is false in 41, which holds o_id 1.
: GUARD-ROW-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(s,'{sources}',jsonb_path_query_array(s,'$.sources[0 to 1]')||'[{\"from\": \"(SELECT * FROM (VALUES (40::bigint,70::bigint,700::bigint,2::bigint,NULL::text,true),(41,70,700,1,NULL,false),(42,71,710,3,NULL,true),(43,70,701,NULL,NULL,true)) v(s,pn,p,o_id,o_name,valued))\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true, \"unique\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:test:87\"}}, \"o\": {\"col\": \"pn\", \"shape\": \"id\", \"indexed\": true, \"key\": {\"col\": \"p\", \"set\": \"predicates\"}}}, {\"from\": \"(SELECT * FROM (VALUES (40::bigint,70::bigint,700::bigint,2::bigint,NULL::text,true),(41,70,700,1,NULL,false),(42,71,710,3,NULL,true),(43,70,701,NULL,NULL,true)) v(s,pn,p,o_id,o_name,valued))\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true, \"unique\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:test:88\"}}, \"o\": {\"cols\": [{\"col\": \"o_id\", \"shape\": \"thing\", \"indexed\": true, \"guard\": \"valued\", \"only\": {\"col\": \"p\", \"set\": \"predicates\"}}, {\"col\": \"o_name\", \"shape\": \"string\", \"indexed\": true, \"only\": {\"col\": \"p\", \"set\": \"kinds\"}}]}}]'::jsonb)::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

: GUARD-ROW-IN ( str str ^ARENA:arena -- )
   {: q:str w:str a:^ :} q w a GUARD-ROW-STORE a EXPECT-ON drop ;

\ The query answers the expected document on GUARD-ROW-STORE.
: GUARD-ROW ( str str -- ) [: GUARD-ROW-IN ;] ARENA:WITH ;

\ The one guarded entry a read takes holds its value where its guard is true:
\ in a WHERE, read from an OPTIONAL's kept row, met there by a later triple
\ and in an OPTIONAL's ON.
: GUARDED-ROWS ( -- )
   s" SELECT ?f ?o WHERE { ?f t:87 t:70 ; t:88 ?o }"
   s" {'head':{'vars':['f','o']},'results':{'bindings':[{'f':{'type':'uri','value':'urn:test:40'},'o':{'type':'uri','value':'urn:test:2'}}]}}"
   GUARD-ROW
   s" SELECT ?f ?o WHERE { ?f t:87 t:70 OPTIONAL { ?f t:88 ?o } }"
   s" {'head':{'vars':['f','o']},'results':{'bindings':[{'f':{'type':'uri','value':'urn:test:40'},'o':{'type':'uri','value':'urn:test:2'}},{'f':{'type':'uri','value':'urn:test:41'}},{'f':{'type':'uri','value':'urn:test:43'}}]}}"
   GUARD-ROW
   \ 41, its guard false, and 43 leave ?o unbound: a triple then binds it.
   s" SELECT ?f ?o WHERE { ?f t:87 t:70 OPTIONAL { ?f t:88 ?o } ?o a t:10 }"
   s" {'head':{'vars':['f','o']},'results':{'bindings':[{'f':{'type':'uri','value':'urn:test:40'},'o':{'type':'uri','value':'urn:test:2'}},{'f':{'type':'uri','value':'urn:test:41'},'o':{'type':'uri','value':'urn:test:1'}},{'f':{'type':'uri','value':'urn:test:41'},'o':{'type':'uri','value':'urn:test:2'}},{'f':{'type':'uri','value':'urn:test:43'},'o':{'type':'uri','value':'urn:test:1'}},{'f':{'type':'uri','value':'urn:test:43'},'o':{'type':'uri','value':'urn:test:2'}}]}}"
   GUARD-ROW
   s" SELECT ?f ?o WHERE { ?f a t:12 OPTIONAL { ?f t:87 t:70 ; t:88 ?o } }"
   s" {'head':{'vars':['f','o']},'results':{'bindings':[{'f':{'type':'uri','value':'urn:test:40'},'o':{'type':'uri','value':'urn:test:2'}},{'f':{'type':'uri','value':'urn:test:41'}},{'f':{'type':'uri','value':'urn:test:42'}},{'f':{'type':'uri','value':'urn:test:43'}}]}}"
   GUARD-ROW ;

\ t:90 joins 40-43 to 50-53, t:91 40-42 to 60-62, t:92 61 to 70 and 71, 62 to
\ 72, t:93 40 42 to 80 81, t:94 70 72 to 80 82, t:95 40 43 to 80 84.
: MAYBE-MET-STORE ( ^ARENA:arena -- ^texts )
   {: a:^ :}
   s\" select jsonb_set(s,'{sources}','[{\"from\": \"(SELECT * FROM (VALUES (40::bigint,50::bigint),(41,51),(42,52),(43,53)) v(s,o))\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:test:90\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"(SELECT * FROM (VALUES (40::bigint,60::bigint),(41,61),(42,62)) v(s,o))\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:test:91\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"(SELECT * FROM (VALUES (61::bigint,70::bigint),(61,71),(62,72)) v(s,o))\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:test:92\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"(SELECT * FROM (VALUES (40::bigint,80::bigint),(42,81)) v(s,o))\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:test:93\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"(SELECT * FROM (VALUES (70::bigint,80::bigint),(72,82)) v(s,o))\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:test:94\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"(SELECT * FROM (VALUES (40::bigint,80::bigint),(43,84)) v(s,o))\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:test:95\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]'::jsonb)::text from sparql_test.store($1::bigint) s"
   s" 1048576" a KEYED-STORE ;

\ The query answers the expected document on MAYBE-MET-STORE, and its
\ statement meets in a lateral.
: MAYBE-MET ( str str -- )
   {: q:str w:str :} q s" LATERAL (SELECT * FROM (SELECT " w
   [: MAYBE-MET-STORE ;] HOLDS-ON ;

\ An OPTIONAL meets a maybe variable by index where bound, all its rows where
\ not; ?w, merged from two OPTIONALs, is met in the ON and read by its FILTER.
: MAYBE-MET-ROWS ( -- )
   s" SELECT ?x ?shown ?z WHERE { ?x t:90 ?m OPTIONAL { ?x t:91 ?shown } OPTIONAL { ?shown t:92 ?z } }"
   s" {'head':{'vars':['x','shown','z']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:40'},'shown':{'type':'uri','value':'urn:test:60'}},{'x':{'type':'uri','value':'urn:test:41'},'shown':{'type':'uri','value':'urn:test:61'},'z':{'type':'uri','value':'urn:test:70'}},{'x':{'type':'uri','value':'urn:test:41'},'shown':{'type':'uri','value':'urn:test:61'},'z':{'type':'uri','value':'urn:test:71'}},{'x':{'type':'uri','value':'urn:test:42'},'shown':{'type':'uri','value':'urn:test:62'},'z':{'type':'uri','value':'urn:test:72'}},{'x':{'type':'uri','value':'urn:test:43'},'shown':{'type':'uri','value':'urn:test:61'},'z':{'type':'uri','value':'urn:test:70'}},{'x':{'type':'uri','value':'urn:test:43'},'shown':{'type':'uri','value':'urn:test:61'},'z':{'type':'uri','value':'urn:test:71'}},{'x':{'type':'uri','value':'urn:test:43'},'shown':{'type':'uri','value':'urn:test:62'},'z':{'type':'uri','value':'urn:test:72'}}]}}"
   MAYBE-MET
   s" SELECT ?x ?shown ?z WHERE { ?x t:90 ?m OPTIONAL { ?x t:91 ?shown } OPTIONAL { ?shown t:92 ?z FILTER(?x != t:43) } }"
   s" {'head':{'vars':['x','shown','z']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:40'},'shown':{'type':'uri','value':'urn:test:60'}},{'x':{'type':'uri','value':'urn:test:41'},'shown':{'type':'uri','value':'urn:test:61'},'z':{'type':'uri','value':'urn:test:70'}},{'x':{'type':'uri','value':'urn:test:41'},'shown':{'type':'uri','value':'urn:test:61'},'z':{'type':'uri','value':'urn:test:71'}},{'x':{'type':'uri','value':'urn:test:42'},'shown':{'type':'uri','value':'urn:test:62'},'z':{'type':'uri','value':'urn:test:72'}},{'x':{'type':'uri','value':'urn:test:43'}}]}}"
   MAYBE-MET
   s" SELECT ?x ?shown ?w WHERE { ?x t:90 ?m OPTIONAL { ?x t:91 ?shown } OPTIONAL { ?x t:93 ?w } OPTIONAL { ?x t:95 ?w } OPTIONAL { ?shown t:92 ?z OPTIONAL { ?z t:94 ?w } FILTER(?w != t:82 && ?w != t:83) } }"
   s" {'head':{'vars':['x','shown','w']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:40'},'shown':{'type':'uri','value':'urn:test:60'},'w':{'type':'uri','value':'urn:test:80'}},{'x':{'type':'uri','value':'urn:test:41'},'shown':{'type':'uri','value':'urn:test:61'},'w':{'type':'uri','value':'urn:test:80'}},{'x':{'type':'uri','value':'urn:test:42'},'shown':{'type':'uri','value':'urn:test:62'},'w':{'type':'uri','value':'urn:test:81'}},{'x':{'type':'uri','value':'urn:test:43'},'shown':{'type':'uri','value':'urn:test:61'},'w':{'type':'uri','value':'urn:test:84'}}]}}"
   MAYBE-MET ;

\ One source of rows (s, p, pid, o), p keyed on pid, and the keys text:
\ t:72 joins 1-3 to 9, t:73 1 to 11 and 12, 2 to 13 and 3 to 14, t:74 11 to
\ 21 and 22, 13 to NULL and 14 to 23.
: FETCH-ROW-STORE ( str ^ARENA:arena -- ^texts )
   {: keys:str a:^ :}
   s\" select jsonb_set(s,'{sources}','[{\"from\": \"(SELECT * FROM (VALUES (1::bigint,72::bigint,720::bigint,9::bigint),(2,72,720,9),(3,72,720,9),(1,73,730,11),(1,73,730,12),(2,73,730,13),(3,73,730,14),(11,74,740,21),(11,74,740,22),(13,74,740,NULL),(14,74,740,23)) v(s,p,pid,o))\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"col\": \"p\", \"shape\": \"id\", \"indexed\": true, \"key\": {\"col\": \"pid\", \"set\": \"predicates\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]'::jsonb)::text from sparql_test.store($1::bigint) s"
   s" 1048576" a DESCRIBED
   a TEXT-VEC {: k:^ :}  keys k VEC:APPEND  k a STORE-TEXTS ;

: FETCHED-ROWS-IN ( ^ARENA:arena -- )
   {: a:^ :}
   s" SELECT ?x ?y ?f WHERE { ?x t:72 t:9 . ?x t:73 ?y . ?y t:74 ?f }"
   {: q:str :}
   q s\" {\"predicates\": {\"urn:test:72\": {\"keys\": \"{720}\", \"ends\": [50, 50]}, \"urn:test:73\": {\"keys\": \"{730}\", \"ends\": [1000, 10]}, \"urn:test:74\": {\"keys\": \"{740}\", \"ends\": [100, 100]}}}"
   a FETCH-ROW-STORE a ANSWER-ON {: fsql:^ fdoc:^ :}
   fsql $ s" CROSS JOIN LATERAL (SELECT" STR:COUNT-SUB 1 T=
   q s\" {\"predicates\": {\"urn:test:72\": \"{720}\", \"urn:test:73\": \"{730}\", \"urn:test:74\": \"{740}\"}}"
   a FETCH-ROW-STORE a ANSWER-ON {: ssql:^ sdoc:^ :}
   sdoc $
   s" {'head':{'vars':['x','y','f']},'results':{'bindings':[{'x':{'type':'uri','value':'urn:test:1'},'y':{'type':'uri','value':'urn:test:11'},'f':{'type':'uri','value':'urn:test:21'}},{'x':{'type':'uri','value':'urn:test:1'},'y':{'type':'uri','value':'urn:test:11'},'f':{'type':'uri','value':'urn:test:22'}},{'x':{'type':'uri','value':'urn:test:3'},'y':{'type':'uri','value':'urn:test:14'},'f':{'type':'uri','value':'urn:test:23'}}]}}"
   a UNQUOTE $ a false SAME? TTRUE
   fdoc $ sdoc $ a false SAME? TTRUE ;

\ A read compiled with fans, fenced as a fetch, answers as compiled with
\ strings alone: a subject with two fetched rows keeps both, one with none
\ and one whose object is NULL drop out.
: FETCHED-ROWS ( -- ) [: FETCHED-ROWS-IN ;] ARENA:WITH ;

\ A drawn query compiles, and less one of its brackets or quotes is
\ rejected.
: UNBALANCED? ( ^ARENA:arena -- bool )
   {: a:^ :}
   a DRAW-QUERY nip {: one:^ :}
   one $  one $ DELIMITERS PROP:RND%  a UNDELIMITED {: cut:^ :}
   one $ PROP:NOTE  s"  / " PROP:NOTE  cut $ PROP:NOTE
   one $ a QUERY-SQL nip  cut $ a QUERY-SQL nip 0=  and ;

TYPED-VARIABLE DRAWS PROP:config

: DRAWS! ( n -- )
   DRAWS PROP-CONFIG:COUNT !  PROP:DEFAULT-SEED DRAWS PROP-CONFIG:SEED ! ;

: REWRITES ( -- )
   300 DRAWS!
   s" a drawn query answers as its rewrite does" T-LABEL  LOAD-FACTS
   DRAWS [: [: KEEPS? ;] ARENA:WITH ;] PROP:CHECK TTRUE ;

: UNBALANCED ( -- )
   300 DRAWS!
   s" a drawn query less a bracket or quote is rejected" T-LABEL  LOAD-FACTS
   DRAWS [: [: UNBALANCED? ;] ARENA:WITH ;] PROP:CHECK TTRUE ;

: SESSION ( -- )
   s" src/lib/sparql/runtime.sql" RUN-SQL
   s" test/sparql/host.sql" RUN-SQL
   SPELLINGS SLOTS SHAPES NESTED-PARTS ALL-SOURCES CONSTANT-OBJECT KEY-SETS
   STRING-KEYS FIXED-KEYS UNMATCHED-KEYS PLAIN-CONDITIONS KEY-GROUPS TWO-LOOKUPS
   FENCE-LOOKUP FENCE-ROOM MISSING-ROWS KEPT-LOOKUPS FENCE-KEYS ONE-ROW-VALUES
   JOINED-VALUES EMPTY-ROW-VALUES OPENING-VALUES
   SCOPE-READS SCOPE-TWO-C TWO-WHERES-C ROWS-ARM ARM-NO-OK SCOPE-ARMS SCOPE-JOINS
   SCOPE-TERMS
   ROWS-READS CALL-STRINGS DOLLAR-CALLS ROWS-KEYED ROW-JOINS SCOPED-COUNT ONE-EXISTS TYPED-COLUMNS DRIVEN JOINS
   NULL-TESTS PRESENT-TESTS SHARED-ROWS MET-AGAIN MET-REREAD COPIED-ONCE SUBJECT-ROWS FILTERS FILTER-EQUALITIES DECIDED-EQUALS DECIDED-INS
   DECIDED-SAMETERMS DECIDED-KINDS DECIDED-STRS DECIDED-STARTS DECIDED-ENDS
   DECIDED-CONTAINS DECIDED-LOGIC ID-KINDS TEXT-KINDS NUMBER-KINDS
   GRAPHS NAMED-GRAPHS PICKED-GRAPHS OPTIONALS GUARDED-CONSTANTS UNMET-ROWS
   UNIONS SPREAD-MEETS MINUSES FILTER-EXISTS JOINED-READS SIDE-LOOKUP
   MAYBE-MEETS
   MAYBE-MINUSES SUBSTITUTIONS DISTINCT-CONSTANTS WIDE FORMS
   PROJECTIONS GROUPING DECIDED-KEYS AGGREGATES ORDERED-CONCATS ONCE-CONCATS
   TYPED-AGGREGATES AGGREGATE-VALUES SPREAD-ORDERS UNBOUND-COLUMNS
   KEPT-CONSTANTS
   ONLY-COLUMNS NESTED-ONLY ROW-PAIRS LIST-PAIRS SPREAD-USES CARRIED
   CARRIED-CONSTANTS
   IRI-COMPARES
   TYPED-FILTERS PROMOTED-FILTERS TYPED-STRINGS TYPED-COLLATIONS COLLATED-INDEX
   TYPED-GROWTHS TYPED-HOLDERS TYPED-NESTS TYPED-INSTANTS
   TYPED-DATES TYPED-TIMES TYPED-BOOLEANS UNKEPT-CONSTANTS TYPED-SCALARS
   INTEGER-LEXICALS
   SELECTED-FORMS IRI-COLUMNS
   CHOICE-FORMS ROOTED-CHOICES
   BRANCH-GROUPING
   UNHASHED-GROUPS ONE-SORT ORDERS DISTINCTS GROUPED-DISTINCTS
   STAR-COUNTS SUBQUERIES
   BINDS GROWTHS SHARES BUILT-ONCE EXISTS-KEYS CHAINS OPERATOR-RUN
   LARGEST-SHAPES
   LEVELS UUIDS
   VOLATILE-BINDS VOLATILE-SCANS VOLATILE-EXISTS VOLATILE-JOINS
   VOLATILE-VALUES VOLATILE-CHOICE FENCES FENCE-MAYBE FENCE-MERGED FENCE-UNION
   FENCE-STAR GROUP-STAR EARLY-EXISTS
   DATA-BLOCKS BRANCH-SETS RESTRICTING-VALUES PATHS NEST-ONCE STAR-NEST-ONCE
   BOUND-ONCE
   NODE-READS NODE-LISTS
   CTE-COLUMNS TYPE-CARRIES GUARDED-COLS GUARDED-ROWS MAYBE-MET-ROWS FETCHED-ROWS
   HOST-NAMES
   REWRITES UNBALANCED ;

T-RESET
s" sparql-test" ' SESSION MAIN
T-REPORT

;package
