-- Grows fixture.sql's schema f tenfold: copy cp (1..9) of every table's
-- rows offsets each node id and each f.d/f.lk key by cp * 10000, above the
-- largest of either (3362), so each copy is a graph apart; term ids
-- (q.p, qi.p), numbers and flags stay.

INSERT INTO f.a SELECT s + cp * 10000, o + cp * 10000
   FROM f.a, generate_series(1, 9) cp;
INSERT INTO f.b SELECT s + cp * 10000, o + cp * 10000, n
   FROM f.b, generate_series(1, 9) cp;
INSERT INTO f.c SELECT s + cp * 10000, o + cp * 10000, ok, sc
   FROM f.c, generate_series(1, 9) cp;
INSERT INTO f.d SELECT s + cp * 10000, k + cp * 10000
   FROM f.d, generate_series(1, 9) cp;
INSERT INTO f.e SELECT s + cp * 10000, oi + cp * 10000, onum
   FROM f.e, generate_series(1, 9) cp;
INSERT INTO f.ed SELECT s + cp * 10000, o + cp * 10000, ina
   FROM f.ed, generate_series(1, 9) cp;
INSERT INTO f.ga SELECT s + cp * 10000, o + cp * 10000
   FROM f.ga, generate_series(1, 9) cp;
INSERT INTO f.gb SELECT s + cp * 10000, o + cp * 10000, n
   FROM f.gb, generate_series(1, 9) cp;
INSERT INTO f.ha SELECT s + cp * 10000, o + cp * 10000
   FROM f.ha, generate_series(1, 9) cp;
INSERT INTO f.hc SELECT s + cp * 10000, o + cp * 10000, ok, sc
   FROM f.hc, generate_series(1, 9) cp;
INSERT INTO f.lk SELECT k + cp * 10000, v + cp * 10000
   FROM f.lk, generate_series(1, 9) cp;
INSERT INTO f.q SELECT s + cp * 10000, p, o + cp * 10000
   FROM f.q, generate_series(1, 9) cp;
INSERT INTO f.qi SELECT s + cp * 10000, p, o + cp * 10000
   FROM f.qi, generate_series(1, 9) cp;
