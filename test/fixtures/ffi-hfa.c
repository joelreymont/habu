/* Reference functions for the AAPCS64 HFA fixture. No application shim. */
typedef struct { float x, y, z; } F3;
typedef struct { double x, y, w, h; } D4;

long hfa_spill(long a, long b, long c, long d, long e, long f, long g, long h,
               unsigned char i, double j, double k, double l, double m,
               double n, double o, double p, F3 q, float r) {
    return a == 1 && b == 2 && c == 3 && d == 4 && e == 5 && f == 6 &&
           g == 7 && h == 8 && i == 9 && j == 1 && k == 2 && l == 3 &&
           m == 4 && n == 5 && o == 6 && p == 7 && q.x == 10 &&
           q.y == 20 && q.z == 30 && r == 8 ? 42 : 0;
}

F3 hfa_float(F3 a) {
    return (F3){a.x + 1, a.y + 2, a.z + 3};
}

D4 hfa_double(D4 a, D4 b) {
    return (D4){a.x + b.x, a.y + b.y, a.w + b.w, a.h + b.h};
}

double hfa_width(D4 a) { return a.w; }
