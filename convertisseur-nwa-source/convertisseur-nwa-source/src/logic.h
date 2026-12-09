#ifndef LOGIC_H
#define LOGIC_H
#include <stdint.h>
#include <string.h>

#define PI_ 3.14159265358979323846
#define SQRT3 1.7320508075688772


/* ---------- Maths maison (la calculatrice n'a pas de libm) ---------- */
#define LN2_  0.69314718055994531
#define LN10_ 2.30258509299404568
#define LOG10E_ 0.43429448190325183
static double fnan(void) { return __builtin_nan(""); }
static int ifloor(double x) { int i = (int)x; return (x < (double)i) ? i - 1 : i; }
static double fp10i(int e) {            /* 10^e, e entier */
  int neg = e < 0; if (neg) e = -e;
  double r = 1, b = 10;
  while (e) { if (e & 1) r *= b; b *= b; e >>= 1; }
  return neg ? 1 / r : r;
}
static double fsqrt(double x) {
  if (x < 0 || x != x) return fnan();
  if (x == 0) return 0;
  if (x > 1e308) return x;
  union { double d; uint64_t u; } c; c.d = x;
  c.u = (c.u >> 1) + 0x1FF8000000000000ULL;      /* estimation initiale */
  double g = c.d;
  for (int i = 0; i < 6; i++) g = 0.5 * (g + x / g);
  return g;
}
static double fln(double x) {
  union { double d; uint64_t u; } c; c.d = x;
  int e = (int)((c.u >> 52) & 0x7FF) - 1023;
  c.u = (c.u & 0x000FFFFFFFFFFFFFULL) | 0x3FF0000000000000ULL;
  double m = c.d;                                  /* 1 <= m < 2 */
  if (m > 1.4142135623730951) { m *= 0.5; e++; }
  double z = (m - 1) / (m + 1), z2 = z * z, t = z, s = 0;
  for (int k = 1; k < 40; k += 2) { s += t / k; t *= z2; }
  return 2 * s + e * LN2_;
}
static double flog10(double x) {
  if (x < 0 || x != x) return fnan();
  if (x == 0) return -1e308 * 10;
  return fln(x) * LOG10E_;
}
static double fexp(double x) {
  if (x > 709) return 1e308 * 10;
  if (x < -745) return 0;
  int k = ifloor(x / LN2_ + 0.5);
  double r = x - k * LN2_, t = 1, s = 1;
  for (int n = 1; n < 25; n++) { t *= r / n; s += t; }
  if (k < -1000) { return s * fp10i(-300) * fexp(x + 300 * LN10_); }
  union { double d; uint64_t u; } c; c.u = (uint64_t)(k + 1023) << 52;
  return s * c.d;
}
static double fexp10(double y) { return fexp(y * LN10_); }
static double fcos(double x) {
  x -= 2 * PI_ * (double)ifloor(x / (2 * PI_) + 0.5);   /* [-pi, pi] */
  double x2 = x * x, t = 1, s = 1;
  for (int n = 1; n < 30; n++) { t *= -x2 / ((2 * n - 1) * (2 * n)); s += t; }
  return s;
}
static double fatan(double t) {                     /* t >= 0 */
  int inv = 0, h = 0;
  if (t > 1) { t = 1 / t; inv = 1; }
  while (h < 3) { t = t / (1 + fsqrt(1 + t * t)); h++; }
  double t2 = t * t, p = t, s = 0;
  for (int k = 1; k < 40; k += 2) { s += (((k >> 1) & 1) ? -p : p) / k; p *= t2; }
  s *= 8;                                           /* 3 demi-angles */
  return inv ? PI_ / 2 - s : s;
}
static double facos(double x) {
  if (x != x || x > 1 || x < -1) return fnan();
  if (x == -1) return PI_;
  return 2 * fatan(fsqrt((1 - x) / (1 + x)));
}

static double fabs_(double x) { return x < 0 ? -x : x; }
static double fpow(double x, double y) {
  if (y == 0) return 1;
  if (y > -1e6 && y < 1e6 && y == (double)(int)y) {
    int n = (int)y, neg = n < 0; if (neg) n = -n;
    double r = 1, b = x;
    while (n) { if (n & 1) r *= b; b *= b; n >>= 1; }
    return neg ? 1 / r : r;
  }
  if (x < 0 || x != x) return fnan();
  if (x == 0) return y > 0 ? 0 : 1e308 * 10;
  return fexp(y * fln(x));
}
static double fcbrt(double x) { return x < 0 ? -fpow(-x, 1.0 / 3) : (x == 0 ? 0 : fpow(x, 1.0 / 3)); }
static double fsin(double x) { return fcos(x - PI_ / 2); }
static double ftan(double x) { return fsin(x) / fcos(x); }
static double fasin(double x) { return PI_ / 2 - facos(x); }
static double fatans(double t) { return t < 0 ? -fatan(-t) : fatan(t); }
static double ffact(double n) {
  if (n < 0 || n > 170 || n != (double)(int)n) return fnan();
  double r = 1; for (int i = 2; i <= (int)n; i++) r *= i;
  return r;
}
static double fcomb(double n, double k) {
  if (n < 0 || k < 0 || k > n || n != (double)(int)n || k != (double)(int)k) return fnan();
  int ni = (int)n, ki = (int)k; if (ki > ni - ki) ki = ni - ki;
  double r = 1; for (int i = 1; i <= ki; i++) r = r * (ni - ki + i) / i;
  return r;
}
static double fperm(double n, double k) {
  if (n < 0 || k < 0 || k > n || n != (double)(int)n || k != (double)(int)k) return fnan();
  double r = 1; for (int i = 0; i < (int)k; i++) r *= (n - i);
  return r;
}

/* ---------- Unites ---------- */
/* k: 0 lineaire (f = valeur en unite de base), 1 inverse (base = f/v),
 *    2 Celsius, 3 Fahrenheit, 4 Reaumur, 5 Rankine (base = Kelvin) */
typedef struct { const char *s; double f; uint8_t k; } Unit;
typedef struct { const char *name; const Unit *u; uint8_t n; } Cat;
#include "units.h"

static double to_base(const Unit *u, double v) {
  switch (u->k) {
    case 0: return v * u->f;
    case 1: return u->f / v;
    case 2: return v + 273.15;
    case 3: return (v - 32) / 1.8 + 273.15;
    case 4: return v * 1.25 + 273.15;
    default: return v / 1.8;
  }
}
static double from_base(const Unit *u, double b) {
  switch (u->k) {
    case 0: return b / u->f;
    case 1: return u->f / b;
    case 2: return b - 273.15;
    case 3: return (b - 273.15) * 1.8 + 32;
    case 4: return (b - 273.15) * 0.8;
    default: return b * 1.8;
  }
}

/* ---------- Formules ---------- */
#define G_    6.6743e-11
#define KC_   8.9875517923e9
#define MU0_  1.25663706212e-6
#define EPS0_ 8.8541878128e-12
#define H_    6.62607015e-34
#define C_    299792458.0
#define NA_   6.02214076e23
#define R_    8.314462618
#define F_    96485.33212
#define SIG_  5.670374419e-8
#define D2R_  0.017453292519943295

enum { K_AFF, K_ANK, K_ARR, K_ASIN, K_AVG3, K_BIN, K_BOYLE, K_C3, K_CARNOT, K_CNK, K_COMP, K_COMP14, K_COND, K_COS, K_DB, K_DBM, K_DECAY, K_DELTA, K_DI, K_DIAG, K_DIAG3, K_DOT, K_EFF, K_EXPA, K_EXPK, K_FACT, K_FARA, K_FIELD, K_GAZ6, K_GK, K_GMV, K_GP, K_HA, K_HA2, K_HER, K_HH, K_HINV, K_HMAX, K_HY, K_IC, K_INV, K_INVSQ, K_KEP, K_LCOS, K_LIN, K_LN, K_LOAN, K_LOG, K_LOGB, K_LSIN, K_MID, K_MRUA, K_NERNST, K_P3, K_PCOS, K_PEND, K_PER, K_PH, K_PHI, K_PHOT, K_PHWA, K_POLY, K_PR, K_PSIN, K_PU2, K_Q2, K_Q2PR, K_QP, K_QPR, K_QU, K_QUC, K_R3, K_RANGE, K_RES, K_RHO, K_RYD, K_S3, K_SAR, K_SGE, K_SIN, K_SNELL, K_SPL, K_SPOLY, K_SQ, K_SQRT, K_STEF, K_SU, K_T3, K_TAN, K_TCOS, K_TRA, K_TSIN, K_TTAN, K_TVOL, K_UAR, K_UGE, K_V2, K_VAR, K_VBIN, K_XC, K_XL, K_Z, K_ZERO };

/* vars/units : noms separes par des espaces ; la 1re variable est l'inconnue par defaut */
typedef struct {
  const char *name, *vars, *units;
  uint8_t kind, nv, grp;
  double k;
} Formula;
#include "formulas.h"

/* valeur de la variable k a partir des autres (v[i], i != k) ; NaN si non resolvable */
static double solve(const Formula *f, int k, const double *v) {
  double a = v[0], b = v[1], c = v[2], d = v[3], e = v[4], h = v[5];
  double K = f->k, kk = f->k ? f->k : 1;
  double N = fnan();
  (void)e; (void)h;
  switch (f->kind) {
    case K_PR:  return k == 0 ? kk * b * c : k == 1 ? a / (kk * c) : a / (kk * b);
    case K_QU:  return k == 0 ? b / c : k == 1 ? a * c : b / a;
    case K_P3:  return k == 0 ? kk * b * c * d : k == 1 ? a / (kk * c * d) : k == 2 ? a / (kk * b * d) : a / (kk * b * c);
    case K_T3:  return k == 0 ? SQRT3 * b * c * d : k == 1 ? a / (SQRT3 * c * d) : k == 2 ? a / (SQRT3 * b * d) : a / (SQRT3 * b * c);
    case K_SU:  return k == 0 ? b + c + d : k == 1 ? a - c - d : k == 2 ? a - b - d : a - b - c;
    case K_HA:  return k == 0 ? 1 / (1 / b + 1 / c + 1 / d) : k == 1 ? 1 / (1 / a - 1 / c - 1 / d) : k == 2 ? 1 / (1 / a - 1 / b - 1 / d) : 1 / (1 / a - 1 / b - 1 / c);
    case K_HA2: return k == 0 ? 1 / (1 / b + 1 / c) : k == 1 ? 1 / (1 / a - 1 / c) : 1 / (1 / a - 1 / b);
    case K_HY:  return k == 0 ? fsqrt(b * b + c * c) : k == 1 ? fsqrt(a * a - c * c) : fsqrt(a * a - b * b);
    case K_DI:  return k == 0 ? b * d / (c + d) : k == 1 ? a * (c + d) / d : k == 2 ? d * (b - a) / a : c * a / (b - a);
    case K_SQ:  return k == 0 ? K * b * c * c : k == 1 ? a / (K * c * c) : fsqrt(a / (K * b));
    case K_PU2: return k == 0 ? b * b / c : k == 1 ? fsqrt(a * c) : b * b / a;
    case K_EFF: return k == 0 ? 100 * b / c : k == 1 ? a * c / 100 : 100 * b / a;
    case K_RHO: return k == 0 ? b * c / d : k == 1 ? a * d / c : k == 2 ? a * d / b : b * c / a;
    case K_XL:  return k == 0 ? 2 * PI_ * b * c : k == 1 ? a / (2 * PI_ * c) : a / (2 * PI_ * b);
    case K_XC:  return k == 0 ? 1 / (2 * PI_ * b * c) : k == 1 ? 1 / (2 * PI_ * a * c) : 1 / (2 * PI_ * a * b);
    case K_RES: return k == 0 ? 1 / (2 * PI_ * fsqrt(b * c)) : k == 1 ? 1 / ((2 * PI_ * a) * (2 * PI_ * a) * c) : 1 / ((2 * PI_ * a) * (2 * PI_ * a) * b);
    case K_LIN: return k == 0 ? K * b : a / K;
    case K_INV: return k == 0 ? K / b : K / a;
    case K_QUC: return k == 0 ? K * b / c : k == 1 ? a * c / K : K * b / a;
    case K_S3:  return k == 0 ? SQRT3 * b * c : k == 1 ? a / (SQRT3 * c) : a / (SQRT3 * b);
    case K_PHI: return k == 0 ? facos(b) / D2R_ : fcos(a * D2R_);
    case K_DB:  return k == 0 ? K * flog10(b / c) : k == 1 ? c * fexp10(a / K) : b / fexp10(a / K);
    case K_DBM: return k == 0 ? 10 * flog10(b) : fexp10(a / 10);

    /* ---- maths : algebre ---- */
    case K_QP:  return k == 0 ? (-c + K * fsqrt(c * c - 4 * b * d)) / (2 * b) : k == 1 ? -(c * a + d) / (a * a) : k == 2 ? -(b * a * a + d) / a : -(b * a * a + c * a);
    case K_DELTA: return k == 0 ? c * c - 4 * b * d : k == 1 ? (c * c - a) / (4 * d) : k == 2 ? fsqrt(a + 4 * b * d) : (c * c - a) / (4 * b);
    case K_AFF: return k == 0 ? b * c + d : k == 1 ? (a - d) / c : k == 2 ? (a - d) / b : a - b * c;
    case K_MID: return k == 0 ? (b + c) / 2 : k == 1 ? 2 * a - c : 2 * a - b;
    case K_R3:  return k == 0 ? b * c / d : k == 1 ? a * d / c : k == 2 ? a * d / b : b * c / a;
    case K_VAR: return k == 0 ? b * (1 + c / 100) : k == 1 ? a / (1 + c / 100) : 100 * (a / b - 1);
    case K_EXPA: return k == 0 ? fpow(b, c) : k == 1 ? fpow(a, 1 / c) : fln(a) / fln(b);
    case K_LOGB: return k == 0 ? fln(c) / fln(b) : k == 1 ? fpow(c, 1 / a) : fpow(b, a);
    case K_EXPK: return k == 0 ? b * fexp(c * d) : k == 1 ? a / fexp(c * d) : k == 2 ? fln(a / b) / d : fln(a / b) / c;
    case K_LN:  return k == 0 ? fln(b) : fexp(a);
    case K_LOG: return k == 0 ? flog10(b) : fexp10(a);
    case K_AVG3: return k == 0 ? (b + c + d) / 3 : k == 1 ? 3 * a - c - d : k == 2 ? 3 * a - b - d : 3 * a - b - c;
    /* ---- maths : trigonometrie (degres) ---- */
    case K_SIN: return k == 0 ? fsin(b * D2R_) : fasin(a) / D2R_;
    case K_COS: return k == 0 ? fcos(b * D2R_) : facos(a) / D2R_;
    case K_TAN: return k == 0 ? ftan(b * D2R_) : fatans(a) / D2R_;
    case K_TSIN: return k == 0 ? fasin(b / c) / D2R_ : k == 1 ? c * fsin(a * D2R_) : b / fsin(a * D2R_);
    case K_TCOS: return k == 0 ? facos(b / c) / D2R_ : k == 1 ? c * fcos(a * D2R_) : b / fcos(a * D2R_);
    case K_TTAN: return k == 0 ? fatans(b / c) / D2R_ : k == 1 ? c * ftan(a * D2R_) : b / ftan(a * D2R_);
    case K_LSIN: return k == 0 ? c * fsin(b * D2R_) / fsin(d * D2R_) : k == 1 ? fasin(a * fsin(d * D2R_) / c) / D2R_ : k == 2 ? a * fsin(d * D2R_) / fsin(b * D2R_) : fasin(c * fsin(b * D2R_) / a) / D2R_;
    case K_LCOS: {
      double s = fsin(d * D2R_);
      return k == 0 ? fsqrt(b * b + c * c - 2 * b * c * fcos(d * D2R_))
           : k == 1 ? c * fcos(d * D2R_) + fsqrt(a * a - c * c * s * s)
           : k == 2 ? b * fcos(d * D2R_) + fsqrt(a * a - b * b * s * s)
           : facos((b * b + c * c - a * a) / (2 * b * c)) / D2R_;
    }
    case K_PCOS: return k == 0 ? b * fcos(c * D2R_) : k == 1 ? a / fcos(c * D2R_) : facos(a / b) / D2R_;
    case K_PSIN: return k == 0 ? b * fsin(c * D2R_) : k == 1 ? a / fsin(c * D2R_) : fasin(a / b) / D2R_;
    case K_DOT: {
      double t = K ? fsin(d * D2R_) : fcos(d * D2R_);
      return k == 0 ? b * c * t : k == 1 ? a / (c * t) : k == 2 ? a / (b * t) : (K ? fasin(a / (b * c)) : facos(a / (b * c))) / D2R_;
    }
    case K_ASIN: return k == 0 ? 0.5 * b * c * fsin(d * D2R_) : k == 1 ? 2 * a / (c * fsin(d * D2R_)) : k == 2 ? 2 * a / (b * fsin(d * D2R_)) : fasin(2 * a / (b * c)) / D2R_;
    /* ---- suites et finance ---- */
    case K_UAR: return k == 0 ? b + (c - 1) * d : k == 1 ? a - (c - 1) * d : k == 2 ? (a - b) / d + 1 : (a - b) / (c - 1);
    case K_SAR: return k == 0 ? b * (c + d) / 2 : k == 1 ? 2 * a / (c + d) : k == 2 ? 2 * a / b - d : 2 * a / b - c;
    case K_UGE: return k == 0 ? b * fpow(c, d - 1) : k == 1 ? a / fpow(c, d - 1) : k == 2 ? fpow(a / b, 1 / (d - 1)) : fln(a / b) / fln(c) + 1;
    case K_SGE: return k == 0 ? b * (1 - fpow(c, d)) / (1 - c) : k == 1 ? a * (1 - c) / (1 - fpow(c, d)) : k == 2 ? N : fln(1 - a * (1 - c) / b) / fln(c);
    case K_COMP: return k == 0 ? b * fpow(1 + c / 100, d) : k == 1 ? a / fpow(1 + c / 100, d) : k == 2 ? 100 * (fpow(a / b, 1 / d) - 1) : fln(a / b) / fln(1 + c / 100);
    case K_LOAN: {
      double i = c / 1200;
      if (k == 0) return i == 0 ? b / d : b * i / (1 - fpow(1 + i, -d));
      if (k == 1) return i == 0 ? a * d : a * (1 - fpow(1 + i, -d)) / i;
      return N;
    }
    /* ---- proba et stats ---- */
    case K_FACT: {
      if (k == 0) return ffact(b);
      for (int i = 0; i < 171; i++) if (fabs_(ffact(i) - a) <= 1e-9 * a) return i;
      return N;
    }
    case K_CNK: return k == 0 ? fcomb(b, c) : N;
    case K_ANK: return k == 0 ? fperm(b, c) : N;
    case K_BIN: return k == 0 ? fcomb(b, c) * fpow(d, c) * fpow(1 - d, b - c) : N;
    case K_VBIN: return k == 0 ? b * c * (1 - c) : k == 1 ? a / (c * (1 - c)) : (1 - fsqrt(1 - 4 * a / b)) / 2;
    case K_Z:   return k == 0 ? (b - c) / d : k == 1 ? c + a * d : k == 2 ? b - a * d : (b - c) / a;
    case K_SQRT: return k == 0 ? fsqrt(b) : a * a;
    case K_IC:  return k == 0 ? 1.96 * b / fsqrt(c) : k == 1 ? a * fsqrt(c) / 1.96 : (1.96 * b / a) * (1.96 * b / a);
    /* ---- geometrie ---- */
    case K_PER: return k == 0 ? 2 * (b + c) : k == 1 ? a / 2 - c : a / 2 - b;
    case K_HER: { double s = (b + c + d) / 2; return k == 0 ? fsqrt(s * (s - b) * (s - c) * (s - d)) : N; }
    case K_TRA: return k == 0 ? (b + c) * d / 2 : k == 1 ? 2 * a / d - c : k == 2 ? 2 * a / d - b : 2 * a / (b + c);
    case K_Q2:  return k == 0 ? K * b * b : fsqrt(a / K);
    case K_C3:  return k == 0 ? K * b * b * b : fcbrt(a / K);
    case K_QPR: return k == 0 ? K * b * b * c : k == 1 ? fsqrt(a / (K * c)) : a / (K * b * b);
    case K_POLY: return k == 0 ? (b - 2) * 180 / b : 360 / (180 - a);
    case K_SPOLY: return k == 0 ? (b - 2) * 180 : a / 180 + 2;
    case K_DIAG: return k == 0 ? b * (b - 3) / 2 : (3 + fsqrt(9 + 8 * a)) / 2;
    case K_DIAG3: return k == 0 ? fsqrt(b * b + c * c + d * d) : k == 1 ? fsqrt(a * a - c * c - d * d) : k == 2 ? fsqrt(a * a - b * b - d * d) : fsqrt(a * a - b * b - c * c);
    /* ---- physique ---- */
    case K_MRUA: return k == 0 ? b + c * e + 0.5 * d * e * e : k == 1 ? a - c * e - 0.5 * d * e * e : k == 2 ? (a - b - 0.5 * d * e * e) / e : k == 3 ? 2 * (a - b - c * e) / (e * e) : (d == 0 ? (a - b) / c : (-c + fsqrt(c * c + 2 * d * (a - b))) / d);
    case K_V2:  return k == 0 ? fsqrt(b * b + 2 * c * d) : k == 1 ? fsqrt(a * a - 2 * c * d) : k == 2 ? (a * a - b * b) / (2 * d) : (a * a - b * b) / (2 * c);
    case K_Q2PR: return k == 0 ? fsqrt(K * b * c) : k == 1 ? a * a / (K * c) : a * a / (K * b);
    case K_RANGE: { double s2 = fsin(2 * c * D2R_); return k == 0 ? b * b * s2 / d : k == 1 ? fsqrt(a * d / s2) : k == 2 ? 0.5 * fasin(a * d / (b * b)) / D2R_ : b * b * s2 / a; }
    case K_HMAX: { double s = fsin(c * D2R_); return k == 0 ? b * b * s * s / (2 * d) : k == 1 ? fsqrt(2 * d * a) / s : k == 2 ? fasin(fsqrt(2 * d * a) / b) / D2R_ : b * b * s * s / (2 * a); }
    case K_TVOL: { double s = fsin(c * D2R_); return k == 0 ? 2 * b * s / d : k == 1 ? a * d / (2 * s) : k == 2 ? fasin(a * d / (2 * b)) / D2R_ : 2 * b * s / a; }
    case K_PEND: return k == 0 ? 2 * PI_ * fsqrt(b / c) : k == 1 ? c * a * a / (4 * PI_ * PI_) : 4 * PI_ * PI_ * b / (a * a);
    case K_INVSQ: return k == 0 ? K * b * c / (d * d) : k == 1 ? a * d * d / (K * c) : k == 2 ? a * d * d / (K * b) : fsqrt(K * b * c / a);
    case K_FIELD: return k == 0 ? K * b / (c * c) : k == 1 ? a * c * c / K : fsqrt(K * b / a);
    case K_GMV: return k == 0 ? fsqrt(K * G_ * b / c) : k == 1 ? a * a * c / (K * G_) : K * G_ * b / (a * a);
    case K_KEP: return k == 0 ? 2 * PI_ * fsqrt(b * b * b / (G_ * c)) : k == 1 ? fcbrt(G_ * c * a * a / (4 * PI_ * PI_)) : 4 * PI_ * PI_ * b * b * b / (G_ * a * a);
    case K_GP:  return k == 0 ? c * R_ * d / b : k == 1 ? c * R_ * d / a : k == 2 ? a * b / (R_ * d) : a * b / (c * R_);
    case K_BOYLE: return k == 0 ? c * d / b : k == 1 ? c * d / a : k == 2 ? a * b / d : a * b / c;
    case K_GAZ6: return k == 0 ? d * e * c / (h * b) : k == 1 ? d * e * c / (h * a) : k == 2 ? a * b * h / (d * e) : k == 3 ? a * b * h / (c * e) : k == 4 ? a * b * h / (c * d) : d * e * c / (a * b);
    case K_CARNOT: return k == 0 ? 100 * (1 - c / b) : k == 1 ? c / (1 - a / 100) : b * (1 - a / 100);
    case K_COND: return k == 0 ? b * c * d / e : k == 1 ? a * e / (c * d) : k == 2 ? a * e / (b * d) : k == 3 ? a * e / (b * c) : b * c * d / a;
    case K_STEF: return k == 0 ? SIG_ * b * c * c * c * c : k == 1 ? a / (SIG_ * c * c * c * c) : fsqrt(fsqrt(a / (SIG_ * b)));
    case K_SNELL: return k == 0 ? c * fsin(d * D2R_) / fsin(b * D2R_) : k == 1 ? fasin(c * fsin(d * D2R_) / a) / D2R_ : k == 2 ? a * fsin(b * D2R_) / fsin(d * D2R_) : fasin(a * fsin(b * D2R_) / c) / D2R_;
    case K_SPL: return k == 0 ? 10 * flog10(b / 1e-12) : 1e-12 * fexp10(a / 10);
    case K_DECAY: return k == 0 ? b * fexp(-c * d) : k == 1 ? a * fexp(c * d) : k == 2 ? fln(b / a) / d : fln(b / a) / c;
    case K_HINV: return k == 0 ? K / (b * c) : k == 1 ? K / (a * c) : K / (a * b);
    case K_PHOT: return k == 0 ? H_ * b - c : k == 1 ? (a + c) / H_ : H_ * b - a;
    case K_RYD: return k == 0 ? -13.6056931 / (b * b) : fsqrt(-13.6056931 / a);
    /* ---- chimie ---- */
    case K_PH:  return k == 0 ? -flog10(b) : fexp10(-a);
    case K_COMP14: return k == 0 ? K - b : K - a;
    case K_PHWA: return k == 0 ? 0.5 * (b - flog10(c)) : k == 1 ? 2 * a + flog10(c) : fexp10(b - 2 * a);
    case K_HH:  return k == 0 ? b + flog10(c / d) : k == 1 ? a - flog10(c / d) : k == 2 ? d * fexp10(a - b) : c / fexp10(a - b);
    case K_ZERO: return k == 0 ? b - c * d : k == 1 ? a + c * d : k == 2 ? (b - a) / d : (b - a) / c;
    case K_GK:  return k == 0 ? -R_ * b * fln(c) : k == 1 ? -a / (R_ * fln(c)) : fexp(-a / (R_ * b));
    case K_NERNST: return k == 0 ? b - 0.05916 / c * flog10(d) : k == 1 ? a + 0.05916 / c * flog10(d) : k == 2 ? 0.05916 * flog10(d) / (b - a) : fexp10((b - a) * c / 0.05916);
    case K_ARR: return k == 0 ? b * fexp(-c / (R_ * d)) : k == 1 ? a * fexp(c / (R_ * d)) : k == 2 ? R_ * d * fln(b / a) : c / (R_ * fln(b / a));
    case K_FARA: return k == 0 ? b * c * d / (e * F_) : k == 1 ? a * e * F_ / (c * d) : k == 2 ? a * e * F_ / (b * d) : k == 3 ? a * e * F_ / (b * c) : b * c * d / (a * F_);
  }
  return N;
}

/* ---------- Nombres : texte <-> double ---------- */
/* ~9 chiffres significatifs, style %g */
static void fmt_num(double x, char *o) {
  char *p = o;
  if (x != x) { memcpy(o, "erreur", 7); return; }
  if (x < 0) { *p++ = '-'; x = -x; }
  if (x > 1e308) { memcpy(p, "inf", 4); return; }
  if (x == 0) { *p++ = '0'; *p = 0; return; }
  int e = ifloor(flog10(x));
  double m = x / fp10i(e);
  if (m >= 10.0) { m /= 10.0; e++; }
  else if (m < 1.0) { m *= 10.0; e--; }
  uint32_t d = (uint32_t)(m * 1e8 + 0.5);
  if (d >= 1000000000u) { d /= 10; e++; }
  char dig[10];
  for (int i = 8; i >= 0; i--) { dig[i] = (char)('0' + d % 10); d /= 10; }
  int n = 9;
  while (n > 1 && dig[n - 1] == '0') n--;
  if (e >= -5 && e < 10) {
    if (e >= 0) {
      for (int i = 0; i <= e; i++) *p++ = i < n ? dig[i] : '0';
      if (n > e + 1) { *p++ = '.'; for (int i = e + 1; i < n; i++) *p++ = dig[i]; }
    } else {
      *p++ = '0'; *p++ = '.';
      for (int i = 0; i < -e - 1; i++) *p++ = '0';
      for (int i = 0; i < n; i++) *p++ = dig[i];
    }
  } else {
    *p++ = dig[0];
    if (n > 1) { *p++ = '.'; for (int i = 1; i < n; i++) *p++ = dig[i]; }
    *p++ = 'e';
    int ee = e;
    if (ee < 0) { *p++ = '-'; ee = -ee; }
    if (ee >= 100) *p++ = (char)('0' + ee / 100);
    if (ee >= 10) *p++ = (char)('0' + (ee / 10) % 10);
    *p++ = (char)('0' + ee % 10);
  }
  *p = 0;
}

/* "-12.5e-3" -> double ; retourne 0 si incomplet/invalide */
static int parse_num(const char *s, double *out) {
  int i = 0, neg = 0, any = 0, frac = 0, dec = 0;
  double m = 0;
  if (s[i] == '-') { neg = 1; i++; }
  for (; s[i] && s[i] != 'e'; i++) {
    if (s[i] == '.') { if (frac) return 0; frac = 1; }
    else if (s[i] >= '0' && s[i] <= '9') { any = 1; m = m * 10 + (s[i] - '0'); if (frac) dec++; }
    else return 0;
  }
  if (!any) return 0;
  int ex = 0, eneg = 0;
  if (s[i] == 'e') {
    int got = 0;
    i++;
    if (s[i] == '-') { eneg = 1; i++; }
    for (; s[i]; i++) {
      if (s[i] < '0' || s[i] > '9') return 0;
      got = 1; ex = ex * 10 + (s[i] - '0');
      if (ex > 400) ex = 400;
    }
    if (!got) return 0;
  }
  if (eneg) ex = -ex;
  ex -= dec;
  if (ex > 0) m *= fp10i(ex);
  else if (ex < 0) m /= fp10i(-ex);
  *out = neg ? -m : m;
  return 1;
}
#endif
