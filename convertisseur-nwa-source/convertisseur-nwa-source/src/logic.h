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
enum { K_PR, K_QU, K_P3, K_T3, K_SU, K_HA, K_HY, K_DI, K_SQ, K_PU2, K_EFF,
       K_RHO, K_XL, K_XC, K_RES, K_LIN, K_INV, K_QUC, K_S3, K_PHI, K_DB, K_DBM };

typedef struct {
  const char *name; uint8_t kind; uint8_t nv; double k;
  const char *n[4]; const char *u[4];
} Formula;
typedef struct { const char *name; uint8_t first, count; } Group;

static const Formula FORMULAS[] = {
  /* --- Base (0..10) --- */
  {"Ohm U=R*I", K_PR, 3, 0, {"U","R","I"}, {"V","ohm","A"}},
  {"P=U*I", K_PR, 3, 0, {"P","U","I"}, {"W","V","A"}},
  {"P=R*I^2", K_SQ, 3, 1, {"P","R","I"}, {"W","ohm","A"}},
  {"P=U^2/R", K_PU2, 3, 0, {"P","U","R"}, {"W","V","ohm"}},
  {"E=P*t (J)", K_PR, 3, 0, {"E","P","t"}, {"J","W","s"}},
  {"E=P*t (kWh)", K_PR, 3, 0, {"E","P","t"}, {"kWh","kW","h"}},
  {"Q=I*t (C)", K_PR, 3, 0, {"Q","I","t"}, {"C","A","s"}},
  {"Q=I*t (Ah)", K_PR, 3, 0, {"Q","I","t"}, {"Ah","A","h"}},
  {"E=U*Q batterie", K_PR, 3, 0, {"E","U","Q"}, {"Wh","V","Ah"}},
  {"Cout=P*t*prix", K_P3, 4, 0, {"Cout","P","t","prix"}, {"euro","kW","h","euro/kWh"}},
  {"Rendement", K_EFF, 3, 0, {"eta","Ps","Pe"}, {"%","W","W"}},
  /* --- Resistances (11..16) --- */
  {"R serie (0=absente)", K_SU, 4, 0, {"Rt","R1","R2","R3"}, {"ohm","ohm","ohm","ohm"}},
  {"R paral. (1e99=abs.)", K_HA, 4, 0, {"Rt","R1","R2","R3"}, {"ohm","ohm","ohm","ohm"}},
  {"Diviseur de tension", K_DI, 4, 0, {"Us","Ue","R1","R2"}, {"V","V","ohm","ohm"}},
  {"Diviseur de courant", K_DI, 4, 0, {"I1","I","R1","R2"}, {"A","A","ohm","ohm"}},
  {"R fil=rho*L/S", K_RHO, 4, 0, {"R","rho","L","S"}, {"ohm","ohm.mm2/m","m","mm2"}},
  {"Z=fsqrt(R^2+X^2)", K_HY, 3, 0, {"Z","R","X"}, {"ohm","ohm","ohm"}},
  /* --- Condensateurs / bobines (17..28) --- */
  {"C parallele", K_SU, 4, 0, {"Ct","C1","C2","C3"}, {"F","F","F","F"}},
  {"C serie (1e99=abs.)", K_HA, 4, 0, {"Ct","C1","C2","C3"}, {"F","F","F","F"}},
  {"L serie", K_SU, 4, 0, {"Lt","L1","L2","L3"}, {"H","H","H","H"}},
  {"L parallele", K_HA, 4, 0, {"Lt","L1","L2","L3"}, {"H","H","H","H"}},
  {"Q=C*U", K_PR, 3, 0, {"Q","C","U"}, {"C","F","V"}},
  {"E=C*U^2/2", K_SQ, 3, 0.5, {"E","C","U"}, {"J","F","V"}},
  {"E=L*I^2/2", K_SQ, 3, 0.5, {"E","L","I"}, {"J","H","A"}},
  {"XL=2*pi*f*L", K_XL, 3, 0, {"XL","f","L"}, {"ohm","Hz","H"}},
  {"XC=1/(2*pi*f*C)", K_XC, 3, 0, {"XC","f","C"}, {"ohm","Hz","F"}},
  {"Resonance LC", K_RES, 3, 0, {"f","L","C"}, {"Hz","H","F"}},
  {"tau=R*C", K_PR, 3, 0, {"tau","R","C"}, {"s","ohm","F"}},
  {"tau=L/R", K_QU, 3, 0, {"tau","L","R"}, {"s","H","ohm"}},
  /* --- Alternatif (29..39) --- */
  {"S=U*I", K_PR, 3, 0, {"S","U","I"}, {"VA","V","A"}},
  {"P=U*I*cosphi", K_P3, 4, 0, {"P","U","I","cosphi"}, {"W","V","A","1"}},
  {"Q=U*I*sinphi", K_P3, 4, 0, {"Q","U","I","sinphi"}, {"var","V","A","1"}},
  {"P=S*cosphi", K_PR, 3, 0, {"P","S","cosphi"}, {"W","VA","1"}},
  {"cosphi=P/S", K_QU, 3, 0, {"cosphi","P","S"}, {"1","W","VA"}},
  {"S^2=P^2+Q^2", K_HY, 3, 0, {"S","P","Q"}, {"VA","W","var"}},
  {"phi <-> cosphi", K_PHI, 2, 0, {"phi","cosphi"}, {"deg","1"}},
  {"Ueff=Umax/rac2", K_LIN, 2, 0.70710678118654752, {"Ueff","Umax"}, {"V","V"}},
  {"Upp=2*Umax", K_LIN, 2, 2, {"Upp","Umax"}, {"V","V"}},
  {"f=1/T", K_INV, 2, 1, {"f","T"}, {"Hz","s"}},
  {"w=2*pi*f", K_LIN, 2, 6.283185307179586, {"w","f"}, {"rad/s","Hz"}},
  /* --- Triphase / moteurs (40..46) --- */
  {"P=rac3*U*I*cosphi", K_T3, 4, 0, {"P","U","I","cosphi"}, {"W","V","A","1"}},
  {"S=rac3*U*I", K_S3, 3, 0, {"S","U","I"}, {"VA","V","A"}},
  {"U=rac3*V (etoile)", K_LIN, 2, SQRT3, {"U","V"}, {"V","V"}},
  {"I=rac3*J (triangle)", K_LIN, 2, SQRT3, {"I","J"}, {"A","A"}},
  {"ns=60*f/p", K_QUC, 3, 60, {"ns","f","p"}, {"tr/min","Hz","1"}},
  {"Pmeca=C*w", K_PR, 3, 0, {"P","C","w"}, {"W","Nm","rad/s"}},
  {"w=2*pi*n/60", K_LIN, 2, 0.10471975511965977, {"w","n"}, {"rad/s","tr/min"}},
  /* --- Decibels (47..49) --- */
  {"dB puissance", K_DB, 3, 10, {"dB","P2","P1"}, {"dB","W","W"}},
  {"dB tension", K_DB, 3, 20, {"dB","U2","U1"}, {"dB","V","V"}},
  {"dBm <-> mW", K_DBM, 2, 0, {"dBm","P"}, {"dBm","mW"}},
};
#define NFORMULAS ((int)(sizeof(FORMULAS) / sizeof(FORMULAS[0])))

static const Group GROUPS[] = {
  {"Base", 0, 11},
  {"Resistances", 11, 6},
  {"Condensateurs / bobines", 17, 12},
  {"Alternatif", 29, 11},
  {"Triphase / moteurs", 40, 7},
  {"Decibels", 47, 3},
};
#define NGROUPS 6

/* valeur de la variable k a partir des autres (v[i], i != k) */
static double solve(const Formula *f, int k, const double *v) {
  double a = v[0], b = v[1], c = v[2], d = v[3], K = f->k;
  switch (f->kind) {
    case K_PR:  return k == 0 ? b * c : k == 1 ? a / c : a / b;
    case K_QU:  return k == 0 ? b / c : k == 1 ? a * c : b / a;
    case K_P3:  return k == 0 ? b * c * d : k == 1 ? a / (c * d) : k == 2 ? a / (b * d) : a / (b * c);
    case K_T3:  return k == 0 ? SQRT3 * b * c * d : k == 1 ? a / (SQRT3 * c * d) : k == 2 ? a / (SQRT3 * b * d) : a / (SQRT3 * b * c);
    case K_SU:  return k == 0 ? b + c + d : k == 1 ? a - c - d : k == 2 ? a - b - d : a - b - c;
    case K_HA:  return k == 0 ? 1 / (1 / b + 1 / c + 1 / d) : k == 1 ? 1 / (1 / a - 1 / c - 1 / d) : k == 2 ? 1 / (1 / a - 1 / b - 1 / d) : 1 / (1 / a - 1 / b - 1 / c);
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
    case K_PHI: return k == 0 ? facos(b) * 180 / PI_ : fcos(a * PI_ / 180);
    case K_DB:  return k == 0 ? K * flog10(b / c) : k == 1 ? c * fexp10(a / K) : b / fexp10(a / K);
    case K_DBM: return k == 0 ? 10 * flog10(b) : fexp10(a / 10);
  }
  return 0;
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
