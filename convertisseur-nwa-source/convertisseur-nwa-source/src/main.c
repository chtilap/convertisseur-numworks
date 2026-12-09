#include "eadk.h"
#include "logic.h"

const char eadk_app_name[] __attribute__((section(".rodata.eadk_app_name"))) = "Convertisseur";
const uint32_t eadk_api_level __attribute__((section(".rodata.eadk_api_level"))) = 0;

#define C_BG   0xFFFF
#define C_FG   0x0000
#define C_HDR  0xFDA6
#define C_SEL  0xFF52
#define C_GRAY 0x7BEF
#define C_RES  0x0400
#define C_ERR  0xF800

#define KEY_QUIT 100
#define SECTION_TITLE(s) (s==0?"Electricite":s==1?"Maths":s==2?"Geometrie":s==3?"Physique":"Chimie")

/* ---------- petits utilitaires ---------- */
static char *sc(char *d, const char *s) { while (*s) *d++ = *s++; *d = 0; return d; }
static int slen(const char *s) { int n = 0; while (s[n]) n++; return n; }
static char *sitoa(char *d, int v) {
  char t[12]; int n = 0;
  if (v == 0) t[n++] = '0';
  while (v > 0) { t[n++] = (char)('0' + v % 10); v /= 10; }
  while (n) *d++ = t[--n];
  *d = 0; return d;
}

static void rect(int x, int y, int w, int h, eadk_color_t c) {
  eadk_display_push_rect_uniform((eadk_rect_t){(uint16_t)x, (uint16_t)y, (uint16_t)w, (uint16_t)h}, c);
}
static void text(const char *s, int x, int y, eadk_color_t fg, eadk_color_t bg) {
  eadk_display_draw_string(s, (eadk_point_t){(uint16_t)x, (uint16_t)y}, false, fg, bg);
}
static void ltext(const char *s, int x, int y, eadk_color_t fg, eadk_color_t bg) {
  eadk_display_draw_string(s, (eadk_point_t){(uint16_t)x, (uint16_t)y}, true, fg, bg);
}
static void header(const char *l, const char *r) {
  rect(0, 0, 320, 18, C_HDR);
  text(l, 6, 2, C_FG, C_HDR);
  text(r, 314 - 7 * slen(r), 2, C_FG, C_HDR);
}

/* ---------- clavier : appui + repetition ---------- */
typedef struct { uint64_t prev; int rep; uint64_t t0, last; } Kb;

static int next_key(Kb *kb) {
  for (;;) {
    uint64_t s = eadk_keyboard_scan();
    uint64_t now = eadk_timing_millis();
    uint64_t nw = s & ~kb->prev;
    kb->prev = s;
    if (nw) {
      for (int k = 0; k < 64; k++) {
        if ((nw >> k) & 1) {
          kb->rep = k; kb->t0 = now; kb->last = now;
          if (k == eadk_key_home) return KEY_QUIT;
          return k;
        }
      }
    }
    if (kb->rep >= 0) {
      int r = kb->rep;
      if (!((s >> r) & 1)) kb->rep = -1;
      else if (now - kb->t0 > 400 && now - kb->last > 80 &&
               (r <= eadk_key_right || r == eadk_key_backspace)) {
        kb->last = now;
        return r;
      }
    }
    eadk_timing_msleep(20);
  }
}

/* edition d'un nombre au clavier ; retourne 1 si le texte a change */
static int edit_key(char *buf, int *len, int key) {
  int n = *len;
  char ch = 0;
  switch (key) {
    case eadk_key_zero: ch = '0'; break;
    case eadk_key_one: ch = '1'; break;
    case eadk_key_two: ch = '2'; break;
    case eadk_key_three: ch = '3'; break;
    case eadk_key_four: ch = '4'; break;
    case eadk_key_five: ch = '5'; break;
    case eadk_key_six: ch = '6'; break;
    case eadk_key_seven: ch = '7'; break;
    case eadk_key_eight: ch = '8'; break;
    case eadk_key_nine: ch = '9'; break;
    case eadk_key_dot:
    case eadk_key_comma: ch = '.'; break;
    case eadk_key_ee: ch = 'e'; break;
    case eadk_key_minus: ch = '-'; break;
    case eadk_key_backspace:
      if (n > 0) { buf[--n] = 0; *len = n; return 1; }
      return 0;
    default: return 0;
  }
  int has_e = 0, has_dot = 0;
  for (int i = 0; i < n; i++) { if (buf[i] == 'e') has_e = 1; if (buf[i] == '.' && !has_e) has_dot = 1; }
  if (ch == '-') {
    if (!(n > 0 && buf[n - 1] == 'e')) { /* bascule le signe du nombre */
      if (n > 0 && buf[0] == '-') { memmove(buf, buf + 1, (size_t)n); n--; }
      else if (n < 20) { memmove(buf + 1, buf, (size_t)n + 1); buf[0] = '-'; n++; }
      *len = n; return 1;
    } /* sinon : signe de l'exposant, ajoute apres 'e' */
  } else if (ch == '.') {
    if (has_dot || has_e) return 0;
  } else if (ch == 'e') {
    if (has_e || n == 0 || buf[n - 1] == '-') return 0;
  }
  if (n >= 20) return 0;
  buf[n++] = ch; buf[n] = 0; *len = n;
  return 1;
}

/* ---------- menu a liste ---------- */
/* retourne l'index choisi, -1 = retour, -2 = quitter */
static int menu(Kb *kb, const char *title, const char *const *it, int n, int *sel) {
  const int VIS = 12;
  int top = 0;
  rect(0, 0, 320, 240, C_BG);
  for (;;) {
    if (*sel < top) top = *sel;
    if (*sel >= top + VIS) top = *sel - VIS + 1;
    header(title, "");
    for (int i = 0; i < VIS; i++) {
      int y = 24 + i * 16;
      int idx = top + i;
      eadk_color_t bg = (idx == *sel) ? C_SEL : C_BG;
      rect(0, y, 320, 16, bg);
      if (idx < n) text(it[idx], 10, y + 1, C_FG, bg);
    }
    rect(0, 222, 320, 18, C_BG);
    text("OK: choisir   Retour: quitter", 6, 224, C_GRAY, C_BG);
    int k = next_key(kb);
    if (k == eadk_key_up && *sel > 0) (*sel)--;
    else if (k == eadk_key_down && *sel < n - 1) (*sel)++;
    else if (k == eadk_key_ok || k == eadk_key_exe) return *sel;
    else if (k == eadk_key_back) return -1;
    else if (k == KEY_QUIT) return -2;
  }
}

/* ---------- ecran de conversion d'unites ---------- */
static void draw_conv(const Cat *c, int ci, int cur, int top, const char *buf) {
  char l[40], r[16], *p;
  p = sc(l, "< "); p = sc(p, c->name); sc(p, " >");
  p = sitoa(r, ci + 1); p = sc(p, "/"); sitoa(p, NCATS);
  header(l, r);

  char line[40];
  p = sc(line, "Valeur: "); p = sc(p, buf); sc(p, "_");
  rect(0, 20, 320, 26, C_BG);
  ltext(line, 8, 24, C_FG, C_BG);
  rect(0, 47, 320, 1, C_GRAY);

  double v = 0, b = 0;
  int ok = parse_num(buf, &v);
  if (ok) b = to_base(&c->u[cur], v);
  const int VIS = 12;
  for (int i = 0; i < VIS; i++) {
    int y = 50 + i * 14;
    int idx = top + i;
    eadk_color_t bg = (idx == cur) ? C_SEL : C_BG;
    rect(0, y, 320, 14, bg);
    if (idx < c->n) {
      char val[40];
      text(c->u[idx].s, 8, y, C_FG, bg);
      if (!ok) sc(val, "--");
      else if (idx == cur) sc(val, buf);
      else fmt_num(from_base(&c->u[idx], b), val);
      text("=", 82, y, C_GRAY, bg);
      text(val, 96, y, C_FG, bg);
    }
  }
  rect(0, 222, 320, 18, C_BG);
  text("Haut/Bas: unite  Gauche/Droite: type", 6, 224, C_GRAY, C_BG);
}

static int screen_conv(Kb *kb) {
  int ci = 0, cur = 0, top = 0, len = 1;
  char buf[24] = "1";
  rect(0, 0, 320, 240, C_BG);
  for (;;) {
    const Cat *c = &CATS[ci];
    if (cur < top) top = cur;
    if (cur >= top + 12) top = cur - 11;
    draw_conv(c, ci, cur, top, buf);
    int k = next_key(kb);
    if (k == KEY_QUIT) return 1;
    if (k == eadk_key_back) return 0;
    if (k == eadk_key_up) { if (cur > 0) cur--; }
    else if (k == eadk_key_down) { if (cur < c->n - 1) cur++; }
    else if (k == eadk_key_left) { ci = (ci + NCATS - 1) % NCATS; cur = 0; top = 0; }
    else if (k == eadk_key_right) { ci = (ci + 1) % NCATS; cur = 0; top = 0; }
    else edit_key(buf, &len, k);
  }
}

/* ---------- ecran de formule ---------- */
/* copie le i-eme mot (separe par des espaces) de s dans o */
static void tok(const char *s, int i, char *o) {
  int n = 0;
  for (;;) {
    while (*s == ' ') s++;
    if (!*s) { o[0] = 0; return; }
    const char *p = s;
    while (*s && *s != ' ') s++;
    if (n == i) { int l = (int)(s - p); if (l > 15) l = 15; memcpy(o, p, (size_t)l); o[l] = 0; return; }
    n++;
  }
}

static void draw_formula(const Formula *f, int fi, int nf, int cur, int unk,
                         char buf[6][24], int ok, double res) {
  char l[48], r[16], *p;
  p = sc(l, "< "); p = sc(p, f->name); sc(p, " >");
  p = sitoa(r, fi + 1); p = sc(p, "/"); sitoa(p, nf);
  header(l, r);
  for (int i = 0; i < 6; i++) {
    int y = 22 + i * 28;
    eadk_color_t bg = (i == cur && i < f->nv) ? C_SEL : C_BG;
    rect(0, y, 320, 27, bg);
    if (i >= f->nv) continue;
    char nm[16], un[16], val[40];
    tok(f->vars, i, nm);
    tok(f->units, i, un);
    ltext(nm, 8, y + 4, C_FG, bg);
    text(un, 8 + 10 * slen(nm) + 8, y + 8, C_GRAY, bg);
    if (i == unk) {
      if (!ok) ltext("= ?", 134, y + 4, C_GRAY, bg);
      else if (res != res || res > 1e308 || res < -1e308) ltext("= erreur", 134, y + 4, C_ERR, bg);
      else { fmt_num(res, val); ltext("=", 134, y + 4, C_RES, bg); ltext(val, 150, y + 4, C_RES, bg); }
    } else {
      char *q = sc(val, buf[i]);
      if (i == cur) sc(q, "_");
      ltext(val, 150, y + 4, C_FG, bg);
    }
  }
  rect(0, 192, 320, 48, C_BG);
  text("Haut/Bas: variable   OK: inconnue", 6, 194, C_GRAY, C_BG);
  text("Gauche/Droite: autre formule", 6, 208, C_GRAY, C_BG);
  text("Retour: liste", 6, 222, C_GRAY, C_BG);
}

static int screen_formula(Kb *kb, const int *list, int nf, int *idxp) {
  int idx = *idxp, cur = 1, unk = 0;
  char buf[6][24];
  int len[6];
  for (int i = 0; i < 6; i++) { buf[i][0] = 0; len[i] = 0; }
  rect(0, 0, 320, 240, C_BG);
  for (;;) {
    const Formula *f = &FORMULAS[list[idx]];
    double v[6] = {0, 0, 0, 0, 0, 0};
    int ok = 1;
    for (int i = 0; i < f->nv; i++) if (i != unk && !parse_num(buf[i], &v[i])) ok = 0;
    double res = ok ? solve(f, unk, v) : 0;
    draw_formula(f, idx, nf, cur, unk, buf, ok, res);
    int k = next_key(kb);
    if (k == KEY_QUIT) return 1;
    if (k == eadk_key_back) { *idxp = idx; return 0; }
    if (k == eadk_key_up) { if (cur > 0) cur--; }
    else if (k == eadk_key_down) { if (cur < f->nv - 1) cur++; }
    else if (k == eadk_key_ok || k == eadk_key_exe) { unk = cur; }
    else if (k == eadk_key_left || k == eadk_key_right) {
      idx = (k == eadk_key_left) ? (idx + nf - 1) % nf : (idx + 1) % nf;
      cur = 1; unk = 0;
      for (int i = 0; i < 6; i++) { buf[i][0] = 0; len[i] = 0; }
    }
    else if (cur != unk) edit_key(buf[cur], &len[cur], k);
  }
}

/* sec : index de section (Electricite, Maths, ...) */
static int flow_formulas(Kb *kb, int sec) {
  const Section *S = &SECTIONS[sec];
  const char *gn[12];
  int g = 0;
  for (int i = 0; i < S->count; i++) gn[i] = GNAMES[S->first + i];
  for (;;) {
    int r = menu(kb, SECTION_TITLE(sec), gn, S->count, &g);
    if (r == -1) return 0;
    if (r == -2) return 1;
    int list[48], nf = 0;
    const char *fn[48];
    for (int i = 0; i < NFORMULAS && nf < 48; i++)
      if (FORMULAS[i].grp == S->first + g) { list[nf] = i; fn[nf] = FORMULAS[i].name; nf++; }
    int f = 0;
    for (;;) {
      int r2 = menu(kb, GNAMES[S->first + g], fn, nf, &f);
      if (r2 == -1) break;
      if (r2 == -2) return 1;
      if (screen_formula(kb, list, nf, &f)) return 1;
    }
  }
}

/* ---------- programme principal ---------- */
int main(int argc, char *argv[]) {
  (void)argc; (void)argv;
  Kb kb;
  kb.prev = eadk_keyboard_scan();
  kb.rep = -1; kb.t0 = 0; kb.last = 0;
  static const char *const items[] = {
    "Conversions d'unites", "Formules : Electricite", "Formules : Maths",
    "Formules : Geometrie", "Formules : Physique", "Formules : Chimie"};
  int sel = 0;
  for (;;) {
    int r = menu(&kb, "Convertisseur", items, 6, &sel);
    if (r < 0) return 0;
    if (r == 0) { if (screen_conv(&kb)) return 0; }
    else { if (flow_formulas(&kb, r - 1)) return 0; }
  }
}
