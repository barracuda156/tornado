/* The arithmetic of encrypted peer connections: a 768-bit modular power and RC4.
   Not constant in time: this hides the protocol from routers, it does not keep secrets. */
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

#define N 24 /* limbs of 32 bits, the least significant first */
#define P_INV 0x95075bb5u /* -1 / P mod 2^32 */

static const unsigned char prime[96] = {
  0xff,0xff,0xff,0xff,0xff,0xff,0xff,0xff,0xc9,0x0f,0xda,0xa2,0x21,0x68,0xc2,0x34,
  0xc4,0xc6,0x62,0x8b,0x80,0xdc,0x1c,0xd1,0x29,0x02,0x4e,0x08,0x8a,0x67,0xcc,0x74,
  0x02,0x0b,0xbe,0xa6,0x3b,0x13,0x9b,0x22,0x51,0x4a,0x08,0x79,0x8e,0x34,0x04,0xdd,
  0xef,0x95,0x19,0xb3,0xcd,0x3a,0x43,0x1b,0x30,0x2b,0x0a,0x6d,0xf2,0x5f,0x14,0x37,
  0x4f,0xe1,0x35,0x6d,0x6d,0x51,0xc2,0x45,0xe4,0x85,0xb5,0x76,0x62,0x5e,0x7e,0xc6,
  0xf4,0x4c,0x42,0xe9,0xa6,0x3a,0x36,0x21,0x00,0x00,0x00,0x00,0x00,0x09,0x05,0x63
};

static uint32_t p[N], r1[N], r2[N]; /* P, R mod P, R^2 mod P; R = 2^768 */
static int ready;

static void load(uint32_t *a, const unsigned char *b)
{
  int i;
  for (i = 0; i < N; i++, b += 4)
    a[N - 1 - i] = (uint32_t)b[0] << 24 | (uint32_t)b[1] << 16 | (uint32_t)b[2] << 8 | b[3];
}

static void store(unsigned char *b, const uint32_t *a)
{
  int i;
  for (i = N - 1; i >= 0; i--) {
    *b++ = a[i] >> 24;
    *b++ = a[i] >> 16;
    *b++ = a[i] >> 8;
    *b++ = a[i];
  }
}

/* a - p when a and its carry are not below p */
static void reduce(uint32_t *a, uint32_t carry)
{
  uint32_t t[N];
  uint64_t borrow = 0;
  int i;
  for (i = 0; i < N; i++) {
    uint64_t d = (uint64_t)a[i] - p[i] - borrow;
    t[i] = (uint32_t)d;
    borrow = d >> 63;
  }
  if (carry || !borrow) memcpy(a, t, sizeof t);
}

/* a * b / R mod P */
static void mul(uint32_t *out, const uint32_t *a, const uint32_t *b)
{
  uint32_t t[N + 2];
  int i, j;
  memset(t, 0, sizeof t);
  for (i = 0; i < N; i++) {
    uint64_t c = 0;
    uint32_t m;
    for (j = 0; j < N; j++) {
      c += (uint64_t)a[j] * b[i] + t[j];
      t[j] = (uint32_t)c;
      c >>= 32;
    }
    c += t[N];
    t[N] = (uint32_t)c;
    t[N + 1] = (uint32_t)(c >> 32);
    m = t[0] * P_INV;
    c = ((uint64_t)m * p[0] + t[0]) >> 32;
    for (j = 1; j < N; j++) {
      c += (uint64_t)m * p[j] + t[j];
      t[j - 1] = (uint32_t)c;
      c >>= 32;
    }
    c += t[N];
    t[N - 1] = (uint32_t)c;
    t[N] = t[N + 1] + (uint32_t)(c >> 32);
  }
  memcpy(out, t, N * 4);
  reduce(out, t[N]);
}

static void init(void)
{
  int i, k;
  uint32_t c;
  load(p, prime);
  /* R mod P = 2^768 - P, as P is above 2^767 */
  c = 1;
  for (i = 0; i < N; i++) {
    r1[i] = ~p[i] + c;
    c = c && r1[i] == 0;
  }
  memcpy(r2, r1, sizeof r2);
  for (k = 0; k < 768; k++) {
    c = 0;
    for (i = 0; i < N; i++) {
      uint32_t x = r2[i];
      r2[i] = x << 1 | c;
      c = x >> 31;
    }
    reduce(r2, c);
  }
  ready = 1;
}

/* the base has 96 bytes, the highest first */
value tn_modexp(value base, value exponent)
{
  CAMLparam2(base, exponent);
  CAMLlocal1(r);
  uint32_t b[N], a[N], unit[N];
  int i, k, n = caml_string_length(exponent);
  if (!ready) init();
  load(b, (const unsigned char *)String_val(base));
  reduce(b, 0);
  mul(b, b, r2);
  memcpy(a, r1, sizeof a);
  for (i = 0; i < n; i++)
    for (k = 7; k >= 0; k--) {
      mul(a, a, a);
      if (Byte_u(exponent, i) >> k & 1) mul(a, a, b);
    }
  memset(unit, 0, sizeof unit);
  unit[0] = 1;
  mul(a, a, unit);
  r = caml_alloc_string(96);
  store(Bytes_val(r), a);
  CAMLreturn(r);
}

/* the state: a table of 256 bytes, then i and j */
static void rc4(unsigned char *s, unsigned char *d, long n)
{
  unsigned i = s[256], j = s[257];
  while (n-- > 0) {
    unsigned char a, b;
    i = (i + 1) & 255;
    a = s[i];
    j = (j + a) & 255;
    b = s[j];
    s[i] = b;
    s[j] = a;
    *d++ ^= s[(a + b) & 255];
  }
  s[256] = i;
  s[257] = j;
}

value tn_rc4(value state, value buf, value ofs, value len)
{
  rc4(Bytes_val(state), Bytes_val(buf) + Long_val(ofs), Long_val(len));
  return Val_unit;
}

/* the first 1024 bytes of the stream are not used */
value tn_rc4_key(value state, value key)
{
  unsigned char *s = Bytes_val(state), skip[1024];
  const unsigned char *k = (const unsigned char *)String_val(key);
  int i, j = 0, n = caml_string_length(key);
  for (i = 0; i < 256; i++) s[i] = i;
  for (i = 0; i < 256; i++) {
    unsigned char t = s[i];
    j = (j + t + k[i % n]) & 255;
    s[i] = s[j];
    s[j] = t;
  }
  s[256] = s[257] = 0;
  rc4(s, skip, sizeof skip);
  return Val_unit;
}

value tn_random(value buf)
{
  long i, n = caml_string_length(buf);
  uint32_t r = 0;
  for (i = 0; i < n; i++, r >>= 8) {
    if (!(i & 3)) r = arc4random();
    Bytes_val(buf)[i] = r;
  }
  return Val_unit;
}
