/* AES-GCM (NIST SP 800-38D) with the instructions that ARM has for it, for nonces of 12 bytes, which is all that TLS uses.
 *
 * Nothing here depends on a secret in which memory it reads or which way it goes: there are no tables, and the tag is compared as a whole.
 * Eight blocks are encrypted at a time and go into the tag together, which is reduced once for all of them.
 *
 * A key is a string: the round keys of AES, then H^1 to H^8, by which the tag is computed. Bits are the other way round in those than in
 * the standard, so that bit i of a register belongs to x^i.
 */

#include <stdint.h>
#include <string.h>
#include <caml/mlvalues.h>

#define ROUND_KEYS 15
#define AT_ONCE 8
#define KEY_SIZE (16 * (ROUND_KEYS + AT_ONCE))

#if defined(__aarch64__) && (defined(__clang__) || defined(__GNUC__)) && !defined(__AARCH64EB__)
#define CAN_BE

#include <arm_neon.h>
#ifdef __linux__
#include <sys/auxv.h>
#include <asm/hwcap.h>
#endif

#ifdef __clang__
#define WITH_AES __attribute__((target("aes")))
#else
#define WITH_AES __attribute__((target("+crypto")))
#endif
#define INLINE static inline __attribute__((always_inline)) WITH_AES

typedef struct {
  uint8x16_t round[ROUND_KEYS], h[AT_ONCE];
  int rounds;
} gcm_key;

/* the 256 bits of a product that is not reduced yet; the middle belongs to x^64 */
typedef struct {
  uint8x16_t low, middle, high;
} product;

INLINE uint8x16_t times_low(uint8x16_t a, uint8x16_t b) {
  return vreinterpretq_u8_p128(vmull_p64((poly64_t)vgetq_lane_u64(vreinterpretq_u64_u8(a), 0), (poly64_t)vgetq_lane_u64(vreinterpretq_u64_u8(b), 0)));
}

INLINE uint8x16_t times_high(uint8x16_t a, uint8x16_t b) {
  return vreinterpretq_u8_p128(vmull_high_p64(vreinterpretq_p64_u8(a), vreinterpretq_p64_u8(b)));
}

INLINE void add_product(product *sum, uint8x16_t a, uint8x16_t b) {
  uint8x16_t swapped = vextq_u8(b, b, 8);
  sum->low = veorq_u8(sum->low, times_low(a, b));
  sum->high = veorq_u8(sum->high, times_high(a, b));
  sum->middle = veorq_u8(sum->middle, veorq_u8(times_low(a, swapped), times_high(a, swapped)));
}

/* x^128 is x^7 + x^2 + x + 1 */
INLINE uint8x16_t reduce(product p) {
  const uint8x16_t zero = vdupq_n_u8(0), by = vreinterpretq_u8_u64(vdupq_n_u64(0x87));
  uint8x16_t low = veorq_u8(p.low, vextq_u8(zero, p.middle, 8)), high = veorq_u8(p.high, vextq_u8(p.middle, zero, 8));
  uint8x16_t upper = times_high(high, by);
  low = veorq_u8(low, vextq_u8(zero, upper, 8));
  high = veorq_u8(high, vextq_u8(upper, zero, 8));
  return veorq_u8(low, times_low(high, by));
}

INLINE uint8x16_t times(uint8x16_t a, uint8x16_t b) {
  product p = {vdupq_n_u8(0), vdupq_n_u8(0), vdupq_n_u8(0)};
  add_product(&p, a, b);
  return reduce(p);
}

INLINE uint8x16_t encrypt(const gcm_key *k, uint8x16_t block) {
  for (int i = 0; i < k->rounds - 1; i++) block = vaesmcq_u8(vaeseq_u8(block, k->round[i]));
  return veorq_u8(vaeseq_u8(block, k->round[k->rounds - 1]), k->round[k->rounds]);
}

INLINE void load(gcm_key *k, value v_key, value v_rounds) {
  const uint8_t *key = Bytes_val(v_key);
  k->rounds = Int_val(v_rounds);
  for (int i = 0; i < ROUND_KEYS; i++) k->round[i] = vld1q_u8(key + 16 * i);
  for (int i = 0; i < AT_ONCE; i++) k->h[i] = vld1q_u8(key + 16 * (ROUND_KEYS + i));
}

INLINE uint8x16_t counter(uint32x4_t nonce, uint32_t n) { return vreinterpretq_u8_u32(vsetq_lane_u32(__builtin_bswap32(n), nonce, 3)); }

/* a part of a block, with zeros behind it */
INLINE uint8x16_t part(const uint8_t *from, size_t n) {
  uint8_t whole[16] = {0};
  memcpy(whole, from, n);
  return vld1q_u8(whole);
}

INLINE uint8x16_t into_tag(const gcm_key *k, uint8x16_t tag, uint8x16_t block) { return times(veorq_u8(tag, vrbitq_u8(block)), k->h[0]); }

/* what is to be done in one go through the bytes: opening takes two, since nothing is decrypted before the tag is known to be right */
enum { SEAL, CHECK, DECRYPT };

/* The tag, of what is encrypted, which means nothing after DECRYPT. [to] may be [from]. */
INLINE uint8x16_t crypt(int what, const gcm_key *k, const uint8_t *nonce_bytes, const uint8_t *more, size_t more_n, const uint8_t *from, uint8_t *to,
                        size_t n) {
  uint8x16_t tag = vdupq_n_u8(0);
  uint8_t first[16] = {0};
  memcpy(first, nonce_bytes, 12);
  const uint32x4_t nonce = vreinterpretq_u32_u8(vld1q_u8(first));
  const uint64_t sizes[2] = {__builtin_bswap64((uint64_t)more_n * 8), __builtin_bswap64((uint64_t)n * 8)};
  uint32_t count = 2;
  for (; more_n >= 16; more_n -= 16, more += 16) tag = into_tag(k, tag, vld1q_u8(more));
  if (more_n > 0) tag = into_tag(k, tag, part(more, more_n));
  for (; n >= 16 * AT_ONCE; n -= 16 * AT_ONCE, from += 16 * AT_ONCE, count += AT_ONCE) {
/* gcc does not unroll by itself with -O2, and then all blocks are in memory instead of registers: half as fast */
#define EACH _Pragma("GCC unroll 8") for (int j = 0; j < AT_ONCE; j++)
    uint8x16_t b[AT_ONCE], text[AT_ONCE];
    EACH text[j] = vld1q_u8(from + 16 * j);
    if (what != CHECK) {
      EACH b[j] = counter(nonce, count + j);
      for (int i = 0; i < k->rounds - 1; i++) {
        const uint8x16_t round = k->round[i];
        EACH b[j] = vaesmcq_u8(vaeseq_u8(b[j], round));
      }
      EACH {
        text[j] = veorq_u8(text[j], veorq_u8(vaeseq_u8(b[j], k->round[k->rounds - 1]), k->round[k->rounds]));
        vst1q_u8(to + 16 * j, text[j]);
      }
      to += 16 * AT_ONCE;
    }
    if (what != DECRYPT) {
      product sum = {vdupq_n_u8(0), vdupq_n_u8(0), vdupq_n_u8(0)};
      text[0] = veorq_u8(text[0], vrbitq_u8(tag));
      EACH add_product(&sum, vrbitq_u8(text[j]), k->h[AT_ONCE - 1 - j]);
      tag = reduce(sum);
    }
  }
  while (n > 0) {
    const size_t some = n < 16 ? n : 16;
    uint8x16_t text = part(from, some);
    if (what != CHECK) {
      uint8_t whole[16];
      vst1q_u8(whole, veorq_u8(text, encrypt(k, counter(nonce, count++))));
      memcpy(to, whole, some);
      text = part(whole, some);
      to += some;
    }
    if (what != DECRYPT) tag = into_tag(k, tag, text);
    from += some;
    n -= some;
  }
  tag = into_tag(k, tag, vreinterpretq_u8_u64(vld1q_u64(sizes)));
  return veorq_u8(vrbitq_u8(tag), encrypt(k, counter(nonce, 1)));
}

/* AES's own table, by the instruction: in a block of four times the same word the rows are not moved */
INLINE uint32_t substitute(uint32_t w) { return vgetq_lane_u32(vreinterpretq_u32_u8(vaeseq_u8(vreinterpretq_u8_u32(vdupq_n_u32(w)), vdupq_n_u8(0))), 0); }

WITH_AES static void expand(const uint8_t *secret, int words, uint8_t *key) {
  uint32_t w[4 * ROUND_KEYS] = {0};
  const int rounds = words + 6;
  uint32_t constant = 1;
  memcpy(w, secret, 4 * words);
  for (int i = words; i < 4 * (rounds + 1); i++) {
    uint32_t last = w[i - 1];
    if (i % words == 0) {
      last = substitute(last >> 8 | last << 24) ^ constant;
      constant = constant << 1 ^ (constant >> 7) * 0x11b;
    } else if (words > 6 && i % words == 4) last = substitute(last);
    w[i] = w[i - words] ^ last;
  }
  memcpy(key, w, sizeof w);
  gcm_key k;
  for (int i = 0; i < ROUND_KEYS; i++) k.round[i] = vld1q_u8(key + 16 * i);
  k.rounds = rounds;
  uint8x16_t h = vrbitq_u8(encrypt(&k, vdupq_n_u8(0))), power = h;
  for (int i = 0; i < AT_ONCE; i++, power = times(power, h)) vst1q_u8(key + 16 * (ROUND_KEYS + i), power);
}

WITH_AES static void seal(value v_key, value v_rounds, value v_nonce, value v_more, value v_from, value v_at, value v_to, value v_to_at, value v_tag_at,
                          value v_n) {
  gcm_key k;
  load(&k, v_key, v_rounds);
  uint8x16_t tag = crypt(SEAL, &k, Bytes_val(v_nonce), Bytes_val(v_more), caml_string_length(v_more), Bytes_val(v_from) + Long_val(v_at),
                         Bytes_val(v_to) + Long_val(v_to_at), Long_val(v_n));
  vst1q_u8(Bytes_val(v_to) + Long_val(v_tag_at), tag);
}

WITH_AES static int unseal(value v_key, value v_rounds, value v_nonce, value v_more, value v_from, value v_at, value v_tag_at, value v_to, value v_to_at,
                           value v_n) {
  gcm_key k;
  load(&k, v_key, v_rounds);
  const uint8_t *nonce = Bytes_val(v_nonce), *from = Bytes_val(v_from) + Long_val(v_at);
  uint8x16_t tag = crypt(CHECK, &k, nonce, Bytes_val(v_more), caml_string_length(v_more), from, NULL, Long_val(v_n));
  uint64x2_t differs = vreinterpretq_u64_u8(veorq_u8(tag, vld1q_u8(Bytes_val(v_from) + Long_val(v_tag_at))));
  if ((vgetq_lane_u64(differs, 0) | vgetq_lane_u64(differs, 1)) != 0) return 0;
  crypt(DECRYPT, &k, nonce, NULL, 0, from, Bytes_val(v_to) + Long_val(v_to_at), Long_val(v_n));
  return 1;
}
#endif

/* The size of a key, or 0 if this processor does not have the instructions. */
value paw_gcm_key_size(value unit) {
  (void)unit;
#ifdef CAN_BE
#ifdef __linux__
  unsigned long has = getauxval(AT_HWCAP);
  if (!(has & HWCAP_AES) || !(has & HWCAP_PMULL)) return Val_long(0);
#elif !defined(__APPLE__)
  return Val_long(0);
#endif
  return Val_long(KEY_SIZE);
#else
  return Val_long(0);
#endif
}

value paw_gcm_expand(value v_secret, value v_key) {
#ifdef CAN_BE
  expand(Bytes_val(v_secret), caml_string_length(v_secret) / 4, Bytes_val(v_key));
#else
  (void)v_secret; (void)v_key;
#endif
  return Val_unit;
}

value paw_gcm_seal(value key, value rounds, value nonce, value more, value from, value at, value to, value to_at, value tag_at, value n) {
#ifdef CAN_BE
  seal(key, rounds, nonce, more, from, at, to, to_at, tag_at, n);
#else
  (void)key; (void)rounds; (void)nonce; (void)more; (void)from; (void)at; (void)to; (void)to_at; (void)tag_at; (void)n;
#endif
  return Val_unit;
}

value paw_gcm_open(value key, value rounds, value nonce, value more, value from, value at, value tag_at, value to, value to_at, value n) {
#ifdef CAN_BE
  return Val_bool(unseal(key, rounds, nonce, more, from, at, tag_at, to, to_at, n));
#else
  (void)key; (void)rounds; (void)nonce; (void)more; (void)from; (void)at; (void)tag_at; (void)to; (void)to_at; (void)n;
  return Val_false;
#endif
}

/* for bytecode, which hands over more than five of them in an array */
value paw_gcm_seal_byte(value *a, int n) { (void)n; return paw_gcm_seal(a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7], a[8], a[9]); }
value paw_gcm_open_byte(value *a, int n) { (void)n; return paw_gcm_open(a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7], a[8], a[9]); }
