/* SHA-256 (FIPS 180-4) with the instructions that ARM has for it. */

#include <stdint.h>
#include <string.h>
#include <caml/mlvalues.h>

#if defined(__aarch64__) && (defined(__clang__) || defined(__GNUC__)) && !defined(__AARCH64EB__)
#define CAN_BE

#include <arm_neon.h>
#ifdef __linux__
#include <sys/auxv.h>
#include <asm/hwcap.h>
#endif

#ifdef __clang__
#define WITH_SHA __attribute__((target("sha2")))
#else
#define WITH_SHA __attribute__((target("+crypto")))
#endif

static const uint32_t constants[64] = {
  0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5, 0xd807aa98, 0x12835b01, 0x243185be,
  0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174, 0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa,
  0x5cb0a9dc, 0x76f988da, 0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967, 0x27b70a85,
  0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85, 0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3,
  0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070, 0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f,
  0x682e6ff3, 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2};

typedef struct {
  uint32x4_t abcd, efgh;
  uint8_t rest[64];
  size_t has;
  uint64_t all;
} sha;

WITH_SHA static void blocks(sha *s, const uint8_t *from, size_t count) {
  uint32x4_t abcd = s->abcd, efgh = s->efgh;
  for (; count > 0; count--, from += 64) {
    const uint32x4_t abcd_before = abcd, efgh_before = efgh;
    uint32x4_t w[4];
    for (int i = 0; i < 4; i++) w[i] = vreinterpretq_u32_u8(vrev32q_u8(vld1q_u8(from + 16 * i)));
    for (int i = 0; i < 16; i++) {
      const uint32x4_t now = vaddq_u32(w[i % 4], vld1q_u32(constants + 4 * i)), last = abcd;
      if (i < 12) w[i % 4] = vsha256su1q_u32(vsha256su0q_u32(w[i % 4], w[(i + 1) % 4]), w[(i + 2) % 4], w[(i + 3) % 4]);
      abcd = vsha256hq_u32(abcd, efgh, now);
      efgh = vsha256h2q_u32(efgh, last, now);
    }
    abcd = vaddq_u32(abcd, abcd_before);
    efgh = vaddq_u32(efgh, efgh_before);
  }
  s->abcd = abcd;
  s->efgh = efgh;
}

static void add(sha *s, const uint8_t *from, size_t n) {
  s->all += n;
  if (s->has > 0) {
    size_t some = n < 64 - s->has ? n : 64 - s->has;
    memcpy(s->rest + s->has, from, some);
    s->has += some;
    from += some;
    n -= some;
    if (s->has < 64) return;
    blocks(s, s->rest, 1);
    s->has = 0;
  }
  blocks(s, from, n / 64);
  s->has = n % 64;
  memcpy(s->rest, from + n - s->has, s->has);
}

static void finish(sha *s, uint8_t *to) {
  const uint64_t bits = __builtin_bswap64(s->all * 8);
  uint8_t end[72] = {0x80};
  size_t zeros = (s->has < 56 ? 56 : 120) - s->has;
  memcpy(end + zeros, &bits, 8);
  add(s, end, zeros + 8);
  vst1q_u8(to, vrev32q_u8(vreinterpretq_u8_u32(s->abcd)));
  vst1q_u8(to + 16, vrev32q_u8(vreinterpretq_u8_u32(s->efgh)));
}
#endif

value paw_sha256_is_here(value unit) {
  (void)unit;
#if defined(CAN_BE) && defined(__linux__)
  return Val_bool(getauxval(AT_HWCAP) & HWCAP_SHA2);
#elif defined(CAN_BE) && defined(__APPLE__)
  return Val_true;
#else
  return Val_false;
#endif
}

/* of two strings as if they were one */
value paw_sha256(value v_first, value v_second, value v_to) {
#ifdef CAN_BE
  static const uint32_t start[8] = {0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19};
  sha s = {.abcd = vld1q_u32(start), .efgh = vld1q_u32(start + 4)};
  add(&s, Bytes_val(v_first), caml_string_length(v_first));
  add(&s, Bytes_val(v_second), caml_string_length(v_second));
  finish(&s, Bytes_val(v_to));
#else
  (void)v_first; (void)v_second; (void)v_to;
#endif
  return Val_unit;
}
