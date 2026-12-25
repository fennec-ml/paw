/* A number that is the same for the same bytes, and hardly ever for others. See responder.ml for what it is good for, and for what not.
 *
 * Sixteen bytes at a time go into one multiplication of which all 128 bits count, twice next to each other. It never reads beyond the end:
 * what is left over is copied first.
 */

#include <stdint.h>
#include <string.h>
#include <caml/mlvalues.h>

static inline uint64_t mix(uint64_t a, uint64_t b) {
  __uint128_t product = (__uint128_t)a * b;
  return (uint64_t)product ^ (uint64_t)(product >> 64);
}

static inline uint64_t word(const unsigned char *at) {
  uint64_t w;
  memcpy(&w, at, 8);
  return w;
}

value paw_hash(value v_text) {
  const uint64_t k0 = 0xa0761d6478bd642fULL, k1 = 0xe7037ed1a0b428dbULL, k2 = 0x8ebc6af09c88c6e3ULL, k3 = 0x589965cc75374cc3ULL;
  const unsigned char *at = (const unsigned char *)String_val(v_text);
  uintnat n = caml_string_length(v_text), left = n;
  uint64_t one = k0, two = k1;
  for (; left >= 32; left -= 32, at += 32) {
    one = mix(word(at) ^ k1, word(at + 8) ^ one);
    two = mix(word(at + 16) ^ k2, word(at + 24) ^ two);
  }
  unsigned char last[32] = {0};
  memcpy(last, at, left);
  one = mix(word(last) ^ k1, word(last + 8) ^ one);
  two = mix(word(last + 16) ^ k2, word(last + 24) ^ two);
  /* without the sign, and as many bits as an int of OCaml has */
  return Val_long((intnat)(mix(mix(one ^ k3, two ^ k0), (uint64_t)n ^ k3) >> 2));
}
