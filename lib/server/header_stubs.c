/* Writes headers behind each other as HTTP/1 has them: "name: value\r\n". See response_writer.ml.
 *
 * It takes a list of pairs of strings, allocates nothing, and returns where it has ended. If there is no room for all of them it writes
 * nothing, and returns how much there would have to be, as a negative number.
 *
 * What a visitor has written may be in a header. With a line break in it, it could say other headers, or an answer of its own. So a value
 * has a blank in place of CR, LF and NUL, and a name a hyphen in place of those, of blanks, of a colon and of all other control characters.
 */

#include <string.h>
#include <caml/mlvalues.h>

static inline int ends_value(unsigned char c) { return c == '\r' || c == '\n' || c == 0; }
static inline int ends_name(unsigned char c) { return c <= ' ' || c == ':' || c == 0x7f; }

value paw_put_headers(value v_into, value v_at, value v_headers) {
  unsigned char *at = Bytes_val(v_into) + Long_val(v_at);
  uintnat needed = 0;
  for (value l = v_headers; l != Val_emptylist; l = Field(l, 1))
    needed += caml_string_length(Field(Field(l, 0), 0)) + caml_string_length(Field(Field(l, 0), 1)) + 4;
  if (Long_val(v_at) + needed > caml_string_length(v_into)) return Val_long(-(intnat)needed);
  for (value l = v_headers; l != Val_emptylist; l = Field(l, 1)) {
    value name = Field(Field(l, 0), 0), content = Field(Field(l, 0), 1);
    const unsigned char *from = (const unsigned char *)String_val(name);
    uintnat n = caml_string_length(name);
    for (uintnat i = 0; i < n; i++) at[i] = ends_name(from[i]) ? '-' : from[i];
    at += n;
    *at++ = ':';
    *at++ = ' ';
    from = (const unsigned char *)String_val(content);
    n = caml_string_length(content);
    for (uintnat i = 0; i < n; i++) at[i] = ends_value(from[i]) ? ' ' : from[i];
    at += n;
    *at++ = '\r';
    *at++ = '\n';
  }
  return Val_long(at - Bytes_val(v_into));
}
