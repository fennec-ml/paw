/* Whether a socket is open and nothing has come on it, without waiting: OCaml has no MSG_DONTWAIT, and one of io_uring blocks. */

#include <caml/mlvalues.h>
#include <sys/socket.h>
#include <errno.h>

CAMLprim value paw_socket_is_quiet(value fd)
{
  char next;
  ssize_t n = recv(Int_val(fd), &next, 1, MSG_PEEK | MSG_DONTWAIT);
  return Val_bool(n < 0 && (errno == EAGAIN || errno == EWOULDBLOCK));
}
