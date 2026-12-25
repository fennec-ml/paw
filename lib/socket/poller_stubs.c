/* What a connection needs of the system: to read and to write without waiting, and to be told when either goes on. See poller.mli.
 *
 * None of this waits, so OCaml's lock is kept, and nothing is allocated. An error comes back as a negative number.
 */

#ifdef __linux__
#define _GNU_SOURCE
#include <sys/epoll.h>
#else
#include <sys/event.h>
#endif
#include <errno.h>
#include <fcntl.h>
#include <netinet/in.h>
#include <netinet/tcp.h>
#include <string.h>
#include <sys/socket.h>
#include <sys/uio.h>
#include <unistd.h>
#include <caml/alloc.h>
#include <caml/bigarray.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/unixsupport.h>

#define READABLE 1
#define WRITABLE 2
#define ENDED 4
#define AT_ONCE 256 /* and as many are there in poller.ml */

#ifndef MSG_NOSIGNAL
#define MSG_NOSIGNAL 0
#endif

static inline value result(ssize_t n) {
  if (n >= 0) return Val_long(n);
  return Val_long(errno == EWOULDBLOCK ? -EAGAIN : -errno);
}

value paw_poller_create(value unit) {
  (void)unit;
#ifdef __linux__
  int set = epoll_create1(EPOLL_CLOEXEC);
#else
  int set = kqueue();
  if (set >= 0) fcntl(set, F_SETFD, FD_CLOEXEC);
#endif
  if (set < 0) caml_uerror("poller", Nothing);
  return Val_int(set);
}

/* Once for as long as the socket is open. From then on each change is told once, and no more. */
value paw_poller_add(value v_set, value v_fd) {
  int set = Int_val(v_set), fd = Int_val(v_fd);
#ifdef __linux__
  struct epoll_event event = {.events = EPOLLIN | EPOLLOUT | EPOLLRDHUP | EPOLLET, .data.fd = fd};
  return result(epoll_ctl(set, EPOLL_CTL_ADD, fd, &event));
#else
  struct kevent event;
#ifdef SO_NOSIGPIPE
  int on = 1;
  setsockopt(fd, SOL_SOCKET, SO_NOSIGPIPE, &on, sizeof on);
#endif
  EV_SET(&event, fd, EVFILT_READ, EV_ADD | EV_CLEAR, 0, 0, 0);
  return result(kevent(set, &event, 1, NULL, 0, NULL));
#endif
}

/* After a write that was not taken. kqueue would tell of each piece that has arrived at the other side, so it is asked only now;
   epoll tells of nothing but this. */
value paw_poller_await_writable(value v_set, value v_fd) {
#ifdef __linux__
  (void)v_set; (void)v_fd;
  return Val_long(0);
#else
  struct kevent event;
  EV_SET(&event, Int_val(v_fd), EVFILT_WRITE, EV_ADD | EV_ONESHOT, 0, 0, 0);
  return result(kevent(Int_val(v_set), &event, 1, NULL, 0, NULL));
#endif
}

value paw_poller_remove(value v_set, value v_fd) {
  int set = Int_val(v_set), fd = Int_val(v_fd);
#ifdef __linux__
  return result(epoll_ctl(set, EPOLL_CTL_DEL, fd, NULL));
#else
  struct kevent event;
  EV_SET(&event, fd, EVFILT_WRITE, EV_DELETE, 0, 0, 0);
  kevent(set, &event, 1, NULL, 0, NULL); /* nearly always there is none */
  EV_SET(&event, fd, EVFILT_READ, EV_DELETE, 0, 0, 0);
  return result(kevent(set, &event, 1, NULL, 0, NULL));
#endif
}

/* For a socket that listens: that somebody is there is told once, also if they were before. Then it has to be asked for again. */
value paw_poller_once(value v_set, value v_fd) {
  int set = Int_val(v_set), fd = Int_val(v_fd);
#ifdef __linux__
  struct epoll_event event = {.events = EPOLLIN | EPOLLONESHOT, .data.fd = fd};
  if (epoll_ctl(set, EPOLL_CTL_MOD, fd, &event) == 0) return Val_long(0);
  return result(epoll_ctl(set, EPOLL_CTL_ADD, fd, &event));
#else
  struct kevent event;
  EV_SET(&event, fd, EVFILT_READ, EV_ADD | EV_ONESHOT, 0, 0, 0);
  return result(kevent(set, &event, 1, NULL, 0, NULL));
#endif
}

/* What has changed since the last time: a socket and what it is, one after the other. */
value paw_poller_changes(value v_set, value v_out) {
  int set = Int_val(v_set), n;
#ifdef __linux__
  struct epoll_event events[AT_ONCE];
  do n = epoll_wait(set, events, AT_ONCE, 0); while (n < 0 && errno == EINTR);
  for (int i = 0; i < n; i++) {
    uint32_t is = events[i].events;
    int now = (is & EPOLLIN ? READABLE : 0) | (is & EPOLLOUT ? WRITABLE : 0) | (is & (EPOLLRDHUP | EPOLLHUP | EPOLLERR) ? READABLE | ENDED : 0) |
              (is & (EPOLLHUP | EPOLLERR) ? WRITABLE : 0);
    Field(v_out, 2 * i) = Val_int(events[i].data.fd);
    Field(v_out, 2 * i + 1) = Val_int(now);
  }
#else
  struct kevent events[AT_ONCE];
  const struct timespec at_once = {0, 0};
  do n = kevent(set, NULL, 0, events, AT_ONCE, &at_once); while (n < 0 && errno == EINTR);
  for (int i = 0; i < n; i++) {
    int now = events[i].filter == EVFILT_READ ? READABLE | (events[i].flags & EV_EOF ? ENDED : 0) : WRITABLE;
    Field(v_out, 2 * i) = Val_int((int)events[i].ident);
    Field(v_out, 2 * i + 1) = Val_int(now);
  }
#endif
  return result(n);
}

/* The next connection, ready to be read and written without waiting. Where it comes from is written as 4 or 6, or 0 for a file, two bytes
   of the port, and the address. */
value paw_accept(value v_fd, value v_from) {
  union { struct sockaddr any; struct sockaddr_in four; struct sockaddr_in6 six; struct sockaddr_storage room; } from;
  socklen_t size = sizeof from;
  unsigned char *out = Bytes_val(v_from);
  int fd, on = 1;
#ifdef __linux__
  do fd = accept4(Int_val(v_fd), &from.any, &size, SOCK_NONBLOCK | SOCK_CLOEXEC); while (fd < 0 && errno == EINTR);
#else
  do fd = accept(Int_val(v_fd), &from.any, &size); while (fd < 0 && errno == EINTR);
  if (fd >= 0) {
    fcntl(fd, F_SETFD, FD_CLOEXEC);
    fcntl(fd, F_SETFL, O_NONBLOCK);
  }
#endif
  if (fd < 0) return result(fd);
  out[0] = 0;
  if (from.any.sa_family == AF_INET) {
    out[0] = 4;
    memcpy(out + 1, &from.four.sin_port, 2);
    memcpy(out + 3, &from.four.sin_addr, 4);
  } else if (from.any.sa_family == AF_INET6) {
    out[0] = 6;
    memcpy(out + 1, &from.six.sin6_port, 2);
    memcpy(out + 3, &from.six.sin6_addr, 16);
  }
  /* An answer may leave in several writes. The system would hold each back until the client has confirmed the one before (Nagle's
     algorithm), and the client delays that, for up to 100 ms on macOS and 40 ms on Linux. They leave in as few as they can already. */
  if (out[0] != 0) setsockopt(fd, IPPROTO_TCP, TCP_NODELAY, &on, sizeof on);
  return Val_int(fd);
}

value paw_receive(value v_fd, value v_into, value v_off, value v_len) {
  ssize_t n;
  do n = recv(Int_val(v_fd), (char *)Caml_ba_data_val(v_into) + Long_val(v_off), Long_val(v_len), MSG_DONTWAIT); while (n < 0 && errno == EINTR);
  return result(n);
}

/* A Cstruct is { buffer; off; len }. Of a long list this takes the beginning. */
value paw_send(value v_fd, value v_pieces) {
  struct iovec parts[64];
  struct msghdr message = {.msg_iov = parts};
  int count = 0;
  ssize_t n;
  for (; v_pieces != Val_emptylist && count < 64; v_pieces = Field(v_pieces, 1)) {
    value piece = Field(v_pieces, 0);
    if (Long_val(Field(piece, 2)) == 0) continue;
    parts[count].iov_base = (char *)Caml_ba_data_val(Field(piece, 0)) + Long_val(Field(piece, 1));
    parts[count++].iov_len = Long_val(Field(piece, 2));
  }
  if (count == 0) return Val_long(0);
  message.msg_iovlen = count;
  do n = sendmsg(Int_val(v_fd), &message, MSG_DONTWAIT | MSG_NOSIGNAL); while (n < 0 && errno == EINTR);
  return result(n);
}

/* The first [v_len] bytes of a buffer and then a whole string, from [v_from] on, which counts through both. They are OCaml's, and stay
   where they are since nothing else runs meanwhile. */
value paw_send_text(value v_fd, value v_first, value v_len, value v_second, value v_from) {
  struct iovec parts[2];
  struct msghdr message = {.msg_iov = parts};
  size_t from = Long_val(v_from), first = Long_val(v_len), second = caml_string_length(v_second);
  int count = 0;
  ssize_t n;
  if (from < first) {
    parts[count].iov_base = (char *)Bytes_val(v_first) + from;
    parts[count++].iov_len = first - from;
    from = first;
  }
  if (from - first < second) {
    parts[count].iov_base = (char *)String_val(v_second) + (from - first);
    parts[count++].iov_len = second - (from - first);
  }
  if (count == 0) return Val_long(0);
  message.msg_iovlen = count;
  do n = sendmsg(Int_val(v_fd), &message, MSG_DONTWAIT | MSG_NOSIGNAL); while (n < 0 && errno == EINTR);
  return result(n);
}

value paw_socket_failed(value v_errno, value v_what) { caml_unix_error(Int_val(v_errno), String_val(v_what), Nothing); return Val_unit; }
/* how the errors that are looked for come back from above */
value paw_socket_codes(value unit) {
  (void)unit;
  value codes = caml_alloc_tuple(3);
  Store_field(codes, 0, Val_int(-EAGAIN));
  Store_field(codes, 1, Val_int(-EPIPE));
  Store_field(codes, 2, Val_int(-ECONNRESET));
  return codes;
}
