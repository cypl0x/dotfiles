/* familiar-mcp's C side: the system calls Lean's standard library has no
   binding for.  Lean's Std speaks TCP and UDP through libuv, not Unix-domain
   sockets; the bridge needs a connected AF_UNIX stream socket, poll(2) over
   it, standard input and an inotify watch, and non-blocking reads and writes.
   Everything else (framing, JSON, the bridge's state) is Lean.

   Conventions: a descriptor is an Int32 (-1: none).  A call that fails throws
   Lean's IO error for errno, so Lean sees `IO.Error.noFileOrDirectory`,
   `.resourceVanished`, ... and can match on them. */
#define _GNU_SOURCE
#include <lean/lean.h>
#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <signal.h>
#include <stdint.h>
#include <string.h>
#include <sys/inotify.h>
#include <sys/socket.h>
#include <sys/un.h>
#include <time.h>
#include <unistd.h>

static lean_obj_res io_errno(int err, char const *what) {
  lean_object *name = lean_mk_string(what);
  lean_object *e = lean_decode_io_error(err, name);
  lean_dec(name);
  return lean_io_result_mk_error(e);
}

static lean_obj_res io_ok_int(int32_t v) { return lean_io_result_mk_ok(lean_box_uint32((uint32_t)v)); }

/* A writer whose reader went away gets EPIPE, not a signal that kills it. */
LEAN_EXPORT lean_obj_res fmcp_init(void) {
  signal(SIGPIPE, SIG_IGN);
  return lean_io_result_mk_ok(lean_box(0));
}

/* A non-blocking stream socket connected to PATH. */
LEAN_EXPORT lean_obj_res fmcp_connect_unix(b_lean_obj_arg path) {
  char const *p = lean_string_cstr(path);
  struct sockaddr_un addr;
  memset(&addr, 0, sizeof addr);
  addr.sun_family = AF_UNIX;
  if (strlen(p) >= sizeof addr.sun_path) return io_errno(ENAMETOOLONG, p);
  strcpy(addr.sun_path, p);
  int fd = socket(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC, 0);
  if (fd < 0) return io_errno(errno, p);
  if (connect(fd, (struct sockaddr *)&addr, sizeof addr) < 0) {
    int err = errno;
    close(fd);
    return io_errno(err, p);
  }
  if (fcntl(fd, F_SETFL, fcntl(fd, F_GETFL) | O_NONBLOCK) < 0) {
    int err = errno;
    close(fd);
    return io_errno(err, p);
  }
  return io_ok_int(fd);
}

LEAN_EXPORT lean_obj_res fmcp_set_nonblocking(int32_t fd) {
  if (fcntl(fd, F_SETFL, fcntl(fd, F_GETFL) | O_NONBLOCK) < 0) return io_errno(errno, "fcntl");
  return lean_io_result_mk_ok(lean_box(0));
}

LEAN_EXPORT lean_obj_res fmcp_close(int32_t fd) {
  if (fd >= 0) close(fd);
  return lean_io_result_mk_ok(lean_box(0));
}

/* No more writes on FD; reads go on (a socket's half close). */
LEAN_EXPORT lean_obj_res fmcp_shutdown_write(int32_t fd) {
  if (fd >= 0) shutdown(fd, SHUT_WR);
  return lean_io_result_mk_ok(lean_box(0));
}

/* poll(2) on up to four descriptors (-1: unused) for the events EV0..EV3,
   waiting at most TIMEOUT milliseconds (-1: forever).  The four revents come
   back packed, 16 bits each, the first in the lowest bits.  An interrupted
   wait returns no events. */
LEAN_EXPORT lean_obj_res fmcp_poll4(int32_t fd0, int32_t fd1, int32_t fd2, int32_t fd3, uint16_t ev0,
                                    uint16_t ev1, uint16_t ev2, uint16_t ev3, int32_t timeout) {
  struct pollfd fds[4] = {{fd0, (short)ev0, 0}, {fd1, (short)ev1, 0}, {fd2, (short)ev2, 0}, {fd3, (short)ev3, 0}};
  int n = poll(fds, 4, timeout);
  if (n < 0) {
    if (errno == EINTR) return lean_io_result_mk_ok(lean_box_uint64(0));
    return io_errno(errno, "poll");
  }
  uint64_t r = 0;
  for (int i = 0; i < 4; i++) r |= ((uint64_t)(uint16_t)fds[i].revents) << (16 * i);
  return lean_io_result_mk_ok(lean_box_uint64(r));
}

/* Up to MAX bytes from FD: `some bytes`, `some empty` when nothing is there
   yet (a non-blocking descriptor), `none` at end of file. */
LEAN_EXPORT lean_obj_res fmcp_read(int32_t fd, uint32_t max) {
  lean_object *buf = lean_alloc_sarray(1, 0, max);
  ssize_t n;
  do n = read(fd, lean_sarray_cptr(buf), max);
  while (n < 0 && errno == EINTR);
  if (n < 0) {
    int err = errno;
    if (err == EAGAIN || err == EWOULDBLOCK) {
      lean_to_sarray(buf)->m_size = 0;
      lean_object *some = lean_alloc_ctor(1, 1, 0);
      lean_ctor_set(some, 0, buf);
      return lean_io_result_mk_ok(some);
    }
    lean_dec(buf);
    return io_errno(err, "read");
  }
  if (n == 0) {
    lean_dec(buf);
    return lean_io_result_mk_ok(lean_box(0));
  }
  lean_to_sarray(buf)->m_size = (size_t)n;
  lean_object *some = lean_alloc_ctor(1, 1, 0);
  lean_ctor_set(some, 0, buf);
  return lean_io_result_mk_ok(some);
}

/* Write DATA from byte OFF on to FD; the number of bytes written (0: the
   descriptor can't take more now). */
LEAN_EXPORT lean_obj_res fmcp_write(int32_t fd, b_lean_obj_arg data, uint64_t off) {
  size_t size = lean_sarray_size(data);
  if (off >= size) return lean_io_result_mk_ok(lean_box_uint64(0));
  ssize_t n;
  do n = write(fd, lean_sarray_cptr(data) + off, size - off);
  while (n < 0 && errno == EINTR);
  if (n < 0) {
    if (errno == EAGAIN || errno == EWOULDBLOCK) return lean_io_result_mk_ok(lean_box_uint64(0));
    return io_errno(errno, "write");
  }
  return lean_io_result_mk_ok(lean_box_uint64((uint64_t)n));
}

/* An inotify descriptor watching DIR for entries created or moved in, or -1
   when the directory can't be watched (it doesn't exist yet). */
LEAN_EXPORT lean_obj_res fmcp_watch_dir(b_lean_obj_arg dir) {
  int fd = inotify_init1(IN_NONBLOCK | IN_CLOEXEC);
  if (fd < 0) return io_ok_int(-1);
  if (inotify_add_watch(fd, lean_string_cstr(dir), IN_CREATE | IN_MOVED_TO | IN_ATTRIB) < 0) {
    close(fd);
    return io_ok_int(-1);
  }
  return io_ok_int(fd);
}

/* Drain an inotify descriptor: whether some event named NAME. */
LEAN_EXPORT lean_obj_res fmcp_watch_saw(int32_t fd, b_lean_obj_arg name) {
  char buf[4096] __attribute__((aligned(__alignof__(struct inotify_event))));
  char const *want = lean_string_cstr(name);
  uint8_t saw = 0;
  for (;;) {
    ssize_t n = read(fd, buf, sizeof buf);
    if (n <= 0) break;
    for (char *p = buf; p < buf + n;) {
      struct inotify_event *e = (struct inotify_event *)p;
      if (e->len > 0 && strcmp(e->name, want) == 0) saw = 1;
      p += sizeof(struct inotify_event) + e->len;
    }
  }
  return lean_io_result_mk_ok(lean_box(saw));
}

/* Monotonic milliseconds, for timeouts and backoff. */
LEAN_EXPORT lean_obj_res fmcp_now_ms(void) {
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return lean_io_result_mk_ok(lean_box_uint64((uint64_t)ts.tv_sec * 1000u + (uint64_t)(ts.tv_nsec / 1000000)));
}

/* The parent process's id: the agent that started the bridge. */
LEAN_EXPORT lean_obj_res fmcp_getppid(void) {
  return lean_io_result_mk_ok(lean_box_uint32((uint32_t)getppid()));
}

/* Whether FD is a terminal (stdin: a person, not an agent). */
LEAN_EXPORT lean_obj_res fmcp_isatty(int32_t fd) {
  return lean_io_result_mk_ok(lean_box(isatty(fd) ? 1 : 0));
}
