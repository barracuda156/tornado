/* System calls, SHA-1, DNS and libcurl for the engine. */
#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/signals.h>

#include <arpa/inet.h>
#include <ctype.h>
#include <errno.h>
#include <fcntl.h>
#include <netdb.h>
#include <net/if.h>
#include <net/route.h>
#include <netinet/in.h>
#include <poll.h>
#include <pthread.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>
#include <sys/mount.h>
#include <sys/param.h>
#include <sys/resource.h>
#include <sys/socket.h>
#include <sys/sysctl.h>
#include <sys/time.h>
#include <unistd.h>

#include <CommonCrypto/CommonDigest.h>
#include <CoreFoundation/CoreFoundation.h>
#include <CoreServices/CoreServices.h>
#include <IOKit/pwr_mgt/IOPMLib.h>
#include <curl/curl.h>
#include <mach/mach_time.h>

/* ---- time and system ---- */

value tn_now(value unit)
{
  static mach_timebase_info_data_t tb;
  if (tb.denom == 0) mach_timebase_info(&tb);
  return caml_copy_double((double)mach_absolute_time() * tb.numer / tb.denom / 1e9);
}

/* Changes at every restart: tells a crashed process from a crashed system. */
value tn_boot_time(value unit)
{
  struct timeval tv = {0, 0};
  size_t len = sizeof tv;
  int mib[2] = {CTL_KERN, KERN_BOOTTIME};
  sysctl(mib, 2, &tv, &len, NULL, 0);
  return caml_copy_int64(tv.tv_sec);
}

/* 0, or the OSStatus of the failure */
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wdeprecated-declarations"
value tn_trash(value path)
{
  char *p = strdup(String_val(path));
  OSStatus r;
  if (!p) return Val_int(-1);
  caml_enter_blocking_section();
  r = FSPathMoveObjectToTrashSync(p, NULL, kFSFileOperationDefaultOptions);
  caml_leave_blocking_section();
  free(p);
  return Val_int((int)r);
}
#pragma GCC diagnostic pop

value tn_free_space(value path)
{
  struct statfs s;
  if (statfs(String_val(path), &s) != 0) return caml_copy_int64(-1);
  return caml_copy_int64((int64_t)s.f_bavail * s.f_bsize);
}

/* The default limit is 256 open files. */
value tn_raise_fd_limit(value want)
{
  struct rlimit r;
  if (getrlimit(RLIMIT_NOFILE, &r) == 0 && r.rlim_cur < (rlim_t)Long_val(want)) {
    r.rlim_cur = Long_val(want);
    if (r.rlim_max != RLIM_INFINITY && r.rlim_cur > r.rlim_max) r.rlim_cur = r.rlim_max;
    setrlimit(RLIMIT_NOFILE, &r);
  }
  return Val_unit;
}

/* Hold off idle sleep while something is being transferred. */
value tn_keep_awake(value on)
{
  static IOPMAssertionID id;
  static int held;
  if (Bool_val(on) && !held) {
#if MAC_OS_X_VERSION_MIN_REQUIRED >= 1060
    held = IOPMAssertionCreateWithName(kIOPMAssertionTypeNoIdleSleep, kIOPMAssertionLevelOn,
                                       CFSTR("Tornado is downloading"), &id) == kIOReturnSuccess;
#else
    held = IOPMAssertionCreate(kIOPMAssertionTypeNoIdleSleep, kIOPMAssertionLevelOn, &id)
           == kIOReturnSuccess;
#endif
  } else if (!Bool_val(on) && held) {
    IOPMAssertionRelease(id);
    held = 0;
  }
  return Val_unit;
}

/* ---- files: 64-bit offsets, no exceptions; 0 or an errno ---- */

value tn_pwrite(value fd, value buf, value ofs, value len, value pos)
{
  const char *p = (const char *)Bytes_val(buf) + Long_val(ofs);
  size_t n = Long_val(len);
  off_t at = Int64_val(pos);
  while (n > 0) {
    ssize_t r = pwrite(Int_val(fd), p, n, at);
    if (r < 0) {
      if (errno == EINTR) continue;
      return Val_int(errno);
    }
    p += r; n -= r; at += r;
  }
  return Val_int(0);
}

/* -1: the file is too short */
value tn_pread(value fd, value buf, value ofs, value len, value pos)
{
  char *p = (char *)Bytes_val(buf) + Long_val(ofs);
  size_t n = Long_val(len);
  off_t at = Int64_val(pos);
  while (n > 0) {
    ssize_t r = pread(Int_val(fd), p, n, at);
    if (r < 0) {
      if (errno == EINTR) continue;
      return Val_int(errno);
    }
    if (r == 0) return Val_int(-1);
    p += r; n -= r; at += r;
  }
  return Val_int(0);
}

/* Closing a file with unwritten holes makes HFS+ fill them with zeros, which
   takes seconds per gigabyte: do it on a thread. */
static void *close_thread(void *arg)
{
  close((int)(intptr_t)arg);
  return NULL;
}

static int spawn(void *(*f)(void *), void *arg)
{
  pthread_t t;
  pthread_attr_t a;
  sigset_t all, old;
  int r;
  sigfillset(&all);
  pthread_attr_init(&a);
  pthread_attr_setdetachstate(&a, PTHREAD_CREATE_DETACHED);
  pthread_sigmask(SIG_SETMASK, &all, &old);
  r = pthread_create(&t, &a, f, arg);
  pthread_sigmask(SIG_SETMASK, &old, NULL);
  pthread_attr_destroy(&a);
  return r;
}

value tn_close_later(value fd)
{
  if (spawn(close_thread, (void *)(intptr_t)Int_val(fd)) != 0) close(Int_val(fd));
  return Val_unit;
}

/* ---- SHA-1; the context lives in an OCaml bytes ---- */

value tn_sha1_size(value unit) { return Val_int(sizeof(CC_SHA1_CTX)); }

value tn_sha1_init(value ctx)
{
  CC_SHA1_CTX c;
  CC_SHA1_Init(&c);
  memcpy(Bytes_val(ctx), &c, sizeof c);
  return Val_unit;
}

value tn_sha1_bytes(value ctx, value buf, value ofs, value len)
{
  CC_SHA1_CTX c;
  memcpy(&c, Bytes_val(ctx), sizeof c);
  CC_SHA1_Update(&c, Bytes_val(buf) + Long_val(ofs), (CC_LONG)Long_val(len));
  memcpy(Bytes_val(ctx), &c, sizeof c);
  return Val_unit;
}

/* Hash part of a file. 0, an errno, or -1 when the file is too short. */
value tn_sha1_file(value ctx, value fd, value pos, value len)
{
  static unsigned char tmp[131072];
  CC_SHA1_CTX c;
  size_t n = Long_val(len);
  off_t at = Int64_val(pos);
  memcpy(&c, Bytes_val(ctx), sizeof c);
  while (n > 0) {
    ssize_t r = pread(Int_val(fd), tmp, n < sizeof tmp ? n : sizeof tmp, at);
    if (r < 0) {
      if (errno == EINTR) continue;
      return Val_int(errno);
    }
    if (r == 0) return Val_int(-1);
    CC_SHA1_Update(&c, tmp, (CC_LONG)r);
    n -= r; at += r;
  }
  memcpy(Bytes_val(ctx), &c, sizeof c);
  return Val_int(0);
}

value tn_sha1_final(value ctx, value out)
{
  CC_SHA1_CTX c;
  memcpy(&c, Bytes_val(ctx), sizeof c);
  CC_SHA1_Final(Bytes_val(out), &c);
  return Val_unit;
}

/* ---- sockets: count, 0 at end of stream, -1 try later, -2 error ---- */

static value io_result(ssize_t r)
{
  if (r >= 0) return Val_long(r);
  if (errno == EAGAIN || errno == EWOULDBLOCK || errno == EINTR) return Val_int(-1);
  return Val_int(-2);
}

value tn_recv(value fd, value buf, value ofs, value len)
{
  return io_result(read(Int_val(fd), Bytes_val(buf) + Long_val(ofs), Long_val(len)));
}

value tn_send(value fd, value buf, value ofs, value len)
{
  return io_result(write(Int_val(fd), Bytes_val(buf) + Long_val(ofs), Long_val(len)));
}

/* ---- DNS on a thread; the reply is one atomic write to a pipe:
   id (4 bytes), count, then 17 bytes per address: length and address ---- */

#define DNS_MAX 8
#define DNS_REPLY (5 + DNS_MAX * 17)

struct dns_req { int id, fd; char host[256]; };

static void *dns_thread(void *arg)
{
  struct dns_req *r = arg;
  struct addrinfo hints, *res = NULL, *a;
  unsigned char m[DNS_REPLY];
  int n = 0;
  memset(m, 0, sizeof m);
  memset(&hints, 0, sizeof hints);
  hints.ai_socktype = SOCK_DGRAM;
  m[0] = r->id >> 24; m[1] = r->id >> 16; m[2] = r->id >> 8; m[3] = r->id;
  if (getaddrinfo(r->host, NULL, &hints, &res) == 0) {
    for (a = res; a && n < DNS_MAX; a = a->ai_next) {
      unsigned char *p = m + 5 + 17 * n;
      if (a->ai_family == AF_INET) {
        p[0] = 4;
        memcpy(p + 1, &((struct sockaddr_in *)a->ai_addr)->sin_addr, 4);
        n++;
      } else if (a->ai_family == AF_INET6) {
        p[0] = 16;
        memcpy(p + 1, &((struct sockaddr_in6 *)a->ai_addr)->sin6_addr, 16);
        n++;
      }
    }
    freeaddrinfo(res);
  }
  m[4] = n;
  while (write(r->fd, m, sizeof m) < 0 && errno == EINTR) ;
  free(r);
  return NULL;
}

value tn_dns_reply_size(value unit) { return Val_int(DNS_REPLY); }

value tn_dns_start(value fd, value id, value host)
{
  struct dns_req *r = calloc(1, sizeof *r);
  if (!r) return Val_false;
  r->fd = Int_val(fd);
  r->id = Int_val(id);
  strncpy(r->host, String_val(host), sizeof r->host - 1);
  if (spawn(dns_thread, r) != 0) { free(r); return Val_false; }
  return Val_true;
}

/* Push files to the platter on a thread, then reply like a DNS request. */
struct sync_req { int id, fd, n; char *paths[1]; };

static void *sync_thread(void *arg)
{
  struct sync_req *r = arg;
  unsigned char m[DNS_REPLY];
  int i;
  memset(m, 0, sizeof m);
  m[0] = r->id >> 24; m[1] = r->id >> 16; m[2] = r->id >> 8; m[3] = r->id;
  for (i = 0; i < r->n; i++) {
    int fd = open(r->paths[i], O_RDWR);
    if (fd >= 0) {
      if (fcntl(fd, F_FULLFSYNC) < 0) fsync(fd);
      close(fd);
    }
    free(r->paths[i]);
  }
  while (write(r->fd, m, sizeof m) < 0 && errno == EINTR) ;
  free(r);
  return NULL;
}

value tn_sync_start(value fd, value id, value paths)
{
  int i, n = Wosize_val(paths);
  struct sync_req *r = calloc(1, sizeof *r + n * sizeof(char *));
  if (!r) return Val_false;
  r->fd = Int_val(fd);
  r->id = Int_val(id);
  for (i = 0; i < n; i++)
    if ((r->paths[r->n] = strdup(String_val(Field(paths, i))))) r->n++;
  if (spawn(sync_thread, r) != 0) {
    for (i = 0; i < r->n; i++) free(r->paths[i]);
    free(r);
    return Val_false;
  }
  return Val_true;
}

/* ---- libcurl ---- */

#define SLOTS 256

struct transfer {
  CURL *h;
  int done, fd, first, ranged, http;
  int partial;           /* the reply was 206 */
  int no_range;          /* a request for a later part got the whole file */
  int hit_end, io_errno;
  int stream, paused;    /* kept in memory, taken away with tn_curl_take */
  CURLcode rc;
  long status;
  curl_off_t pos, end;   /* next byte to write; last byte wanted or -1 */
  curl_off_t total, length, range_start;
  char *etag, *modified, *disposition, *type;
  char *mem;
  size_t len, cap, max;
  struct curl_slist *headers;
  char err[CURL_ERROR_SIZE];
};

static CURLM *multi;
static struct transfer *slots[SLOTS];
static double curl_deadline = -1;

static struct { curl_socket_t fd; int what; } csock[SLOTS * 2];
static int ncsock;

static double mono(void)
{
  static mach_timebase_info_data_t tb;
  if (tb.denom == 0) mach_timebase_info(&tb);
  return (double)mach_absolute_time() * tb.numer / tb.denom / 1e9;
}

static int on_socket(CURL *h, curl_socket_t fd, int what, void *u, void *s)
{
  int i;
  for (i = 0; i < ncsock && csock[i].fd != fd; i++) ;
  if (what == CURL_POLL_REMOVE) {
    if (i < ncsock) csock[i] = csock[--ncsock];
  } else if (i < SLOTS * 2) {
    if (i == ncsock) ncsock++;
    csock[i].fd = fd;
    csock[i].what = what;
  }
  return 0;
}

static int on_timer(CURLM *m, long ms, void *u)
{
  curl_deadline = ms < 0 ? -1 : mono() + ms / 1000.0;
  return 0;
}

value tn_curl_init(value unit)
{
  curl_global_init(CURL_GLOBAL_ALL);
  multi = curl_multi_init();
  if (!multi) caml_failwith("curl_multi_init");
  curl_multi_setopt(multi, CURLMOPT_SOCKETFUNCTION, on_socket);
  curl_multi_setopt(multi, CURLMOPT_TIMERFUNCTION, on_timer);
  return Val_unit;
}

static void set_str(char **s, const char *p, size_t n)
{
  free(*s);
  while (n > 0 && isspace((unsigned char)*p)) p++, n--;
  while (n > 0 && isspace((unsigned char)p[n - 1])) n--;
  if ((*s = malloc(n + 1))) { memcpy(*s, p, n); (*s)[n] = 0; }
}

static size_t on_header(char *p, size_t size, size_t nmemb, void *u)
{
  struct transfer *t = u;
  size_t n = size * nmemb;
#define IS(name) (n > sizeof(name) - 1 && strncasecmp(p, name, sizeof(name) - 1) == 0)
#define VAL(name) p + sizeof(name) - 1, n - (sizeof(name) - 1)
  if (IS("HTTP/")) {               /* a new reply after a redirect */
    t->http = 1;
    t->total = t->length = t->range_start = -1;
    free(t->etag); free(t->modified); free(t->disposition); free(t->type);
    t->etag = t->modified = t->disposition = t->type = NULL;
  } else if (IS("etag:")) set_str(&t->etag, VAL("etag:"));
  else if (IS("last-modified:")) set_str(&t->modified, VAL("last-modified:"));
  else if (IS("content-disposition:")) set_str(&t->disposition, VAL("content-disposition:"));
  else if (IS("content-type:")) set_str(&t->type, VAL("content-type:"));
  else if (IS("content-range:")) {
    char *s = NULL;
    long long a, b, c;
    set_str(&s, VAL("content-range:"));
    if (s && sscanf(s, "bytes %lld-%lld/%lld", &a, &b, &c) == 3) t->range_start = a, t->total = c;
    else if (s && sscanf(s, "bytes %lld-%lld/", &a, &b) == 2) t->range_start = a;
    free(s);
  }
  return n;
}

/* Judge the reply when its body starts. */
static int accept_reply(struct transfer *t)
{
  curl_off_t len = -1;
  t->first = 0;
  curl_easy_getinfo(t->h, CURLINFO_RESPONSE_CODE, &t->status);
  curl_easy_getinfo(t->h, CURLINFO_CONTENT_LENGTH_DOWNLOAD_T, &len);
  t->length = len;
  if (!t->http) {
    if (len >= 0) t->total = t->pos + len;
    return 1;
  }
  if (t->status == 206) {
    if (t->range_start != t->pos) { t->no_range = 1; return 0; }
    t->partial = 1;
    return 1;
  }
  if (t->pos > 0 || (t->stream && t->ranged)) { t->no_range = 1; return 0; }
  t->total = len;
  if (!t->stream) t->end = -1;
  return 1;
}

static size_t on_file_data(char *p, size_t size, size_t nmemb, void *u)
{
  struct transfer *t = u;
  size_t n = size * nmemb, left;
  if (t->first && !accept_reply(t)) return 0;
  if (t->end >= 0 && t->pos + (curl_off_t)n > t->end + 1) {
    t->hit_end = 1;
    n = t->end + 1 > t->pos ? (size_t)(t->end + 1 - t->pos) : 0;
  }
  for (left = n; left > 0;) {
    ssize_t r = pwrite(t->fd, p, left, t->pos);
    if (r < 0) {
      if (errno == EINTR) continue;
      t->io_errno = errno;
      return 0;
    }
    p += r; left -= r; t->pos += r;
  }
  return t->hit_end ? 0 : n;
}

static size_t on_mem_data(char *p, size_t size, size_t nmemb, void *u)
{
  struct transfer *t = u;
  size_t n = size * nmemb;
  if (t->len + n > t->max) return 0;
  if (t->len + n > t->cap) {
    size_t cap = (t->len + n) * 2;
    char *m = realloc(t->mem, cap);
    if (!m) return 0;
    t->mem = m; t->cap = cap;
  }
  memcpy(t->mem + t->len, p, n);
  t->len += n;
  return n;
}

#define STREAM_MAX 524288

static size_t on_stream_data(char *p, size_t size, size_t nmemb, void *u)
{
  struct transfer *t = u;
  size_t n = size * nmemb, r;
  if (t->first && !accept_reply(t)) return 0;
  if (t->len + n > STREAM_MAX) { t->paused = 1; return CURL_WRITEFUNC_PAUSE; }
  if (t->end >= 0 && t->pos + (curl_off_t)n > t->end + 1) {
    t->hit_end = 1;
    n = t->end + 1 > t->pos ? (size_t)(t->end + 1 - t->pos) : 0;
  }
  r = on_mem_data(p, 1, n, t);
  t->pos += r;
  return t->hit_end ? 0 : r;
}

static void free_transfer(struct transfer *t)
{
  curl_slist_free_all(t->headers);
  free(t->etag); free(t->modified); free(t->disposition); free(t->type);
  free(t->mem);
  free(t);
}

/* { url; fd option (None: keep in memory); pos; stop (last byte or -1); ranged;
     validator; limit; agent; post; headers; local; stream }; a slot or -1 */
value tn_curl_start(value req)
{
  CAMLparam1(req);
  int i, local;
  struct transfer *t;
  CURL *h;
  value l;
  for (i = 0; i < SLOTS && slots[i]; i++) ;
  if (i == SLOTS || !(t = calloc(1, sizeof *t))) CAMLreturn(Val_int(-1));
  if (!(h = curl_easy_init())) { free(t); CAMLreturn(Val_int(-1)); }
  t->h = h;
  t->fd = Is_block(Field(req, 1)) ? Int_val(Field(Field(req, 1), 0)) : -1;
  t->pos = Int64_val(Field(req, 2));
  t->end = Int64_val(Field(req, 3));
  t->ranged = Bool_val(Field(req, 4));
  local = Bool_val(Field(req, 10));
  t->stream = Bool_val(Field(req, 11));
  t->first = 1;
  t->total = t->length = t->range_start = -1;
  curl_easy_setopt(h, CURLOPT_URL, String_val(Field(req, 0)));
  curl_easy_setopt(h, CURLOPT_PRIVATE, (char *)(intptr_t)i);
  curl_easy_setopt(h, CURLOPT_ERRORBUFFER, t->err);
  curl_easy_setopt(h, CURLOPT_NOSIGNAL, 1L);
  curl_easy_setopt(h, CURLOPT_FOLLOWLOCATION, 1L);
  curl_easy_setopt(h, CURLOPT_MAXREDIRS, 20L);
  curl_easy_setopt(h, CURLOPT_FAILONERROR, 1L);
  curl_easy_setopt(h, CURLOPT_CONNECTTIMEOUT, 30L);
  curl_easy_setopt(h, CURLOPT_USERAGENT, String_val(Field(req, 7)));
  curl_easy_setopt(h, CURLOPT_PROTOCOLS_STR, "http,https,ftp,ftps");
  curl_easy_setopt(h, CURLOPT_REDIR_PROTOCOLS_STR, "http,https,ftp,ftps");
  curl_easy_setopt(h, CURLOPT_HEADERFUNCTION, on_header);
  curl_easy_setopt(h, CURLOPT_HEADERDATA, t);
  curl_easy_setopt(h, CURLOPT_WRITEDATA, t);
  for (l = Field(req, 9); Is_block(l); l = Field(l, 1))
    t->headers = curl_slist_append(t->headers, String_val(Field(l, 0)));
  if (caml_string_length(Field(req, 8)) > 0) {
    curl_easy_setopt(h, CURLOPT_POSTFIELDSIZE, (long)caml_string_length(Field(req, 8)));
    curl_easy_setopt(h, CURLOPT_COPYPOSTFIELDS, String_val(Field(req, 8)));
    t->headers = curl_slist_append(t->headers, "Expect:");
  }
  if (t->fd < 0 && !t->stream) {
    t->max = 4 << 20;
    curl_easy_setopt(h, CURLOPT_WRITEFUNCTION, on_mem_data);
    curl_easy_setopt(h, CURLOPT_TIMEOUT, 60L);
    curl_easy_setopt(h, CURLOPT_ACCEPT_ENCODING, "");
    if (local) {     /* a device on the LAN: straight to it, and an error has a body too */
      t->max = 262144;
      curl_easy_setopt(h, CURLOPT_FOLLOWLOCATION, 0L);
      curl_easy_setopt(h, CURLOPT_PROXY, "");
      curl_easy_setopt(h, CURLOPT_FAILONERROR, 0L);
      curl_easy_setopt(h, CURLOPT_PROTOCOLS_STR, "http");
      curl_easy_setopt(h, CURLOPT_CONNECTTIMEOUT, 5L);
      curl_easy_setopt(h, CURLOPT_TIMEOUT, 10L);
    }
  } else {
    t->max = STREAM_MAX;
    curl_easy_setopt(h, CURLOPT_WRITEFUNCTION, t->stream ? on_stream_data : on_file_data);
    curl_easy_setopt(h, CURLOPT_BUFFERSIZE, 131072L);
    if (!t->stream) {   /* a stream may stand still because we do not take it */
      curl_easy_setopt(h, CURLOPT_LOW_SPEED_LIMIT, 1L);
      curl_easy_setopt(h, CURLOPT_LOW_SPEED_TIME, 45L);
    }
    /* one connection per part */
    curl_easy_setopt(h, CURLOPT_HTTP_VERSION, (long)CURL_HTTP_VERSION_1_1);
    if (t->ranged) {
      char r[64];
      const char *v = String_val(Field(req, 5));
      if (t->end >= 0) snprintf(r, sizeof r, "%lld-%lld", (long long)t->pos, (long long)t->end);
      else snprintf(r, sizeof r, "%lld-", (long long)t->pos);
      curl_easy_setopt(h, CURLOPT_RANGE, r);
      if (*v) {
        char *line = malloc(strlen(v) + 16);
        if (line) {
          sprintf(line, "If-Range: %s", v);
          t->headers = curl_slist_append(t->headers, line);
          free(line);
        }
      }
    }
    if (Long_val(Field(req, 6)) > 0)
      curl_easy_setopt(h, CURLOPT_MAX_RECV_SPEED_LARGE, (curl_off_t)Long_val(Field(req, 6)));
  }
  if (t->headers) curl_easy_setopt(h, CURLOPT_HTTPHEADER, t->headers);
  slots[i] = t;
  if (curl_multi_add_handle(multi, h) != CURLM_OK) {
    slots[i] = NULL;
    curl_easy_cleanup(h);
    free_transfer(t);
    CAMLreturn(Val_int(-1));
  }
  CAMLreturn(Val_int(i));
}

value tn_curl_free(value slot)
{
  struct transfer *t = slots[Int_val(slot)];
  if (t) {
    slots[Int_val(slot)] = NULL;
    curl_multi_remove_handle(multi, t->h);
    curl_easy_cleanup(t->h);
    free_transfer(t);
  }
  return Val_unit;
}

value tn_curl_pos(value slot) { return caml_copy_int64(slots[Int_val(slot)]->pos); }

/* has the body started? */
value tn_curl_started(value slot) { return Val_bool(!slots[Int_val(slot)]->first); }

value tn_curl_set_end(value slot, value end)
{
  slots[Int_val(slot)]->end = Int64_val(end);
  return Val_unit;
}

value tn_curl_set_limit(value slot, value limit)
{
  curl_easy_setopt(slots[Int_val(slot)]->h, CURLOPT_MAX_RECV_SPEED_LARGE,
                   (curl_off_t)Long_val(limit));
  return Val_unit;
}

/* Moves up to [len] bytes of a stream into [buf]; the number of them. */
value tn_curl_take(value slot, value buf, value ofs, value len)
{
  struct transfer *t = slots[Int_val(slot)];
  size_t n = Long_val(len);
  if (n > t->len) n = t->len;
  memcpy(Bytes_val(buf) + Long_val(ofs), t->mem, n);
  t->len -= n;
  memmove(t->mem, t->mem + n, t->len);
  if (t->paused && STREAM_MAX - t->len >= 131072) {
    t->paused = 0;
    curl_easy_pause(t->h, CURLPAUSE_CONT);
  }
  return Val_long(n);
}

/* The IPv4 address of the default gateway, 4 bytes, or "". */
value tn_gateway(value unit)
{
  CAMLparam0();
  CAMLlocal1(r);
  int mib[6] = { CTL_NET, PF_ROUTE, 0, AF_INET, NET_RT_FLAGS, RTF_GATEWAY };
  size_t len = 0;
  char *b = NULL, *p;
  r = caml_copy_string("");
  if (sysctl(mib, 6, NULL, &len, NULL, 0) == 0 && len > 0 && (b = malloc(len + 4096))) {
    len += 4096;
    if (sysctl(mib, 6, b, &len, NULL, 0) != 0) len = 0;
    for (p = b; p + sizeof(struct rt_msghdr) <= b + len;) {
      struct rt_msghdr *m = (struct rt_msghdr *)p;
      struct sockaddr_in *dst = NULL, *gw = NULL;
      char *a = (char *)(m + 1), *stop = p + m->rtm_msglen;
      int i;
      if (m->rtm_msglen == 0 || stop > b + len) break;
      for (i = 0; i < RTAX_MAX && a + 2 <= stop; i++) {
        struct sockaddr *s = (struct sockaddr *)a;
        if (!(m->rtm_addrs & (1 << i))) continue;
        if (i == RTAX_DST) dst = (struct sockaddr_in *)s;
        if (i == RTAX_GATEWAY) gw = (struct sockaddr_in *)s;
        a += s->sa_len > 0 ? ((s->sa_len + 3) & ~3) : 4;
      }
      if (dst && gw && (dst->sin_len < 8 || dst->sin_addr.s_addr == 0) && gw->sin_family == AF_INET
          && (char *)gw + 8 <= stop && (m->rtm_flags & RTF_UP)
#ifdef RTF_IFSCOPE
          && !(m->rtm_flags & RTF_IFSCOPE)
#endif
      ) {
        r = caml_alloc_initialized_string(4, (char *)&gw->sin_addr);
        break;
      }
      p = stop;
    }
  }
  free(b);
  CAMLreturn(r);
}

static value str(const char *s) { return caml_copy_string(s ? s : ""); }

value tn_curl_info(value slot)
{
  CAMLparam0();
  CAMLlocal2(r, s);
  struct transfer *t = slots[Int_val(slot)];
  char *url = NULL;
  int ok = (t->rc == CURLE_OK || t->hit_end) && !t->no_range && !t->io_errno;
  if (t->first && t->done && t->rc == CURLE_OK) {   /* an empty body */
    accept_reply(t);
    ok = !t->no_range;
  }
  if (t->status == 0) curl_easy_getinfo(t->h, CURLINFO_RESPONSE_CODE, &t->status);
  curl_easy_getinfo(t->h, CURLINFO_EFFECTIVE_URL, &url);
  r = caml_alloc_tuple(14);
  Store_field(r, 0, Val_bool(ok));
  Store_field(r, 1, Val_int(t->status));
  Store_field(r, 2, Val_int(t->io_errno));
  Store_field(r, 3, Val_bool(t->partial));
  Store_field(r, 4, Val_bool(t->no_range));
  s = caml_copy_int64(t->total); Store_field(r, 5, s);
  s = caml_copy_int64(t->pos); Store_field(r, 6, s);
  s = str(t->etag); Store_field(r, 7, s);
  s = str(t->modified); Store_field(r, 8, s);
  s = str(t->disposition); Store_field(r, 9, s);
  s = str(t->type); Store_field(r, 10, s);
  s = str(url); Store_field(r, 11, s);
  s = str(t->err[0] ? t->err : curl_easy_strerror(t->rc)); Store_field(r, 12, s);
  Store_field(r, 13, Val_bool(t->http));
  CAMLreturn(r);
}

value tn_curl_body(value slot)
{
  struct transfer *t = slots[Int_val(slot)];
  return caml_alloc_initialized_string(t->len, t->mem ? t->mem : "");
}

/* the next finished slot, or -1 */
value tn_curl_next_done(value unit)
{
  CURLMsg *m;
  int left;
  while ((m = curl_multi_info_read(multi, &left))) {
    if (m->msg == CURLMSG_DONE) {
      char *p = NULL;
      int i;
      CURLcode rc = m->data.result;
      curl_easy_getinfo(m->easy_handle, CURLINFO_PRIVATE, &p);
      i = (int)(intptr_t)p;
      slots[i]->done = 1;
      slots[i]->rc = rc;
      return Val_int(i);
    }
  }
  return Val_int(-1);
}

/* ---- the poll: our descriptors plus curl's ----
   events in: 1 read, 2 write; out: 1 readable, 2 writable, 4 error */

value tn_poll(value fds, value evs, value count, value timeout_ms)
{
  CAMLparam2(fds, evs);
  static struct pollfd *pf;
  static int cap;
  int n = Int_val(count), nc = ncsock, i, r, ms = Int_val(timeout_ms), running;
  if (n + nc > cap) {
    struct pollfd *p = realloc(pf, (n + nc + 64) * sizeof *pf);
    if (!p) caml_raise_out_of_memory();
    pf = p;
    cap = n + nc + 64;
  }
  for (i = 0; i < n; i++) {
    int e = Int_val(Field(evs, i));
    pf[i].fd = Int_val(Field(fds, i));
    pf[i].events = (e & 1 ? POLLIN : 0) | (e & 2 ? POLLOUT : 0);
    pf[i].revents = 0;
  }
  for (i = 0; i < nc; i++) {
    pf[n + i].fd = csock[i].fd;
    pf[n + i].events = (csock[i].what & CURL_POLL_IN ? POLLIN : 0)
                       | (csock[i].what & CURL_POLL_OUT ? POLLOUT : 0);
    pf[n + i].revents = 0;
  }
  if (curl_deadline >= 0) {
    double w = (curl_deadline - mono()) * 1000;
    int wi = w <= 0 ? 0 : (int)w + 1;
    if (ms < 0 || wi < ms) ms = wi;
  }
  caml_enter_blocking_section();
  r = poll(pf, n + nc, ms);
  caml_leave_blocking_section();
  for (i = 0; i < n; i++) {
    int re = r > 0 ? pf[i].revents : 0;
    Field(evs, i) = Val_int((re & POLLIN ? 1 : 0) | (re & POLLOUT ? 2 : 0)
                            | (re & (POLLERR | POLLHUP | POLLNVAL) ? 4 : 0));
  }
  for (i = 0; r > 0 && i < nc; i++) {
    int re = pf[n + i].revents;
    if (re)
      curl_multi_socket_action(multi, pf[n + i].fd,
                               (re & (POLLIN | POLLHUP) ? CURL_CSELECT_IN : 0)
                               | (re & POLLOUT ? CURL_CSELECT_OUT : 0)
                               | (re & (POLLERR | POLLNVAL) ? CURL_CSELECT_ERR : 0), &running);
  }
  if (curl_deadline >= 0 && mono() >= curl_deadline) {
    curl_deadline = -1;
    curl_multi_socket_action(multi, CURL_SOCKET_TIMEOUT, 0, &running);
  }
  CAMLreturn(Val_unit);
}
