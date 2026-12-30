/* Ends a program at a chosen system call: DIE_AT is NAME:WHEN:COUNT, WHEN
   being before, after, or half for a write that gets only half its bytes.
   With FLOCK_AS_NFS, an exclusive flock of a file open only for reading
   fails, as it does there. With SYNC_LOG, each fsync appends the path of what
   it syncs to that file. SYNC_MS has an fsync of a folder take so long, and
   with SYNC_FILES that of a file too; with SYNC_NO_FOLDERS an fsync of a folder
   fails, as on some network file systems. */
#define _GNU_SOURCE
#include <dlfcn.h>
#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <spawn.h>
#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/file.h>
#include <sys/stat.h>
#include <sys/syscall.h>
#include <unistd.h>

static char name[32], when[16];
static int count, as_nfs;
static atomic_int calls;
static char sync_log[512];
static int sync_ms, sync_files, sync_no_folders, rename_ms;

/* The commands that the program starts must not die too. */
__attribute__((constructor)) static void read_request(void) {
  const char *request = getenv("DIE_AT");
  if (request) sscanf(request, "%31[^:]:%15[^:]:%d", name, when, &count);
  as_nfs = getenv("FLOCK_AS_NFS") != NULL;
  const char *log = getenv("SYNC_LOG");
  if (log) snprintf(sync_log, sizeof sync_log, "%s", log);
  unsetenv("SYNC_LOG");
  const char *ms = getenv("SYNC_MS");
  if (ms) sync_ms = atoi(ms);
  sync_files = getenv("SYNC_FILES") != NULL;
  sync_no_folders = getenv("SYNC_NO_FOLDERS") != NULL;
  const char *held = getenv("RENAME_MS");
  if (held) rename_ms = atoi(held);
  unsetenv("RENAME_MS");
  unsetenv("SYNC_MS");
  unsetenv("SYNC_FILES");
  unsetenv("SYNC_NO_FOLDERS");
  unsetenv("DIE_AT");
  unsetenv("FLOCK_AS_NFS");
  unsetenv("LD_PRELOAD");
}

static int chosen(const char *called) {
  return count && strcmp(called, name) == 0 && atomic_fetch_add(&calls, 1) + 1 == count;
}
static void die(void) { kill(getpid(), SIGKILL); for (;;) pause(); }

#define CALL(type, function, parameters, arguments)                         \
  type function parameters {                                                \
    static type(*real) parameters;                                          \
    if (!real) real = dlsym(RTLD_NEXT, #function);                          \
    int here = chosen(#function);                                           \
    if (here && strcmp(when, "before") == 0) die();                         \
    type result = real arguments;                                           \
    if (here) die();                                                        \
    return result;                                                          \
  }

int fsync(int fd) {
  static int (*real)(int);
  if (!real) real = dlsym(RTLD_NEXT, "fsync");
  if (sync_log[0]) {
    char link[64], line[1024];
    snprintf(link, sizeof link, "/proc/self/fd/%d", fd);
    ssize_t n = readlink(link, line, sizeof line - 1);
    if (n > 0) {
      line[n++] = '\n';
      int out = open(sync_log, O_WRONLY | O_APPEND | O_CREAT, 0600);
      if (out >= 0) {
        if (syscall(SYS_write, out, line, n) != n) abort();
        close(out);
      }
    }
  }
  struct stat s;
  int folder = fstat(fd, &s) == 0 && S_ISDIR(s.st_mode);
  if (folder && sync_no_folders) {
    errno = EINVAL;
    return -1;
  }
  if (sync_ms && (folder || sync_files)) usleep(1000 * sync_ms);
  int here = chosen("fsync");
  if (here && strcmp(when, "before") == 0) die();
  int result = real(fd);
  if (here) die();
  return result;
}
CALL(int, fdatasync, (int fd), (fd))
int rename(const char *from, const char *to) {
  static int (*real)(const char *, const char *);
  if (!real) real = dlsym(RTLD_NEXT, "rename");
  int here = chosen("rename");
  if (here && strcmp(when, "before") == 0) die();
  int result = real(from, to);
  if (rename_ms) usleep(1000 * rename_ms);
  if (here) die();
  return result;
}
CALL(int, mkdir, (const char *path, mode_t mode), (path, mode))
CALL(int, unlink, (const char *path), (path))
/* These come just before a command is started, and just after. */
CALL(int, posix_spawnattr_init, (posix_spawnattr_t *attributes), (attributes))
CALL(int, posix_spawnattr_destroy, (posix_spawnattr_t *attributes), (attributes))

ssize_t write(int fd, const void *bytes, size_t n) {
  static ssize_t (*real)(int, const void *, size_t);
  if (!real) real = dlsym(RTLD_NEXT, "write");
  struct stat s;
  int here = count && fstat(fd, &s) == 0 && S_ISREG(s.st_mode) && chosen("write");
  if (here && strcmp(when, "before") == 0) die();
  ssize_t result = real(fd, bytes, here && strcmp(when, "half") == 0 ? n / 2 : n);
  if (here) die();
  return result;
}

int flock(int fd, int operation) {
  static int (*real)(int, int);
  if (!real) real = dlsym(RTLD_NEXT, "flock");
  if (as_nfs && (operation & LOCK_EX) && (fcntl(fd, F_GETFL) & O_ACCMODE) == O_RDONLY) {
    errno = EBADF;
    return -1;
  }
  return real(fd, operation);
}
