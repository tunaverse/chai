/* Ends a program at a chosen system call: DIE_AT is NAME:WHEN:COUNT, WHEN
   being before, after, or half for a write that gets only half its bytes. */
#define _GNU_SOURCE
#include <dlfcn.h>
#include <signal.h>
#include <spawn.h>
#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

static char name[32], when[16];
static int count;
static atomic_int calls;

/* The commands that the program starts must not die too. */
__attribute__((constructor)) static void read_request(void) {
  const char *request = getenv("DIE_AT");
  if (request) sscanf(request, "%31[^:]:%15[^:]:%d", name, when, &count);
  unsetenv("DIE_AT");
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

CALL(int, fsync, (int fd), (fd))
CALL(int, fdatasync, (int fd), (fd))
CALL(int, rename, (const char *from, const char *to), (from, to))
CALL(int, mkdir, (const char *path, mode_t mode), (path, mode))
CALL(int, unlink, (const char *path), (path))
CALL(int, posix_spawnp,
     (pid_t *pid, const char *file, const posix_spawn_file_actions_t *actions,
      const posix_spawnattr_t *attributes, char *const argv[], char *const envp[]),
     (pid, file, actions, attributes, argv, envp))
CALL(int, posix_spawn,
     (pid_t *pid, const char *file, const posix_spawn_file_actions_t *actions,
      const posix_spawnattr_t *attributes, char *const argv[], char *const envp[]),
     (pid, file, actions, attributes, argv, envp))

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
