#include <limits.h>
#include <stdint.h>
#include <stdlib.h>
#ifdef __APPLE__
#include <mach-o/dyld.h>
#endif
#include "scheme.h"

extern char petite_boot_start[], petite_boot_end[];
extern char scheme_boot_start[], scheme_boot_end[];
extern char agent_boot_start[], agent_boot_end[];

int main(int argc, const char *argv[]) {
  Sscheme_init(0);
  Sregister_boot_file_bytes("petite", petite_boot_start, petite_boot_end - petite_boot_start);
  Sregister_boot_file_bytes("scheme", scheme_boot_start, scheme_boot_end - scheme_boot_start);
  Sregister_boot_file_bytes("agent", agent_boot_start, agent_boot_end - agent_boot_start);
  Sbuild_heap(argv[0], 0);
  char resolved[PATH_MAX];
#ifdef __APPLE__
  char own[PATH_MAX];
  uint32_t own_size = sizeof own;
  const char *self = _NSGetExecutablePath(own, &own_size) == 0 ? own : NULL;
#else
  const char *self = "/proc/self/exe";
#endif
  /* Chez gives scheme-start every argument but the first. */
  const char **arguments = malloc((argc + 2) * sizeof(char *));
  if (arguments == NULL) return 1;
  arguments[0] = argv[0];
  arguments[1] = self && realpath(self, resolved) ? resolved : argv[0];
  for (int i = 1; i <= argc; i++) arguments[i + 1] = argv[i];
  int status = Sscheme_start(argc + 1, arguments);
  Sscheme_deinit();
  return status;
}
