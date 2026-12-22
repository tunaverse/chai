#if defined(__APPLE__)
#  define SYM(name) _##name
#  define DATA .section __DATA,__const
#else
#  define SYM(name) name
#  define DATA .section .rodata
#endif

/* Written out rather than made by one macro, which would join its statements
   with ;, and that begins a comment in arm64 macOS's assembly. */
  DATA
  .p2align 4
  .globl SYM(petite_boot_start)
  .globl SYM(petite_boot_end)
SYM(petite_boot_start):
  .incbin "petite.boot"
SYM(petite_boot_end):

  DATA
  .p2align 4
  .globl SYM(scheme_boot_start)
  .globl SYM(scheme_boot_end)
SYM(scheme_boot_start):
  .incbin "scheme.boot"
SYM(scheme_boot_end):

  DATA
  .p2align 4
  .globl SYM(agent_boot_start)
  .globl SYM(agent_boot_end)
SYM(agent_boot_start):
  .incbin "agent.boot"
SYM(agent_boot_end):

#if defined(__ELF__)
  .section .note.GNU-stack,"",@progbits
#endif
