# `opus-sys` Portable Zero-Dependency ISO C11 Bootstrap Seed

`seed/opus-sys-seed.c` is a standalone, single-file ISO C11 amalgamation of the self-hosted zero-GC Opus-Sys compiler ([`sys/selfhost/opus_sys_sh.opi`](../sys/selfhost/opus_sys_sh.opi) + [`sys/std/`](../sys/std/)).

It requires **no Haskell, no Boehm GC, and no external runtime libraries** — only a standard C11 compiler (`cc`, `gcc`, or `clang`) and POSIX `libc`.

## 1-Line Bootstrap on Any Machine

```bash
cc -O2 -std=c11 -pthread seed/opus-sys-seed.c -o opus-sys-sh
```

Verify with strict warnings on GCC or Clang (0 warnings):

```bash
cc -O2 -std=c11 -Wall -Wextra -Wno-unused-parameter -pthread seed/opus-sys-seed.c -o opus-sys-sh
```

## Verify Byte-for-Byte Fixed Point

Use the seed-built binary to recompile the 19 Opus-Sys compiler & standard library source files from scratch and compare against `seed/opus-sys-seed.c`:

```bash
./opus-sys-sh build --emit-c sys/selfhost/opus_sys_sh.opi > /tmp/stage1.c
diff -u seed/opus-sys-seed.c /tmp/stage1.c && sha256sum seed/opus-sys-seed.c /tmp/stage1.c
```

## Regenerating the Seed After Compiler Changes

Default `build` uses fast native-multithreaded Split-C incremental compilation (`.opus-cache`), while `--emit-c` outputs the single-file amalgamation:

```bash
./opus-sys-sh build --cc clang sys/selfhost/opus_sys_sh.opi -o /tmp/opus-sys-next
/tmp/opus-sys-next build --emit-c sys/selfhost/opus_sys_sh.opi > seed/opus-sys-seed.c
```

## Properties

- **Version**: `opus-sys-sh 0.6.0` (Pure `var:Type` `$forall` + `$where` constraints + `Send`/`Sync` auto-traits + Native OS-thread Split-C CGU)
- **Warnings**: 0 warnings on GCC 13 and Clang 18 (`-O2 -std=c11 -Wall -Wextra -Wno-unused-parameter -pthread`)
- **Runtime dependencies**: `libc.so.6` only (0 GC)
- **Function pointers**: 0 (all Tier-2 effects such as `Alloc` are statically monomorphized, including across spawned OS threads)
- **Memory safety**: 0 bytes leaked under ASan/LSan across full 19-file self-compilation (both Single-C and native-threaded Split-C modes)
- **SHA-256**: `41394ed3aa134b66acbaa2445703e8a1767aa38614d8bb54cd0510f59a73387a`
