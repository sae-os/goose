(observations (format 1)
  (edge "kernel" "elf" cargo "kernel/Cargo.toml" 1 1)
  (edge "host-tests" "elf" cargo "tools/host-tests/Cargo.toml" 1 1)
  ; ldso and libc share one owner.
  (edge "runtime" "runtime" source-import "userspace/ldso/src/main.rs" 30 1))
