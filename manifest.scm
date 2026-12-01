(use-modules (gnu packages)
             (guix profiles))
(specifications->manifest
 '("guile" "guile-ares-rs" "guile-json" "guile-gcrypt" "guile-websocket" "bubblewrap" "make"
   "rust" "rust:cargo" "rust:tools" "gcc-toolchain" "coreutils" "bash-minimal"))
