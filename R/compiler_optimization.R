# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Installs from GitHub or CRAN use R's default -O2, so this message is aimed
# at developers: devtools::load_all() and the devtools functions built on it
# compile at -O0 unless pkgbuild's extra flags are turned off. Without the
# message, the only symptom is that the C++ methods are mysteriously slow.
check_compiler_optimization <- function() {
  if (!glue_compiled_with_optimization()) {
    startup_message_micropraxis(paste0(
      "micropraxis was compiled without compiler optimizations, so its ",
      "C++ code will run much more slowly than usual. This usually happens ",
      "when building with devtools (for example, `devtools::load_all()`), ",
      "which turns optimizations off by default. To turn them on, set the ",
      "environment variable `PKG_BUILD_EXTRA_FLAGS=false` and recompile.\n"
    ))
  }

  invisible()
}
