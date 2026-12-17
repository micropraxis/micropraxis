# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Installs from GitHub or CRAN use R's default -O2, so this message is aimed
# at developers: devtools::load_all() and the devtools functions built on it
# compile at -O0 unless pkgbuild's extra flags are turned off. Without the
# message, the only symptom is that the C++ methods are mysteriously slow.
#
# The message suggests installing rather than turning off pkgbuild's extra
# flags (PKG_BUILD_EXTRA_FLAGS=false), for two reasons. Turning them off also
# drops -UNDEBUG, -Wall, and -pedantic, which developers usually want. And
# load_all() wouldn't recompile anyway: it skips the build when the sources
# are unchanged and would reuse the -O0 object files even if it didn't. An
# install builds from a fresh source tarball, so none of that applies.
check_compiler_optimization <- function() {
  if (!glue_compiled_with_optimization()) {
    startup_message_micropraxis(paste0(
      "micropraxis was compiled without compiler optimizations, so its ",
      "C++ code will run much more slowly than usual. This usually happens ",
      "when building with devtools (for example, `devtools::load_all()`), ",
      "which turns optimizations off by default. For full speed, install ",
      "the package (for example, with `devtools::install()`) and load it ",
      "with `library(micropraxis)`."
    ))
  }

  invisible()
}
