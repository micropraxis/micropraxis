# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# This CMake file defines the small standalone C++ "core" library.
#
# The goal of this library is to keep the C++ implementation separate from
# any R-specific glue code. That makes it easier to:
#
# - compile and test the C++ code outside of R,
# - reuse the same C++ code from the R package,
# - build lightweight C++ unit tests,
# - avoid depending on R/Rcpp when testing pure C++ logic.
#
# This library is header-only, so it is defined as an INTERFACE library.
# An INTERFACE library has no source files of its own; all properties set on
# it (include paths, compile definitions, compile options) are automatically
# propagated to any target that links against it.
#
# An alias target named `micropraxis::core` is also provided for cleaner
# linking from other CMake projects.
#
# This CMake file uses Eigen headers from the installed R package `RcppEigen`.
#
# This is useful because RcppEigen vendors Eigen headers inside the R package
# installation. Using those headers in standalone C++ builds helps ensure that
# the standalone C++ code sees the same Eigen headers as the R package build.

cmake_minimum_required(VERSION 3.14)

# Declare this CMake project.
#
# `CXX` means this project uses C++.
project(micropraxis_core CXX)

# Require C++17 for this library.
#
# This should match the C++ standard expected by the R package and by any
# tests that compile against this code.
set(CMAKE_CXX_STANDARD 17)
set(CMAKE_CXX_STANDARD_REQUIRED ON)

# ---------------------------------------------------------------------------
# Build options
# ---------------------------------------------------------------------------

# MICROPRAXIS_DEBUG -- optimize for debuggability rather than speed.
#
# Because this is a header-only library, there is nothing to compile here.
# These flags are propagated via INTERFACE to any target that links against
# this library (e.g. the test executable), which is where the template
# instantiations and inlined code actually get compiled.
#
# When ON, enables:
#   -O0                        no optimization -- values live where you expect them
#   -g                         full DWARF debug info for lldb and Instruments
#   -fno-omit-frame-pointer    keep the frame pointer so stack unwinding is reliable
#   -fno-inline                suppress inlining so call stacks are accurate
#   -fno-optimize-sibling-calls  prevent tail-call elision that hides frames
#
# When OFF (the default), a conventional release set is applied:
#   -O2              solid optimization without exotic transforms
#   -march=native    emit code tuned to the build machine's CPU
#   -DNDEBUG         suppress assert() at runtime
#   -DEIGEN_NO_DEBUG disable Eigen's internal assertion checks
option(MICROPRAXIS_DEBUG
    "Build with debug flags (-O0 -g etc.) suitable for lldb and Instruments"
    OFF
)

# MICROPRAXIS_EIGEN_MALLOC_CHECK -- enable Eigen's runtime heap-allocation guard.
#
# Defining EIGEN_RUNTIME_NO_MALLOC compiles in Eigen's allocation-tracking
# machinery. Checking is NOT active by default after this flag is set; you must
# call Eigen::internal::set_is_malloc_allowed(false) in your code or tests to
# actually forbid allocations for a given scope. Useful for auditing hot paths.
option(MICROPRAXIS_EIGEN_MALLOC_CHECK
    "Define EIGEN_RUNTIME_NO_MALLOC so Eigen heap allocations can be caught at runtime"
    OFF
)

# MICROPRAXIS_SIGNPOSTS -- compile in Apple os/signpost instrumentation.
#
# When ON, MICROPRAXIS_ENABLE_SIGNPOSTS is defined for any target that links to
# this library, so source files can guard signpost calls with:
#
#   #ifdef MICROPRAXIS_ENABLE_SIGNPOSTS
#   os_signpost_interval_begin(log, sid, "my interval");
#   #endif
option(MICROPRAXIS_SIGNPOSTS
    "Compile in Apple os/signpost instrumentation points"
    OFF
)

# Define the core C++ library as a header-only INTERFACE library.
#
# An INTERFACE library has no source files to compile. All properties attached
# to it with the INTERFACE keyword are forwarded to any target that links
# against it.
add_library(micropraxis_core INTERFACE)

# ---------------------------------------------------------------------------
# Compiler flags -- debug vs. release
#
# These are attached as INTERFACE properties so they propagate to consumers.
# ---------------------------------------------------------------------------
if(MICROPRAXIS_DEBUG)
  message(STATUS "micropraxis: debug build (-O0 -g -fno-omit-frame-pointer -fno-inline)")
  target_compile_options(micropraxis_core INTERFACE
        -O0
        -g
        -fno-omit-frame-pointer
        -fno-inline
        -fno-optimize-sibling-calls
    )
else()
  message(STATUS "micropraxis: release build (-O2 -march=native)")
  target_compile_options(micropraxis_core INTERFACE
        -O2
        -march=native
    )
  target_compile_definitions(micropraxis_core INTERFACE
        NDEBUG
        EIGEN_NO_DEBUG
    )
endif()

# ---------------------------------------------------------------------------
# Optional feature flags
# ---------------------------------------------------------------------------
if(MICROPRAXIS_EIGEN_MALLOC_CHECK)
  message(STATUS "micropraxis: Eigen runtime malloc checking enabled (EIGEN_RUNTIME_NO_MALLOC)")
  target_compile_definitions(micropraxis_core INTERFACE EIGEN_RUNTIME_NO_MALLOC)
endif()

if(MICROPRAXIS_SIGNPOSTS)
  message(STATUS "micropraxis: Apple os/signpost instrumentation enabled (MICROPRAXIS_ENABLE_SIGNPOSTS)")
  target_compile_definitions(micropraxis_core INTERFACE MICROPRAXIS_ENABLE_SIGNPOSTS)
endif()

# Tell CMake where to find this library's public header files.
#
# `INTERFACE` means: anything that links to this target gets these include
# directories. (There is no "self" to compile, so PRIVATE and PUBLIC are not
# valid keywords for an INTERFACE library.)
#
# `$<BUILD_INTERFACE:...>` is a CMake generator expression that restricts the
# path to builds from the source tree.
#
# In practical terms, this lets downstream code write includes such as:
#
#   #include "..."
#
# for headers located under this library's `include/` directory.
target_include_directories(micropraxis_core
    INTERFACE
        $<BUILD_INTERFACE:${CMAKE_CURRENT_SOURCE_DIR}/include>
)

# Find the `Rscript` executable.
#
# This is required because CMake needs to call into R to ask where the
# installed `RcppEigen` package is located.
#
# `REQUIRED` means configuration will fail immediately if `Rscript` cannot
# be found on the user's PATH.
find_program(RSCRIPT_EXECUTABLE Rscript REQUIRED)

# Ask R for the include directory of the installed `RcppEigen` package.
#
# The R expression:
#
#   system.file("include", package = "RcppEigen")
#
# returns the path to the package's `include/` directory.
#
# The command below also checks that the returned path is non-empty. If R cannot
# find the package, the command exits with a non-zero status so CMake can fail
# with a clear error message.
execute_process(
    COMMAND
        ${RSCRIPT_EXECUTABLE}
        --vanilla
        -e "p <- system.file('include', package = 'RcppEigen'); if (!nzchar(p)) quit(status = 1); cat(p)"
    OUTPUT_VARIABLE RCPPEIGEN_INCLUDE_DIR
    OUTPUT_STRIP_TRAILING_WHITESPACE
    RESULT_VARIABLE RCPPEIGEN_RESULT
)

# Validate that R successfully found the RcppEigen include directory.
#
# If the command failed, or if R returned an empty path, stop configuration
# with a clear error message.
#
# A common fix is to install RcppEigen in R with:
#
#   install.packages("RcppEigen")
if(NOT RCPPEIGEN_RESULT EQUAL 0 OR RCPPEIGEN_INCLUDE_DIR STREQUAL "")
  message(FATAL_ERROR "Could not find RcppEigen include directory. Install it in R with install.packages('RcppEigen').")
endif()

# Print the RcppEigen include path during CMake configuration.
#
# This is useful for confirming which Eigen headers are being used.
message(STATUS "Using Eigen headers from RcppEigen: ${RCPPEIGEN_INCLUDE_DIR}")

# Add the RcppEigen include directory to the core library.
#
# `INTERFACE` means anything linking to `micropraxis_core` can also include
# Eigen headers (e.g. with `#include <Eigen/Dense>`).
target_include_directories(micropraxis_core
    INTERFACE
        ${RCPPEIGEN_INCLUDE_DIR}
)

# Create a namespaced alias for the library.
#
# Instead of linking to the raw target name `micropraxis_core`, other CMake
# files can link to `micropraxis::core`.
#
# Namespaced target names are a common CMake convention and make it clearer
# that this is a project/library target rather than a system library.
add_library(micropraxis::core ALIAS micropraxis_core)
