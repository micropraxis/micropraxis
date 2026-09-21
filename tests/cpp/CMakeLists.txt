# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# This CMake file builds and registers the standalone C++ tests.
#
# These tests exercise the pure C++ core library directly, without going
# through R or Rcpp. This is useful because:
#
# - C++ logic can be tested quickly,
# - failures are easier to isolate from R package machinery,
# - the same core code can still be used by the R package,
# - tests can be run by standard C++ tooling and CI systems.
#
# The test framework used here is Catch2, which CMake downloads at configure
# time via FetchContent.

cmake_minimum_required(VERSION 3.14)

# Declare this CMake project.
#
# `CXX` means this project uses C++.
project(micropraxis_cpp_tests CXX)

# Require C++17 for the tests.
#
# This should match the standard used by the core library.
set(CMAKE_CXX_STANDARD 17)
set(CMAKE_CXX_STANDARD_REQUIRED ON)

# Add the core C++ library to this test build.
#
# `add_subdirectory()` tells CMake to descend into another directory that has
# its own `CMakeLists.txt`.
#
# The first argument is the source directory containing the core library's
# CMake file.
#
# The second argument is the build directory CMake should use for that
# subproject. This keeps the generated build files for the core library
# separate from the generated build files for the tests.
#
# After this call, the `micropraxis::core` target defined by the core library is
# available for the test executable to link against.
add_subdirectory(
    ${CMAKE_CURRENT_SOURCE_DIR}/../../src/core
    ${CMAKE_CURRENT_BINARY_DIR}/core_build
)

# Enable CMake's FetchContent module.
#
# FetchContent lets CMake download and build third-party dependencies as part
# of the configure/build process. Here we use it for Catch2, the C++ unit test
# framework.
include(FetchContent)

# Declare the Catch2 dependency.
#
# `GIT_REPOSITORY` tells CMake where to download Catch2 from.
#
# `GIT_TAG` pins the dependency to a specific release. Pinning the version is
# important for reproducibility, especially in CI.
FetchContent_Declare(
    Catch2
    GIT_REPOSITORY https://github.com/catchorg/Catch2.git
    GIT_TAG        v3.14.0
)

# Download Catch2 if necessary and make its CMake targets available.
#
# In particular, this provides the `Catch2::Catch2WithMain` target used below.
FetchContent_MakeAvailable(Catch2)

# Define the test executable.
#
# This project uses one executable per logical test suite. Another valid design
# would be to put all tests into one larger executable, but separate executables
# can make it easier to organize and run focused groups of tests.
#
# `tests/test_core.cpp` contains the actual Catch2 test cases.
add_executable(test_core
    tests/test_data.cpp
    tests/test_fit_aitchison.cpp
    tests/test_proportionality.cpp
    tests/test_proportionality_regressions.cpp
    tests/test_transforms.cpp
)

# Link the test executable to the libraries it needs.
#
# `micropraxis::core` is the core library being tested.
#
# `Catch2::Catch2WithMain` provides Catch2 plus a default `main()` function, so
# the test source files only need to define test cases.
#
# `PRIVATE` means these dependencies are only needed to build `test_core`; they
# are not propagated to anything else.
target_link_libraries(test_core
    PRIVATE
        micropraxis::core
        Catch2::Catch2WithMain
)

# Enable CTest support.
#
# CTest is CMake's built-in test runner. After configuring/building, tests can
# typically be run with:
#
#   ctest
include(CTest)

# Load Catch2's CMake integration helpers.
#
# This provides `catch_discover_tests()`, which asks Catch2 to enumerate the
# test cases compiled into the executable and registers them with CTest.
include(Catch)

# Register the Catch2 tests in `test_core` with CTest.
#
# This allows individual Catch2 test cases to appear as CTest tests, which is
# useful for local development and CI reporting.
catch_discover_tests(test_core)
