check:
    #!/usr/bin/env -S Rscript --vanilla
    # Disable the "checking for future file timestamps" check. Doesn't work on
    # my laptop.
    Sys.setenv('_R_CHECK_SYSTEM_CLOCK_' = 0)
    Sys.setenv(CXXFLAGS = "-O2 -g -march=native")
    Sys.setenv(PKG_CXXFLAGS = "-O2 -g -march=native")
    print(Sys.getenv("CXXFLAGS"))
    options(pkgbuild.compile.flags = FALSE)
    devtools::check(cran = FALSE)

clean_dll:
    #!/usr/bin/env -S Rscript --vanilla
    devtools::clean_dll()

clean_test_cpp_builds:
    rm -rf tests/cpp/build-*

# When you need to compile for tests, but still need code to be fast
compile_O2_debug_native:
    #!/usr/bin/env bash
    set -euxo pipefail

    Rscript --vanilla -e '
    Sys.setenv(CXXFLAGS = "-O2 -g -march=native")
    Sys.setenv(PKG_CXXFLAGS = "-O2 -g -march=native")
    print(Sys.getenv("CXXFLAGS"))
    pkgbuild::compile_dll(debug = FALSE)
    '

compile_O2_debug_native_and_clean: clean_dll
    #!/usr/bin/env bash
    set -euxo pipefail

    Rscript --vanilla -e '
    Sys.setenv(CXXFLAGS = "-O2 -g -march=native")
    Sys.setenv(PKG_CXXFLAGS = "-O2 -g -march=native")
    print(Sys.getenv("CXXFLAGS"))
    pkgbuild::compile_dll(debug = FALSE)
    '

document:
    #!/usr/bin/env -S Rscript --vanilla
    devtools::document()

generate_lee_pkg_data:
    #!/usr/bin/env bash
    set -euxo pipefail

    Rscript --vanilla ./data-raw/lee/generate_lee_pkg_data.R

generate_lee_phylum_test_data:
    #!/usr/bin/env bash
    set -euxo pipefail

    Rscript --vanilla ./data-raw/lee/generate_lee_phylum_test_data.R

generate_moving_pictures_data:
    #!/usr/bin/env bash
    set -euxo pipefail

    Rscript --vanilla ./data-raw/moving_pictures/create_data.R

generate_probiotics_data:
    #!/usr/bin/env bash
    set -euxo pipefail

    Rscript --vanilla ./data-raw/probiotics.R

generate_all_data: generate_lee_pkg_data generate_lee_phylum_test_data generate_moving_pictures_data generate_probiotics_data
    #!/usr/bin/env bash
    set -euo pipefail

    printf "done!"

lint:
    #!/usr/bin/env -S Rscript --vanilla
    pkgload::load_all()
    lintr::lint_package(path = ".")

load_all:
    #!/usr/bin/env -S Rscript --vanilla
    devtools::load_all()

coverage:
    #!/usr/bin/env -S Rscript --vanilla
    covr::report(
      x = covr::package_coverage(),
      file = "_coverage/pkg_coverage.html",
      browse = FALSE
    )

build_tests_cpp:
    #!/usr/bin/env bash
    set -euxo pipefail

    cd tests/cpp
    cmake -B build-debug -DMICROPRAXIS_DEBUG=ON -DCMAKE_EXPORT_COMPILE_COMMANDS=ON
    cmake --build build-debug

# Basic test, with document first. VERY SLOW, unless compiled with O2 first.
test: document
    #!/usr/bin/env -S Rscript --vanilla
    devtools::test()

test_lldb:
    #!/usr/bin/env bash
    set -euo pipefail

    printf "\n\n"
    printf "Run: R -d lldb\n"
    printf "Then set whatever breakpoints you may need,"
    printf " like\nb malloc_error_break to catch weird R memory errors.\n"
    printf "Then use 'run' to actually start R.\n"
    printf "Then use devtools::test() to run the tests."
    printf "\n\n"

# Ensures C++ code is compiled to be fast before tests
test_O2_debug_native_clean_and_recompile: clean_dll compile_O2_debug_native document
    #!/usr/bin/env -S Rscript --vanilla
    devtools::test()

test_O2_debug_native: compile_O2_debug_native document
    #!/usr/bin/env -S Rscript --vanilla
    devtools::test()

test_cpp: build_tests_cpp
    #!/usr/bin/env bash
    set -euxo pipefail

    cd tests/cpp/build-debug && ctest --output-on-failure

test_cpp_lldb: build_tests_cpp
    #!/usr/bin/env bash
    set -euxo pipefail

    lldb -- tests/cpp/build-debug/test_core

test_cpp_malloc:
    #!/usr/bin/env bash
    set -euxo pipefail

    cd tests/cpp
    cmake -B build-malloc -DMICROPRAXIS_DEBUG=ON -DMICROPRAXIS_EIGEN_MALLOC_CHECK=ON
    cmake --build build-malloc
    cd build-malloc && ctest --output-on-failure

test_cpp_signposts:
    #!/usr/bin/env bash
    set -euxo pipefail

    cd tests/cpp
    cmake -B build-signposts -DMICROPRAXIS_DEBUG=ON -DMICROPRAXIS_SIGNPOSTS=ON
    cmake --build build-signposts
    cd build-signposts && ctest --output-on-failure

test_file file_id:
    #!/usr/bin/env -S Rscript --vanilla
    pkgload::load_all()
    devtools::document()
    testthat::test_file("tests/testthat/test-{{ file_id }}.R")

setup_dev:
    #!/usr/bin/env bash
    set -euo pipefail

    repo_root="$(pwd)"
    cpp_test_dir="$repo_root/tests/cpp"

    # Use a fixed build dir purely for dependency resolution.
    # We never run tests from here; it just ensures FetchContent
    # has downloaded Catch2 so we can find the headers.
    clangd_build_dir="$cpp_test_dir/build-clangd"
    cmake -S "$cpp_test_dir" -B "$clangd_build_dir"

    # Find the Catch2 include root (the dir containing the catch2/ folder).
    catch2_header="$(
        find "$clangd_build_dir/_deps" \
            -path '*/catch2/catch_test_macros.hpp' \
            -print \
            -quit
    )"

    if [ -z "$catch2_header" ]; then
        printf "Error: could not find Catch2 headers under %s/_deps\n" "$clangd_build_dir" >&2
        exit 1
    fi

    catch2_include_dir="$(dirname "$(dirname "$catch2_header")")"
    catch2_generated_dir="$clangd_build_dir/_deps/catch2-build/generated-includes"

    if [ -f .clangd ]; then
        cp .clangd .clangd.bak
        printf "Info: .clangd already exists, backed up to .clangd.bak\n"
    fi

    (
        printf "CompileFlags:\n"
        printf "  Add:\n"
        printf "    - \"-I%s/src/core/include\"\n" "$repo_root"
        printf "    - \"-I%s/include\"\n" "$(Rscript -e 'cat(R.home())')"
        printf "    - \"-I%s/include\"\n" "$(Rscript -e 'cat(find.package("Rcpp"))')"
        printf "    - \"-I%s/include\"\n" "$(Rscript -e 'cat(find.package("RcppEigen"))')"
        printf "    - \"-I%s\"\n" "$catch2_include_dir"
        if [ -d "$catch2_generated_dir" ]; then
            printf "    - \"-I%s\"\n" "$catch2_generated_dir"
        fi
    ) > .clangd

    printf "Generated .clangd\n"
