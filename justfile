# Run the R package check suite with local build flags.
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

# Remove the installed shared library so it will be rebuilt.
clean_dll:
    #!/usr/bin/env -S Rscript --vanilla
    devtools::clean_dll()

# Delete stale C++ test build directories.
clean_test_cpp_builds:
    rm -rf tests/cpp/build-*

# Compile the package with optimized native flags for testing.
compile_O2_debug_native:
    #!/usr/bin/env bash
    set -euxo pipefail

    Rscript --vanilla -e '
    Sys.setenv(CXXFLAGS = "-O2 -g -march=native")
    Sys.setenv(PKG_CXXFLAGS = "-O2 -g -march=native")
    print(Sys.getenv("CXXFLAGS"))
    pkgbuild::compile_dll(debug = FALSE)
    '

# Clean the DLL first, then compile it with optimized native flags.
compile_O2_debug_native_and_clean: clean_dll
    #!/usr/bin/env bash
    set -euxo pipefail

    Rscript --vanilla -e '
    Sys.setenv(CXXFLAGS = "-O2 -g -march=native")
    Sys.setenv(PKG_CXXFLAGS = "-O2 -g -march=native")
    print(Sys.getenv("CXXFLAGS"))
    pkgbuild::compile_dll(debug = FALSE)
    '

# Generate package documentation.
document:
    #!/usr/bin/env -S Rscript --vanilla
    devtools::document()

# Regenerate all bundled Lee package data.
generate_lee_pkg_data:
    #!/usr/bin/env bash
    set -euxo pipefail

    Rscript --vanilla ./data-raw/lee/generate_lee_pkg_data.R

# Regenerate Lee phylum test data.
generate_lee_phylum_test_data:
    #!/usr/bin/env bash
    set -euxo pipefail

    Rscript --vanilla ./data-raw/lee/generate_lee_phylum_test_data.R

# Regenerate the moving pictures dataset.
generate_moving_pictures_data:
    #!/usr/bin/env bash
    set -euxo pipefail

    Rscript --vanilla ./data-raw/moving_pictures/create_data.R

# Build the moving pictures (full) dataset. It is not bundled with the package;
# the script saves it to data-raw/moving_pictures_full/moving_pictures_full.rds.
# Not part of generate_all_data, since nothing in the package uses it.
generate_moving_pictures_full_data:
    #!/usr/bin/env bash
    set -euxo pipefail

    Rscript --vanilla ./data-raw/moving_pictures_full/create_data.R

# Regenerate the scikit-bio results that permanova() and permdisp() are tested
# against. Needs uv, which installs the pinned scikit-bio.
generate_scikit_bio_oracle:
    #!/usr/bin/env bash
    set -euxo pipefail

    uv run --script ./data-raw/oracles/scikit_bio.py

# Regenerate the propr results that symmetric_phi() is tested against.
generate_propr_oracle:
    #!/usr/bin/env bash
    set -euxo pipefail

    Rscript --vanilla ./data-raw/oracles/propr.R

# Save the read_provenance() test fixture for the running major version.
# Run once per major version, at its release. Not part of generate_all_data,
# since fixtures are never regenerated.
generate_provenance_fixture:
    #!/usr/bin/env bash
    set -euxo pipefail

    Rscript --vanilla ./data-raw/provenance_fixture.R

# Regenerate the internal citation lookup tables (R/sysdata.rda) from

# citations/*.bib. Run this whenever citations/*.bib files change.
generate_citations_data:
    #!/usr/bin/env bash
    set -euxo pipefail

    Rscript --vanilla ./data-raw/citations.R

# Regenerate every generated data source in one pass.
generate_all_data: generate_lee_pkg_data generate_lee_phylum_test_data generate_moving_pictures_data generate_citations_data generate_scikit_bio_oracle generate_propr_oracle
    #!/usr/bin/env bash
    set -euo pipefail

    printf "done!"

# Format all R code with Air.
format:
    air format .

# Lint the package source after loading and documenting it.
lint:
    #!/usr/bin/env -S Rscript --vanilla
    devtools::load_all(recompile = FALSE)
    devtools::document()
    lintr::lint_package(path = ".")

# Lint a single file after loading and documenting the package.
lint_file file:
    #!/usr/bin/env -S Rscript --vanilla
    devtools::load_all(recompile = FALSE)
    devtools::document()
    lintr::lint(filename = "{{ file }}")

# Generate the HTML coverage report.
coverage:
    #!/usr/bin/env -S Rscript --vanilla
    covr::report(
      x = covr::package_coverage(),
      file = "_coverage/pkg_coverage.html",
      browse = FALSE
    )

# Build the C++ test binaries with CMake.
build_tests_cpp:
    #!/usr/bin/env bash
    set -euxo pipefail

    cd tests/cpp
    cmake -B build-debug -DMICROPRAXIS_DEBUG=ON -DCMAKE_EXPORT_COMPILE_COMMANDS=ON
    cmake --build build-debug

# Run the R test suite, documenting first. You should almost never run this command instead prefer one that ensures the C++ code is built with optimizations.
test: document
    #!/usr/bin/env -S Rscript --vanilla
    devtools::test()

# Print lldb setup notes for debugging R test failures.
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

# Recompile optimized native code, document, then run R tests.
test_O2_debug_native_clean_and_recompile: clean_dll compile_O2_debug_native document
    #!/usr/bin/env -S Rscript --vanilla
    testthat::set_max_fails(Inf)
    devtools::test()

# Compile optimized native code, document, then run R tests.
test_O2_debug_native: compile_O2_debug_native document
    #!/usr/bin/env -S Rscript --vanilla
    testthat::set_max_fails(Inf)
    devtools::test()

# Build the C++ test binary and run the CTest suite.
test_cpp: build_tests_cpp
    #!/usr/bin/env bash
    set -euxo pipefail

    cd tests/cpp/build-debug && ctest --output-on-failure

# Launch lldb against the main C++ test executable.
test_cpp_lldb: build_tests_cpp
    #!/usr/bin/env bash
    set -euxo pipefail

    lldb -- tests/cpp/build-debug/test_core

# Build and run C++ tests with Eigen malloc checks enabled.
test_cpp_malloc:
    #!/usr/bin/env bash
    set -euxo pipefail

    cd tests/cpp
    cmake -B build-malloc -DMICROPRAXIS_DEBUG=ON -DMICROPRAXIS_EIGEN_MALLOC_CHECK=ON
    cmake --build build-malloc
    cd build-malloc && ctest --output-on-failure

# Build and run C++ tests with signpost instrumentation enabled.
test_cpp_signposts:
    #!/usr/bin/env bash
    set -euxo pipefail

    cd tests/cpp
    cmake -B build-signposts -DMICROPRAXIS_DEBUG=ON -DMICROPRAXIS_SIGNPOSTS=ON
    cmake --build build-signposts
    cd build-signposts && ctest --output-on-failure

# Run a single testthat file by id.
test_file file_id:
    #!/usr/bin/env -S Rscript --vanilla
    pkgload::load_all()
    devtools::document()
    testthat::test_file("tests/testthat/test-{{ file_id }}.R")

# Enable the Git hooks in .githooks/ (an Air format check before each commit).
setup_git_hooks:
    git config core.hooksPath .githooks

# Enable the Git hooks and generate .clangd for editor support and C++ tests.
setup_dev: setup_git_hooks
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
