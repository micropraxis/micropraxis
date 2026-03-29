[working-directory('microverse.kernel')]
kernel_check: kernel_document
    #!/usr/bin/env -S Rscript --vanilla
    # Disable the "checking for future file timestamps" check. Doesn't work on
    # my laptop.
    Sys.setenv('_R_CHECK_SYSTEM_CLOCK_' = 0)
    devtools::check()

[working-directory('microverse.kernel')]
kernel_document:
    #!/usr/bin/env -S Rscript --vanilla
    devtools::document()

[working-directory('microverse.kernel')]
kernel_lint:
    #!/usr/bin/env -S Rscript --vanilla
    pkgload::load_all()
    lintr::lint_package(path = ".")

[working-directory('microverse.kernel')]
kernel_load_all:
    #!/usr/bin/env -S Rscript --vanilla
    devtools::load_all()

[working-directory('microverse.kernel')]
kernel_test:
    #!/usr/bin/env -S Rscript --vanilla
    devtools::test()
