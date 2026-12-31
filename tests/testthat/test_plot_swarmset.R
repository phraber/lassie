context("plot.swarmset")

test_that("plot.swarmset creates image file output", {

    # This is only a partial test since it just checks if the expected output
    # file exists.  But, if weblogo doesn't get called as expected or crashes
    # the test will at least detect that.

    # NB: the bundled weblogo needs an interpreter named python3 on the path,
    # and Ghostscript for raster output; skip rather than fail where the
    # dependency, not the package, is missing.
    skip_if(!nzchar(Sys.which("python3")), "python3 not found")
    skip_if(!nzchar(Sys.which("gs")), "Ghostscript not found")

    ss <- suppressMessages(lassie::swarmset(lassie::swarmtools(tf_loss_cutoff=80,
            aas_file=system.file("extdata",
                                 "CH505-gp160.fasta",
                                 package="lassie"))))
    file_path <- suppressMessages(lassie:::plot.swarmset(ss))

    # make.logoplot() returns NULL when weblogo fails, so test that first:
    # file.exists(NULL) is logical(0), not FALSE.
    expect_false(is.null(file_path))
    expect_true(file.exists(file_path))
    expect_gt(file.size(file_path), 0)
})

test_that("plot.swarmset writes eps without Ghostscript", {

    skip_if(!nzchar(Sys.which("python3")), "python3 not found")

    ss <- suppressMessages(lassie::swarmset(lassie::swarmtools(tf_loss_cutoff=80,
            aas_file=system.file("extdata",
                                 "CH505-gp160.fasta",
                                 package="lassie"))))
    file_path <- suppressMessages(lassie:::plot.swarmset(ss, format="eps"))

    expect_false(is.null(file_path))
    expect_gt(file.size(file_path), 0)
})
