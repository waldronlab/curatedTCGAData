context("Test that the localHub works")

test_that("localHub is used when no internet available", {
    .ehub <- function(..., localHub = FALSE) {
        if (localHub)
            TRUE
        else
            stop("Timeout")
    }

    library(ExperimentHub)
    with_mocked_bindings(
        ExperimentHub = .ehub,
        {
            expect_warning(.test_eh())
            expect_true(.test_eh())
        }
    )
})

test_that("methylation data are named by cancer and not by path order", {
    skip_if_not_installed("HDF5Array")
    ## the order of the Zenodo records is not the order of the cancer codes
    folders <- c(ACC = "records/3", BLCA = "records/1", CESC = "records/2")
    paths <- paste0(
        rep(folders, each = 2), "/files/", rep(names(folders), each = 2),
        "_Methylation-20160128", c("_assays.h5", "_se.rds")
    )
    samples <- c(
        ACC = "TCGA-OR-A5J1-01", BLCA = "TCGA-2F-A9KO-01",
        CESC = "TCGA-2W-A8YY-01"
    )
    ## a hub query returns a list with the resource for the path
    .query <- function(x, pattern) {
        cancer <- sub("_.*", "", basename(pattern))
        mat <- matrix(0.5, dimnames = list("cg01", samples[[cancer]]))
        if (endsWith(pattern, ".h5")) {
            h5 <- tempfile(fileext = ".h5")
            HDF5Array::writeHDF5Array(unname(mat), h5, "assay001")
            list(h5)
        } else {
            list(SummarizedExperiment::SummarizedExperiment(
                list(counts = mat)
            ))
        }
    }
    with_mocked_bindings(
        query = .query,
        res <- .loadMethyl(NULL, paths, verbose = FALSE)
    )
    expect_setequal(
        names(res), paste0(names(folders), "_Methylation-20160128")
    )
    for (cancer in names(folders))
        expect_identical(
            colnames(res[[paste0(cancer, "_Methylation-20160128")]]),
            samples[[cancer]]
        )
})
