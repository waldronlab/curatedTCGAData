.loadEnvObj <- function(filepath, name) {
    OBJENV <- new.env(parent = emptyenv())
    load(filepath, envir = OBJENV)
    object <- OBJENV[[name]]
    object
}

.loadPkgData <- function(dataname, package) {
    local_dat <- new.env(parent = emptyenv())
    data(list = dataname, package = package, envir = local_dat)
    local_dat[[dataname]]
}

.localMethyl <- function(methyl_folder) {
    HDF5Array::loadHDF5SummarizedExperiment(methyl_folder,
        prefix = paste0(basename(methyl_folder), "_"))
}

.loadRDAList <- function(metadata_frame) {
    objnames <- .selectInRow(metadata_frame,
        metadata_frame[["experimentFiles"]], "objectNames")

    rdafiles <- .selectInRow(metadata_frame,
        metadata_frame[["experimentFiles"]], "files")

    dataList <- lapply(rdafiles, function(dpath) {
        oname <- .selectInRow(metadata_frame, dpath, "objectNames", "files")
        .loadEnvObj(dpath, oname)
    })
    names(dataList) <- objnames
    dataList
}

.addMethylation <- function(metadata_frame, data_list) {
    methylFolders <- .selectInRow(metadata_frame, "Methylation", "objectNames",
        "dataTypes")
    if (length(methylFolders)) {
        for (folder in methylFolders) {
            methFiles <- .selectInRow(metadata_frame, folder, "files",
                "objectNames")
            pathfold <- unique(dirname(methFiles))
            object <- .localMethyl(pathfold)
            data_list[[folder]] <- object
        }
    }
    data_list
}

.makeMetaDF <- function(
    filepaths, includeSlots = FALSE, ext_pattern = "\\.[RrHh][Dd5][AaSs]?$"
) {
    namespat <- "^[A-Z]*_(.*)"

    methLogic <- grepl("Methyl", filepaths)
    basefiles <- gsub(ext_pattern, "", basename(filepaths))

    if (any(methLogic)) {
        fpaths <- filepaths[!methLogic]
        fpaths <- unname(as(fpaths, "List"))

        basefiles <- basefiles[!methLogic]

        methylpaths <- filepaths[methLogic]
        methylbase <- unique(basename(dirname(methylpaths)))
        methfiles <- unname(splitAsList(methylpaths,
            basename(dirname(methylpaths))))

        filepaths <- c(fpaths, methfiles)
        basefiles <- c(basefiles, methylbase)
    }

    obj_slots <-
        if (!includeSlots)
            c("metadata", "colData", "sampleMap")
        else
            NULL

    dfr <- DataFrame(files = as(filepaths, "List"),
        objectNames = basefiles,
        dataNames = gsub(namespat, "\\1", basefiles),
        dataTypes = vapply(
            strsplit(basefiles, "[_-]"), `[[`, character(1L), 2L)
   )
    dfr[["experimentFiles"]] <-
        !dfr[["dataTypes"]] %in% c(obj_slots, "Methylation")

    dfr
}

.selectInRow <- function(dataframe, term, outcol, colname = NULL) {
    if (!is.null(colname)) {
        term <- dataframe[[colname]] == term
        if (is(term, "LogicalList"))
            term <- any(term)
    }
        unlist(dataframe[term, outcol])
}

.cleanText <- function(x) {
    gsub("%", "\\%", iconv(x, "latin1", "ASCII", sub = "?"), fixed = TRUE)
}

.addSeeAlso <- function(cancer, version, manDirectory = "man", clean = TRUE) {
    stopifnot(
        is.character(version), length(version) == 1L, !is.na(version)
    )
    manname <- file.path(manDirectory, paste0(cancer, ".Rd"))
    mandoc <- readLines(manname)
    if (clean)
        mandoc <- mandoc[!grepl("seealso", mandoc)]
    insert_idx <- grep("keyword", mandoc)
    seealsotag <- paste0("\\seealso{\\link{",
        paste(cancer, paste0("v", version), sep = "-"),
    "}}")
    mandoc2 <- append(mandoc, seealsotag, after = insert_idx - 1)
    writeLines(mandoc2, con = file(manname))
}

## Lines of the Rd format section for a cancer code; the documentation pages
## without a version in their name describe version 1.1.38
.formatSection <- function(cancer, version = "1.1.38") {
    contents <- if (identical(version, "2.1.1"))
        c(
            "Only the \\code{colData} is new in this version; the experiments are",
            paste0("those listed in \\link{", cancer, "-v2.1.0}.")
        )
    else
        "The experiments and the main \\code{colData} variables are listed below."
    c(
        "\\format{",
        "A \\link[MultiAssayExperiment:MultiAssayExperiment-class]{MultiAssayExperiment}",
        "object, as assembled by \\code{\\link{curatedTCGAData}} with",
        paste0(
            "\\code{diseaseCode = \"", cancer, "\"} and \\code{version = \"",
            version, "\"}."
        ),
        contents,
        "}"
    )
}

## Add or replace the format section in an existing documentation page
.addFormat <- function(manname) {
    page <- sub("\\.Rd$", "", basename(manname))
    cancer <- sub("-v.*$", "", page)
    version <- if (grepl("-v", page)) sub("^.*-v", "", page) else "1.1.38"
    mandoc <- readLines(manname)
    start <- grep("^\\\\format\\{$", mandoc)
    if (length(start)) {
        end <- start + which(mandoc[-seq_len(start)] == "}")[1L]
        mandoc <- mandoc[-seq(start, end + 1L)]
    }
    insert_idx <- grep("^\\\\details\\{$", mandoc)
    stopifnot(length(insert_idx) == 1L)
    mandoc <- append(
        mandoc, c(.formatSection(cancer, version), ""), after = insert_idx - 1L
    )
    writeLines(mandoc, con = manname, useBytes = TRUE)
}
