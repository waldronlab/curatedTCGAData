.getDataFiles <-
    function(directory, dataDir, version, cancerFolder, pattern = allextpat)
{
    stopifnot(!missing(version))
    location <-
        file.path(directory, dataDir, paste0("v", version), cancerFolder)
    list.files(location, pattern = pattern, full.names = TRUE, recursive = TRUE)
}

.get_Description <- function(data_name, cancer) {
    paste(data_name, "data specific to the", toupper(cancer),
           "cohort of the TCGA project")
}

## Class of the object in each file; both methylation files are one object
.getRDataClass <- function(dataList, resource_names) {
    objects <- gsub("(_assays\\.h5|_se\\.rds|\\.rda)$", "", resource_names)
    stopifnot(all(objects %in% names(dataList)))
    vapply(
        dataList[objects], function(x) class(x)[[1L]], character(1L),
        USE.NAMES = FALSE
    )
}

.get_DispatchClass <- function(resource_files) {
    ext_map <- data.frame(
        ext_pattern = c("\\.[Rr][Dd][Aa]$", "\\.[Rr][Dd][Ss]$", "\\.[Hh]5$"),
        Dispatch = c("Rda", "Rds", "H5File"),
        stringsAsFactors = FALSE
    )
    hitMatrix <- vapply(ext_map[["ext_pattern"]],
        function(pat) grepl(pat, resource_files),
        logical(length(resource_files)))
    if (is.null(dim(hitMatrix)))
        hitMatrix <- matrix(
            data = hitMatrix,
            ncol = length(ext_map[["ext_pattern"]]),
            dimnames = list(resource_files, ext_map[["ext_pattern"]])
        )
    ext_map[["Dispatch"]][apply(hitMatrix, 1L, which)]
}

## Location of the data published in ExperimentHub up to version 2.1.1
.HUB_PREFIX <- "https://mghp.osn.xsede.org/bir190004-bucket01/ExperimentHub/"

## Location of each file from the 'zenodo.csv' file written by
## MultiAssayExperiment.TCGA::uploadZenodo. Files that did not change keep the
## location of the version in which they were first published.
.getLocations <- function(cancerDir, resource_names, locations) {
    locfile <- file.path(cancerDir, locations)
    if (!file.exists(locfile))
        stop("Upload the data first; file not found: ", locfile)
    info <- utils::read.csv(locfile)
    idx <- match(resource_names, info[["ResourceName"]])
    res <- info[idx, c("Location_Prefix", "RDataPath")]
    if (anyNA(res))
        stop("Files without a location in ", locfile, ": ",
            paste(resource_names[!stats::complete.cases(res)], collapse = ", "))
    res
}

.getMetadata <-
    function(
        directory, dataDir, version, ext_pattern,
        resource_maintainer, resource_biocVersion, locations
    )
{
    stopifnot(S4Vectors::isSingleString(directory),
        S4Vectors::isSingleString(dataDir))

    location <- file.path(directory, dataDir, paste0("v", version))
    cancerFolders <- dir(location)

    metasets <- lapply(cancerFolders, function(cancer) {
        message("Working on: ", cancer)
        datafilepaths <- .getDataFiles(
            directory = directory, dataDir = dataDir, version = version,
            cancerFolder = cancer, pattern = ext_pattern
        )
        dfmeta <- .makeMetaDF(datafilepaths, TRUE)
        dataList <- .loadRDAList(dfmeta)
        dataList <- .addMethylation(dfmeta, dataList)
        replen <- length(datafilepaths)

        ResourceName <- basename(datafilepaths)
        Title <- gsub(ext_pattern, "", ResourceName)
        Description <- .get_Description(Title, cancer)
        BiocVersion <- rep(as.character(resource_biocVersion), replen)
        Genome <- rep("", replen)
        SourceType <- rep("TXT", replen)
        SourceUrl <- rep("http://gdac.broadinstitute.org/", replen)
        SourceVersion <- rep(version, replen)
        Species <- rep("Homo sapiens", replen)
        TaxonomyId <- rep(9606, replen)
        Coordinate_1_based <- rep(as.logical(NA), replen)
        DataProvider <-
            rep("Eli and Edythe L. Broad Institute of Harvard and MIT", replen)
        Maintainer <- rep(resource_maintainer, replen)
        location_info <- .getLocations(
            file.path(location, cancer), ResourceName, locations
        )
        Location_Prefix <- location_info[["Location_Prefix"]]
        RDataPath <- location_info[["RDataPath"]]
        RDataClass <- .getRDataClass(dataList, ResourceName)
        DispatchClass <- .get_DispatchClass(ResourceName)
        Tags <- vapply(
            strsplit(ResourceName, "_|-"), `[[`, character(1L), 2L
        )

        data.frame(
            Title, Description, BiocVersion, Genome, SourceType, SourceUrl,
            SourceVersion, Species, TaxonomyId, Coordinate_1_based,
            DataProvider, Maintainer, RDataClass, DispatchClass,
            ResourceName, Location_Prefix, RDataPath, Tags,
            stringsAsFactors = FALSE
        )
    })
    do.call(rbind, metasets)
}

## AnnotationHubData needs a location for all rows when any row has one
.addPrefix <- function(metadata) {
    if (!"Location_Prefix" %in% names(metadata))
        metadata <- dplyr::mutate(
            metadata, Location_Prefix = .HUB_PREFIX, .before = "RDataPath"
        )
    metadata
}

make_metadata <- function(
    directory,
    dataDir,
    version,
    ext_pattern = "\\.[RrHh][Dd5][AaSs]?$",
    resource_maintainer = utils::maintainer("curatedTCGAData"),
    resource_biocVersion = BiocManager::version(),
    fill = TRUE,
    append = fill,
    locations = "zenodo.csv"
) {
    exdata <- "inst/extdata"
    metafile <- file.path(exdata, "metadata.csv")

    if (!dir.exists(exdata))
        dir.create(exdata)

    if (file.exists(metafile) && !append && fill)
        stop("Unable to fill without previous metadata")
    else if (file.exists(metafile) && !append)
        file.remove(metafile)

    metadat <- .getMetadata(directory = directory, dataDir = dataDir,
        version = version, ext_pattern = ext_pattern,
        resource_maintainer = resource_maintainer,
        resource_biocVersion = resource_biocVersion,
        locations = locations)

    if (fill && append) {
        emeta <- readr::read_csv(
            metafile,
            col_types = readr::cols(BiocVersion = readr::col_character())
        )
        emeta <- .addPrefix(emeta)
        vmax <- max(package_version(emeta[["SourceVersion"]]))
        prev <- emeta[emeta[["SourceVersion"]] == vmax, ]
        newmet <- dplyr::anti_join(
            prev, metadat, by = "ResourceName"
        )
        newmet[["SourceVersion"]] <- version
        newmet[["BiocVersion"]] <- as.character(resource_biocVersion)
        allmet <- dplyr::bind_rows(newmet, metadat)
        metadat <- dplyr::bind_rows(emeta, allmet)
    } else if (append) {
        emeta <- .addPrefix(readr::read_csv(metafile))
        metadat <- rbind(emeta, metadat[, names(emeta)])
    }

    readr::write_csv(metadat, "inst/extdata/metadata.csv", col_names = TRUE)
}
