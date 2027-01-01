# Install only the immutable dependency needed by the frozen static oracle.
# Usage: Rscript --vanilla install_oracle_dependency.R --library DIR --output FILE
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 4L || anyDuplicated(args[c(1L, 3L)]) ||
    !setequal(args[c(1L, 3L)], c("--library", "--output")))
    stop("Expected --library DIR --output FILE", call. = FALSE)
opts <- setNames(as.list(args[c(2L, 4L)]), args[c(1L, 3L)])
script <- sub("^--file=", "", commandArgs()[startsWith(commandArgs(), "--file=")])
if (length(script) != 1L) stop("Script filename unavailable", call. = FALSE)
source(file.path(dirname(normalizePath(script)), "..", "p6-m1-native-entry", "reference_common.R"))
if (getRversion() < "4.5.2") stop("R 4.5.2 or later required", call. = FALSE)
dir.create(opts[["--library"]], recursive = TRUE, showWarnings = FALSE)
library <- normalizePath(opts[["--library"]], mustWork = TRUE)
dir.create(dirname(opts[["--output"]]), recursive = TRUE, showWarnings = FALSE)
archive_dir <- file.path(dirname(opts[["--output"]]), "oracle-dependency-source")
dir.create(archive_dir, recursive = TRUE, showWarnings = FALSE)
archive <- file.path(archive_dir, "digest_0.6.39.tar.gz")
expected <- "8bf048b49b2d17077138fae758bda56bbd53278d9437f2fdeaedf979c90a13c9"
mirrors <- c("https://cran.r-project.org", "https://cran.rstudio.com",
             "https://cloud.r-project.org", "https://cran.ma.imperial.ac.uk")
options(timeout = 30)
if (!nzchar(Sys.getenv("CURL_CA_BUNDLE")) && nzchar(Sys.getenv("SSL_CERT_FILE")) &&
    file.exists(Sys.getenv("SSL_CERT_FILE")))
    Sys.setenv(CURL_CA_BUNDLE = Sys.getenv("SSL_CERT_FILE"))
source_url <- NULL
for (mirror in mirrors) {
    for (relative in c("src/contrib/digest_0.6.39.tar.gz",
                       "src/contrib/Archive/digest/digest_0.6.39.tar.gz")) {
        url <- paste0(mirror, "/", relative)
        ok <- tryCatch({
            status <- suppressWarnings(download.file(url, archive, mode = "wb",
                                                      method = "libcurl", quiet = TRUE))
            identical(as.integer(status), 0L) && file.exists(archive) &&
                identical(reference_sha256(archive), expected)
        }, error = function(e) { cat("Dependency fetch:", conditionMessage(e), "\n"); FALSE })
        if (ok) { source_url <- url; break }
    }
    if (!is.null(source_url)) break
}
if (is.null(source_url)) stop("Exact digest 0.6.39 source unavailable", call. = FALSE)
metadata_dir <- tempfile("digest-description-")
dir.create(metadata_dir)
untar(archive, files = "digest/DESCRIPTION", exdir = metadata_dir)
description <- read.dcf(file.path(metadata_dir, "digest", "DESCRIPTION"))
stopifnot(identical(unname(description[1L, "Package"]), "digest"),
          identical(unname(description[1L, "Version"]), "0.6.39"))
.libPaths(c(library, .libPaths()))
# Direct extracted-runtime launchers may omit these conventional R variables.
for (kind in c("SHARE", "INCLUDE", "DOC")) {
    name <- paste0("R_", kind, "_DIR")
    if (!nzchar(Sys.getenv(name))) do.call(Sys.setenv, setNames(list(R.home(tolower(kind))), name))
}
install.packages(archive, lib = library, repos = NULL, type = "source", quiet = FALSE)
stopifnot(requireNamespace("digest", quietly = TRUE),
          identical(as.character(packageVersion("digest")), "0.6.39"),
          identical(normalizePath(dirname(system.file(package = "digest"))), library))
package_root <- system.file(package = "digest")
paths <- sort(list.files(package_root, recursive = TRUE, full.names = TRUE,
                         all.files = TRUE), method = "radix")
paths <- paths[!file.info(paths)$isdir]
relative <- substring(paths, nchar(package_root) + 2L)
hashes <- vapply(paths, reference_sha256, character(1))
installed_manifest <- file.path(dirname(opts[["--output"]]), "digest-installed.sha256")
writeLines(paste(hashes, relative, sep = "  "), installed_manifest, useBytes = TRUE)
reference_write(list(schema = "SimLang-P6-M1-oracle-dependency-v1",
    package = "digest", version = "0.6.39", source_url = source_url,
    source_sha256 = expected, installed_manifest_sha256 = reference_sha256(installed_manifest),
    installed_file_count = length(paths), library = library,
    R = R.version.string, platform = R.version$platform), opts[["--output"]])
cat("Pinned frozen-oracle dependency installed: digest 0.6.39\n")
