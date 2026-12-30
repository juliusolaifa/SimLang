# Package boundary only. No initialization or randomization at namespace load.
sl_installed_resource <- function(...) {
    root <- getNamespaceInfo(asNamespace("SimLang"), "path")
    path <- file.path(root, ...)
    if (!file.exists(path)) stop("SimLang required installed resource unavailable: ", path, call. = FALSE)
    path
}
sl_installed_profile <- function() {
    expected <- c(
        "compose.tsv" = "7d885aad2ee9fc9dfe199de563204700e17cb6928c037a3aacdf3c25d97f1495",
        "nfd.tsv" = "39e836fae7a7938c9d754aadd2aed405003be62c440f4cb3c4bd969f8be94c74",
        "nfkd.tsv" = "ab3cf45db92fa422a46240004816fd4be1985728188ccf51f88c40e2f59e1032",
        "properties.tsv" = "b3b43634dde9a25eabe11761d823cbe5ed4c032e2473f8e205a903cea47738a8")
    directory <- sl_installed_resource("unicode")
    for (name in names(expected)) {
        path <- sl_installed_resource("unicode", name)
        actual <- digest::digest(file = path, algo = "sha256", serialize = FALSE)
        if (!identical(actual, unname(expected[[name]]))) stop("SimLang Unicode resource integrity failure: ", name, call. = FALSE)
    }
    sl_profile(directory)
}
sl_installed_manifest <- function() {
    path <- sl_installed_resource("provenance", "integrated-source.sha256")
    expected <- readLines(sl_installed_resource("provenance", "manifest.sha256"), warn = FALSE)
    actual <- digest::digest(file = path, algo = "sha256", serialize = FALSE)
    if (!identical(actual, expected)) stop("SimLang software manifest integrity failure", call. = FALSE)
    path
}
# Native source interface; raw bytes are never evaluated as R code.
sl_read <- function(path) {
    if (!is.character(path) || length(path) != 1L || is.na(path) || !file.exists(path) || dir.exists(path)) stop("SimLang source file required", call. = FALSE)
    n <- file.info(path)$size
    if (is.na(n) || n > .Machine$integer.max) stop("SimLang source size unavailable or unsupported", call. = FALSE)
    readBin(path, "raw", n = n)
}
sl_parse_source <- function(source, mode = c("module", "expression"), max_depth = 100L) {
    if (!is.raw(source)) stop("SimLang raw source required; use sl_read()", call. = FALSE)
    sl_parse(source, sl_installed_profile(), match.arg(mode), max_depth)
}
sl_compile <- function(source, namespace, revision, study = NULL) {
    if (!is.raw(source)) stop("SimLang raw source required; use sl_read()", call. = FALSE)
    if (is.null(study)) return(sl_f_elaborate(source, sl_installed_profile(), namespace, revision))
    # Explicit opt-in; never fall back after a common elaboration refusal.
    sl_c16a_elaborate(source, sl_installed_profile(), namespace, revision, study)
}
