# Private qualification support. This file is not part of the frozen R package.
# Base R plus the platform SHA-256 command; no additional R dependencies.

reference_options <- function(allowed = c("--repo-root", "--output")) {
    args <- commandArgs(trailingOnly = TRUE)
    if (!length(args) || length(args) %% 2L != 0L)
        stop("Expected --repo-root ROOT --output FILE", call. = FALSE)
    keys <- args[seq.int(1L, length(args), by = 2L)]
    if (anyDuplicated(keys) || any(!keys %in% allowed))
        stop("Unknown or duplicate option", call. = FALSE)
    result <- setNames(as.list(args[seq.int(2L, length(args), by = 2L)]), keys)
    if (!all(c("--repo-root", "--output") %in% keys))
        stop("Both --repo-root and --output are required", call. = FALSE)
    result[["--repo-root"]] <- normalizePath(result[["--repo-root"]], mustWork = TRUE)
    result
}

reference_sha256 <- function(path) {
    executable <- Sys.which("sha256sum")
    if (!nzchar(executable)) stop("sha256sum is required for reference custody", call. = FALSE)
    value <- system2(executable, shQuote(path), stdout = TRUE, stderr = TRUE)
    if (!is.null(attr(value, "status")) || length(value) != 1L ||
        !grepl("^[0-9a-f]{64}  ", value))
        stop("Unable to hash reference file: ", path, call. = FALSE)
    substr(value, 1L, 64L)
}

reference_open <- function(root, modules) {
    expected <- c(
        "SimLang/R/lexer.R" = "b27c0630f5ff1f4799a3f2db4ecf5ae876e133e6668d9456ca40c8f1470beebf",
        "SimLang/R/parser.R" = "5f7c0fd6856c0730bc3977bc406fa9a081dcfb454213810cb3c908819ed285bb",
        "SimLang/R/randomization.R" = "5c2f6b568277ce1b8268c80208f42e836277a89ea2bedf6dde44ed8046b7e4d6",
        "SimLang/R/backend.R" = "af3651f3c437c7b6e3d080f6dd95a1b5790750ce010b8e4cd856007f326e1cc7",
        "SimLang/inst/unicode/properties.tsv" = "b3b43634dde9a25eabe11761d823cbe5ed4c032e2473f8e205a903cea47738a8",
        "SimLang/inst/unicode/nfd.tsv" = "39e836fae7a7938c9d754aadd2aed405003be62c440f4cb3c4bd969f8be94c74",
        "SimLang/inst/unicode/nfkd.tsv" = "ab3cf45db92fa422a46240004816fd4be1985728188ccf51f88c40e2f59e1032",
        "SimLang/inst/unicode/compose.tsv" = "7d885aad2ee9fc9dfe199de563204700e17cb6928c037a3aacdf3c25d97f1495",
        "SimLang/inst/provenance/integrated-source.sha256" =
            "78d8190c4015164b357052a5e2cff0700b9baa082b3a4d2271d0855f38d20883")
    version <- unname(read.dcf(file.path(root, "SimLang", "DESCRIPTION"))[1L, "Version"])
    if (!identical(version, "0.0.0.9214")) stop("Wrong frozen R version", call. = FALSE)
    if (getRversion() < "4.5.2") stop("R 4.5.2 or later is required", call. = FALSE)
    for (name in names(expected)) {
        actual <- reference_sha256(file.path(root, name))
        if (!identical(actual, unname(expected[[name]])))
            stop("Frozen reference hash mismatch: ", name, call. = FALSE)
    }
    target <- new.env(parent = globalenv())
    for (module in modules) {
        name <- paste0("SimLang/R/", module, ".R")
        if (!name %in% names(expected)) stop("Unregistered reference module", call. = FALSE)
        sys.source(file.path(root, name), envir = target, keep.source = FALSE)
    }
    list(functions = target,
         metadata = list(version = version, R = R.version.string,
                         platform = R.version$platform,
                         production_commit = "ee38b7f630baa7f152c7fde92af88762432a3879",
                         package_tree = "66c0f8a02c523af97a73e98a0a19958871182e6b",
                         source_sha256 = as.list(expected)))
}

reference_read <- function(path) {
    size <- file.info(path)$size
    if (length(size) != 1L || is.na(size) || size > 1048576L)
        stop("Missing or oversized source fixture: ", path, call. = FALSE)
    readBin(path, "raw", n = size)
}

reference_hex <- function(bytes) paste(sprintf("%02x", as.integer(bytes)), collapse = "")

# Preserve all AST shapes: named lists are objects, unnamed lists are arrays,
# NULL is null, strings stay strings, and Boolean nodes stay JSON Booleans.
reference_json_string <- function(value) {
    points <- utf8ToInt(enc2utf8(value))
    parts <- vapply(points, function(point) {
        if (point == 34L) return("\\\"")
        if (point == 92L) return("\\\\")
        if (point < 32L) return(sprintf("\\u%04x", point))
        intToUtf8(point)
    }, character(1), USE.NAMES = FALSE)
    paste0('"', paste(parts, collapse = ""), '"')
}

reference_json <- function(value) {
    if (is.null(value)) return("null")
    if (is.list(value)) {
        fields <- vapply(value, reference_json, character(1), USE.NAMES = FALSE)
        keys <- names(value)
        if (is.null(keys)) return(paste0("[", paste(fields, collapse = ","), "]"))
        if (anyNA(keys) || any(!nzchar(keys)) || anyDuplicated(keys))
            stop("Noncanonical JSON object", call. = FALSE)
        fields <- paste0(vapply(keys, reference_json_string, character(1), USE.NAMES = FALSE),
                         ":", fields)
        return(paste0("{", paste(fields, collapse = ","), "}"))
    }
    if (length(value) != 1L || is.na(value)) stop("Non-scalar JSON value", call. = FALSE)
    if (is.character(value)) return(reference_json_string(value))
    if (is.logical(value)) return(if (value) "true" else "false")
    if (is.numeric(value) && is.finite(value) && value == floor(value))
        return(sprintf("%.0f", value))
    stop("Unsupported JSON value", call. = FALSE)
}

reference_write <- function(value, path) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    bytes <- charToRaw(enc2utf8(paste0(reference_json(value), "\n")))
    writeBin(bytes, path)
}
