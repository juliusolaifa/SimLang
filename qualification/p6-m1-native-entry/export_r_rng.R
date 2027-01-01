#!/usr/bin/env Rscript
# Pure deterministic primitive vectors from the unchanged frozen R backend.
# No host RNG, distributions, ledger execution, scientific sampling or fits.

script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[[1L]])
source(file.path(dirname(normalizePath(script)), "reference_common.R"), local = TRUE)
options <- reference_options(c("--repo-root", "--output", "--cases"))
root <- options[["--repo-root"]]
opened <- reference_open(root, c("randomization", "backend"))
reference <- opened$functions
case_path <- options[["--cases"]]
if (is.null(case_path)) case_path <- file.path(dirname(normalizePath(script)), "rng_cases.tsv")
cases <- read.delim(case_path, sep = "\t", quote = "", comment.char = "",
                    colClasses = "character", check.names = FALSE, stringsAsFactors = FALSE)
if (!identical(names(cases), c("id", "seed", "slot", "offset", "count", "purpose")) ||
    !nrow(cases) || anyDuplicated(cases$id)) stop("RNG case schema differs", call. = FALSE)
for (field in c("seed", "slot", "offset", "count")) {
    if (any(!grepl("^(0|[1-9][0-9]*)$", cases[[field]])))
        stop("Noncanonical RNG request", call. = FALSE)
    converted <- suppressWarnings(as.integer(cases[[field]]))
    if (anyNA(converted)) stop("RNG request exceeds integer profile", call. = FALSE)
    cases[[field]] <- converted
}
words <- sum(as.double(cases$count))
if (words * 3 > 1500 || any(cases$count > 100000L) ||
    any(as.double(cases$offset) + cases$count > 2147483647))
    stop("RNG qualification budget exceeded", call. = FALSE)

vectors <- lapply(seq_len(nrow(cases)), function(index) {
    row <- cases[index, , drop = FALSE]
    master <- reference$sl_5b_master(row$seed)
    start <- reference$sl_5b_jump(master, row$slot, row$offset)
    state <- start
    numerators <- bits <- vector("list", row$count)
    for (word in seq_len(row$count)) {
        next_value <- reference$sl_5b_step(state)
        state <- next_value$state
        numerators[[word]] <- next_value$numerator
        bytes <- writeBin(next_value$uniform, raw(), size = 8L, endian = "big")
        bits[[word]] <- reference_hex(bytes)
    }
    list(id = row$id, vector = list(seed = row$seed, slot = row$slot,
         offset = row$offset, count = row$count,
         start = as.list(start), numerators = numerators,
         uniform_bits = bits, end = as.list(state)))
})

result <- list(schema = "SimLang-P6-M1-FrozenRNGReference-v1",
               reference = opened$metadata,
               case_table_sha256 = reference_sha256(case_path),
               primitive_words = words, scientific_simulations = 0L,
               fit_attempts = 0L, cases = vectors)
reference_write(result, options[["--output"]])
cat(sprintf("PASS frozen R RNG export: %d requests, %d primitive words, zero scientific runs\n",
            nrow(cases), words))
