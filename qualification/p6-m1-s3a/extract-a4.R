# Read accepted A4 observation packets and their independently verified table.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
options(digits = 17)
rows <- read.delim(args[[2]], stringsAsFactors = FALSE)
cat("slot\trow\tn\tmodel\tintercept\tslope\tx\tu1\tu2\tresponse_bits\tobservation_sha256\n")
for (slot in seq(0, 28, by = 4)) {
    archive <- readRDS(file.path(args[[1]], sprintf("observation-%02d.rds", slot)))
    verified <- rows[rows$slot == slot, ]
    stopifnot(all(verified$observation_sha256 == archive[["sha256"]]))
    product <- archive[["record"]][["records"]][["y"]]
    packet <- product[["sample"]]
    words <- unlist(packet[["numerators"]], use.names = FALSE)
    steps <- unlist(packet[["row_steps"]], use.names = FALSE)
    bits <- vapply(product[["result"]][["outcome"]][["payload"]][["items"]],
        function(item) item[["bits"]], character(1))
    n <- nrow(verified)
    stopifnot(length(bits) == n, length(steps) == n, sum(steps) == length(words),
        identical(verified$row, seq_len(n)), length(unique(steps)) == 1L)
    model <- switch(verified$family[[1]], Normal = 1, Poisson = 2)
    stopifnot(steps[[1]] == if (model == 1) 2 else 1)
    stopifnot(all(verified$x == rep(c(-1, 1), each = n / 2)))
    first <- (head(cumsum(c(0, steps)), -1L)) + 1L
    result <- data.frame(slot = slot, row = verified$row, n = n, model = model,
        intercept = mean(verified$eta), slope = diff(range(verified$eta)) / 2, x = verified$x,
        u1 = sprintf("%.0f", words[first]),
        u2 = if (model == 1) sprintf("%.0f", words[first+1L]) else "0",
        response_bits = bits, observation_sha256 = archive[["sha256"]])
    write.table(result, row.names = FALSE, col.names = FALSE, quote = FALSE, sep = "\t")
}
