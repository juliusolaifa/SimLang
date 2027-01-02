# Input is the list of endpoint witness words from the independent bound proof.
d <- read.delim(file("stdin"), header = FALSE, col.names = c("eta_code", "word", "certified"))
u <- d$word * 0x1.000000d00000bp-32
rate <- exp(d$eta_code / 2)
value <- qpois(u, rate)
lower <- ppois(value-1, rate)
upper <- ppois(value, rate)
stopifnot(all(value == d$certified), all(lower < u & u <= upper),
    all(lower == 0 | u - lower > 8 * .Machine$double.eps),
    all(upper == 1 | upper - u > 8 * .Machine$double.eps))
cat("eta_code\tword\tR_count\n")
for (i in seq_along(value)) {
    cat(sprintf("%d\t%.0f\t%d\n", d$eta_code[i], d$word[i], as.integer(value[i])))
}
