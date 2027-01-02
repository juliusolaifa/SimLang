# Deterministic analytic references. No RNG or fitting is needed.
options(digits = 17)
emit <- function(values) cat(paste(sprintf("%.17g", values), collapse = "\t"), "\n", sep = "")
mode <- commandArgs(trailingOnly = TRUE)
if (identical(mode, "chisq")) {
    cat("statistic\tp\n")
    for (x in c(0, 6.10355287816825598884e-6, 6.795961471815898916)) {
        emit(c(x, pchisq(x, 1, lower.tail = FALSE)))
    }
} else if (identical(mode, "slope")) {
    cat("gaussian\tn\tz\twald\tstudent\n")
    for (n in c(20, 40)) {
        z <- sqrt(n - 2) / 2
        emit(c(1, n, z, 2 * pnorm(-z), 2 * pt(-z, n-2)))
    }
    z <- log(2) / sqrt(1/20 + 1/40)
    emit(c(0, 20, z, 2 * pnorm(-z), 0))
} else if (length(mode) == 0) {
    cat("z\tnormal\tt18\tt38\n")
    for (x in c(0, .01, .5, 1, 1.959963984540054, 2, 6, 10, 20, 37)) {
        emit(c(x, 2 * pnorm(-x), 2 * pt(-x, 18), 2 * pt(-x, 38)))
    }
} else stop("Unknown supplied reference mode")
