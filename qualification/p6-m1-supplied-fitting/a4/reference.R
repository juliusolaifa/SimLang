# Freeze deterministic reference probabilities before evaluating native code.
options(digits = 17)
z <- c(0, .01, .5, 1, 1.959963984540054, 2, 6, 10, 20, 37)
cat("z\tnormal\tt18\tt38\n")
for (x in z) {
    p <- c(x, 2 * pnorm(-x), 2 * pt(-x, 18), 2 * pt(-x, 38))
    cat(paste(sprintf("%.17g", p), collapse = "\t"), "\n", sep = "")
}
