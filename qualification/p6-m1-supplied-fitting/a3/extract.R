args <- commandArgs(TRUE)
stopifnot(length(args) == 2L)
artifact <- args[[1L]]
output <- args[[2L]]
selection <- read.delim(file.path(output, "selected-archives.tsv"), stringsAsFactors=FALSE)
reference <- read.delim(file.path(artifact, "verified-estimates-and-se.tsv"),
                        colClasses="character", na.strings="", stringsAsFactors=FALSE)
for (i in seq_len(nrow(selection))) {
    entry <- selection[i,]
    observation <- readRDS(file.path(artifact, sprintf("observed-%02d.rds",entry$slot)))
    expected <- reference[reference$slot==as.character(entry$slot),]
    stopifnot(identical(observation$scenario$family,entry$family),
              identical(length(observation$x),entry$n),
              identical(length(observation$y),entry$n),
              all(observation$rows$row==seq_len(entry$n)),
              all(observation$rows$slot==entry$slot),
              setequal(expected$method,c("Full","Restricted")),
              length(unique(expected$observation_sha256))==1L,
              identical(unique(observation$rows$observation_sha256),unique(expected$observation_sha256)))
    writeLines(c("x\ty",sprintf("%.17g\t%.17g",observation$x,observation$y)),
               file.path(output,sprintf("observed-%02d.tsv",entry$slot)))
    write.table(expected[c("slot","family","n","method","finite_MLE","intercept","slope",
                           "intercept_SE","slope_SE","structural_slope_fixed","fit_sha256","observation_sha256")],
                file.path(output,sprintf("reference-%02d.tsv",entry$slot)),
                sep="\t",row.names=FALSE,quote=FALSE,na="")
}
