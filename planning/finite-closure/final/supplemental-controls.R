arguments <- commandArgs(TRUE)
stopifnot(length(arguments)==2L)
q <- normalizePath(arguments[[1L]])
library(SimLang,lib.loc=normalizePath(arguments[[2L]]))
fn <- function(n)get(n,asNamespace("SimLang"))
p <- fn("sl_installed_profile")()
raw <- function(x)charToRaw(enc2utf8(x))
load <- function(name)sl_read(file.path(q,name))
refuse <- function(value,code=NULL) {
    error <- tryCatch(force(value),error=identity)
    stopifnot(inherits(error,"error"),is.null(code)||identical(error$code,code))
    cat(error$code,": ",conditionMessage(error),"\n",sep="")
}
src <- load("finite-a/BinaryIntercept.siml")
cycle <- sub("U ~ Bernoulli(0.5)","U | X ~ Bernoulli(X[1])",rawToChar(src),fixed=TRUE)
refuse(fn("sl_c16a_elaborate")(raw(cycle),p,"finite-closure","cycle-control","BinaryInterceptStudy"))
oracle <- fn("sl_finite_oracle_local")(src,p,"finite-closure","binary-intercept-r1",
    "BinaryInterceptStudy","compare_known_marginal_center")
wrong <- oracle$identity$grants[[1L]][c("method","input","source","reason")]
wrong$input <- "n"
refuse(fn("sl_c7_oracle_policy_local")(src,p,"finite-closure","binary-intercept-r1",
    "BinaryInterceptStudy",list(wrong)))
weighted <- rawToChar(load("finite-a/WeightedNormalMethods.siml"))
measure <- function(x){
    r <- raw(x)
    ctx <- fn("sl_m1_context_local")(r,"finite-a","weighted-r1","ReboundNormalMethods")
    fn("sl_finite_weighted_measure_local")(ctx,r,"DesignWeights")
}
schema <- sub("count : ℕ₊ = 8","count : ℕ = 8",weighted,fixed=TRUE)
refuse(measure(schema),"DESIGN_SCHEMA")
selection <- sub("count : ℕ₊ = 8","count : ℕ₊ = 8\n    where count < 8",weighted,fixed=TRUE)
refuse(measure(selection))
m <- rawToChar(load("wave2/FailureAware.study.siml"));Encoding(m)<-"UTF-8"
m <- sub("replicates = 2000","replicates = 4",m,fixed=TRUE)
source <- raw(m)
plan <- fn("sl_w2f2_plan")(source,p,"finite-cross","r1")
counts <- vapply(plan$identity$laws,function(l)l$count,1L)
ids <- plan$identity$scenario_order
right <- ids[which(counts!=counts[[1L]])[[1L]]]
refuse(sl_finite_paired_normal(source,"finite-cross","r1",ids[[1L]],right,"plan"),"FINITE_PAIR_LAW")
pen <- "\n        P = penalized_loss(Restricted.C, loss = noncoverage, failure = terminal_scientific_failure, penalty = \"seconds\", cohort = eligible)\n    }\n    replication"
loss <- sub("\n    }\n    replication",pen,m,fixed=TRUE)
refuse(fn("sl_w2g1_compile")(raw(loss),p,"finite-cross","r1"))
cat("Supplemental native negative controls PASS\n")
