args <- commandArgs(TRUE)
stopifnot(length(args)==2L)
root <- normalizePath(args[[1L]])
library(SimLang,lib.loc=normalizePath(args[[2L]]))
fn <- function(n)get(n,asNamespace("SimLang"))
profile <- fn("sl_installed_profile")()
raw <- function(x)charToRaw(enc2utf8(x))
load <- function(path)raw(paste(readLines(file.path(root,path),encoding="UTF-8"),collapse="\n"))
close <- function(actual,expected)stopifnot(isTRUE(all.equal(actual,expected,tolerance=5e-12,check.attributes=FALSE)))
refuse <- function(value,code) {
    e <- tryCatch(force(value),error=identity)
    stopifnot(inherits(e,"error"),identical(e$code,code))
}
bits <- fn("sl_a4_hex")
new_path <- function()tempfile("finite-b-")

# B2: mathematical joint sweep, including a cut that is a two-cover point.
mk <- function(a,b)c(bits(a),bits(b))
reduce <- fn("sl_finite_completion_local")
u <- reduce(list(mk(0,.5),mk(.5,1)),bits(0),bits(1))
stopifnot(u$lower_count==1L,u$upper_count==2L,
    identical(u$open_cell_counts,c(1L,1L)),u$endpoint_counts[[2L]]==2L)
u <- reduce(list(mk(0,1),mk(2,3),mk(0,.1)),bits(0),bits(1))
stopifnot(setequal(vapply(u$membership,function(x)x$disposition,""),
    c("CertainCoveredConditional","CertainNotCoveredConditional","IndeterminateConditional")))
u <- reduce(list(mk(0,.5),mk(.5,1)),bits(.5),bits(.5))
stopifnot(u$lower==1,u$upper==1)
stopifnot(reduce(list(mk(0,1),NULL),bits(0),bits(1))$status=="Withheld")
refuse(reduce(list(mk(0,1)),bits(1),bits(0)),"REFERENCE_COMPLETION")
m1 <- load("m1/ReboundNormalMethods.siml")
study <- "ReboundNormalMethods"
mp <- sl_m1_plan(m1,"finite-b","reference-r1",study)
sid <- mp$identity$scenario_order[[1L]]
path <- new_path()
invisible(sl_m1_execute(m1,"finite-b","reference-r1",study,path,"start"))
bounded <- function(lo,hi,scenario=sid,evaluation="LocationCoverage")
    sl_finite_bounded_reference(m1,"finite-b","reference-r1",study,path,scenario,evaluation,lo,hi)
stopifnot(bounded("-8","8")$result$status=="Withheld")
refuse(bounded("0.5","1"),"REFERENCE_COMPLETION_RANGE")
refuse(bounded("-8","8",evaluation="LocationBias"),"REFERENCE_COMPLETION_EVALUATION")
invisible(sl_m1_execute(m1,"finite-b","reference-r1",study,path,"run",0:3))
actual <- bounded("-8","8")
z <- lapply(actual$evidence,function(row)vapply(row$bits,fn("sl_a4_unhex"),numeric(1)))
cuts <- sort(unique(c(-8,8,Filter(function(x)x>=-8&&x<=8,unlist(z)))))
test <- c(cuts,head(cuts,-1L)+diff(cuts)/2)
counts <- vapply(test,function(x)sum(vapply(z,function(y)y[1]<=x&&y[2]>=x,logical(1))),integer(1))
stopifnot(actual$result$status=="Available",actual$result$lower_count==min(counts),
    actual$result$upper_count==max(counts),actual$result$denominator==4L)
sing <- bounded("0","0")
old <- sl_m1_report(m1,"finite-b","reference-r1",study,path)$rows[[sid]]$cells$LocationCoverage
stopifnot(identical(sing$result$lower,old$value),identical(sing$result$upper,old$value))
cat("ST34 PASS: live full cohort, independent exact joint grid, shared bounds and singleton parity\n")

# B1: registered source declaration on the existing compact W2F event path.
failure <- rawToChar(load("wave2/FailureAware.study.siml"));Encoding(failure)<-"UTF-8"
small <- function(s,reps="8") {
    s <- sub("[20, 50, 100]","20",s,fixed=TRUE)
    s <- sub("replicates = 2000",paste("replicates =",reps),s,fixed=TRUE)
    s
}
losses <- paste0("\n        P1 = penalized_loss(Restricted.C, loss = noncoverage, failure = terminal_scientific_failure, penalty = 0.5, cohort = eligible)",
                 "\n        P2 = penalized_loss(Restricted.C, loss = noncoverage, failure = terminal_scientific_failure, penalty = 2, cohort = eligible)\n    }\n    replication")
ws <- sub("\n    }\n    replication",losses,small(failure),fixed=TRUE)
ws <- sub("[0, 1]","[0, 0.1]",ws,fixed=TRUE)
w <- raw(ws);namespace<-"finite-b";rev<-"loss-r1"
compile <- fn("sl_w2g1_compile")
plan <- compile(w,profile,namespace,rev)
phase <- new_path()
start <- fn("sl_w2g3_start"); run <- fn("sl_w2g3_run"); report <- fn("sl_w2g4_snapshot")
invisible(start(phase,plan,w,profile,namespace,rev))
pending <- report(phase,plan,w,profile,namespace,rev)
stopifnot(all(vapply(pending$rows,function(x)x$point$results$P1$status=="Withheld",logical(1))))
p <- fn("sl_w2g2_context_local")(plan,w,profile,namespace,rev)
before <- fn("sl_w2g3_scan_local")(phase,plan,p)
invisible(fn("sl_w1g3_append_local")(phase,plan,before,"begin",0L,1L,list(retry=FALSE),fn("sl_w2g3_validator")(p)))
invisible(fn("sl_w2g3_recover")(phase,plan,w,profile,namespace,rev,"qualification_pre_dispatch_interruption"))
state <- fn("sl_w2g3_restore")(phase,plan,w,profile,namespace,rev)
stopifnot(state$status[[1L]]=="Interrupted")
stopifnot(report(phase,plan,w,profile,namespace,rev)$rows[[1L]]$point$results$P1$status=="Withheld")
invisible(run(phase,plan,w,profile,namespace,rev,0L,TRUE))
invisible(run(phase,plan,w,profile,namespace,rev,1:15))
state <- fn("sl_w2g3_restore")(phase,plan,w,profile,namespace,rev)
stopifnot(all(state$status=="Recorded"),state$attempts[[1L]]==2L)
reduced <- report(phase,plan,w,profile,namespace,rev)
stopifnot(any(reduced$rows[[1L]]$point$states=="TerminalScientificFailure"),
    any(reduced$rows[[1L]]$point$states %in% c("Covered","Uncovered")),
    any(reduced$rows[[2L]]$point$states=="ValidReferenceUnavailable"))
for(row in reduced$rows) {
    states <- row$point$states
    for(k in c("P1","P2")){
        q <- row$point$results[[k]]
        penalty <- if(k=="P1").5 else 2
        expected <- vapply(states,function(s)switch(s,Covered=0,Uncovered=1,TerminalScientificFailure=penalty,NA_real_),0.0)
        close(q$contributions,expected)
        stopifnot(q$declared==8L,q$recorded==8L)
        if(anyNA(expected))stopifnot(q$status=="Withheld",is.null(q$denominator))
        else {
            stopifnot(q$status=="Available",q$denominator==8L)
            close(q$value,mean(expected))
        }
        stopifnot(any(vapply(q$units,function(x)identical(x$failure_status,"TerminalScientificFailure")&&x$valid_sibling,logical(1))))
    }
}
refuse(compile(raw(sub("penalized_loss(Restricted.C","penalized_loss(Regular.C",ws,fixed=TRUE)),profile,namespace,rev),"FAIL_PENALTY_SCOPE")
refuse(compile(raw(sub("penalty = 0.5","penalty = -0.5",ws,fixed=TRUE)),profile,namespace,rev),"PENALTY_LITERAL")
refuse(report(phase,plan,w,profile,namespace,"stale"),"W2_PLAN_REPLAY")
wrong <- state$terminal[[1L]]
wrong$record$evidence$restricted$port <- wrong$record$evidence$regular$port
wrong$sha256 <- fn("sl_w1e4_hash")(wrong$record)
refuse(fn("sl_w2g3_validate_local")(wrong,plan,0L,p),"W2_LEDGER_COMPACT")
cat("ST33 PM23 PASS: retained valid sibling, declared terminal state, pending and interrupted custody, disputed producer rejection, two explicit loss penalties and withheld missing reference\n")

# B4: explicit two-marginal pair identity and an independent Box–Muller calculation.
paired_source <- small(failure,"4")
paired_source <- sub("[0, 1]","0",paired_source,fixed=TRUE)
paired_source <- sub("σ : ℝ₊ = 2","σ : ℝ₊ = [1, 2]",paired_source,fixed=TRUE)
ps <- raw(paired_source)
pn <- fn("sl_w2f2_plan")(ps,profile,namespace,"paired-r1")
ids <- pn$identity$scenario_order
pa <- function(action,units=NULL,receipts=NULL)
    sl_finite_paired_normal(ps,namespace,"paired-r1",ids[[1L]],ids[[2L]],action,units,receipts)
pairs <- pa("run",1:4)
values <- vapply(pairs,function(q){
    a <- q$record$primitive_numerators / 4294967088
    z <- sqrt(-2*log(a[seq.int(1,39,2)]))*cos(2*pi*a[seq.int(2,40,2)])
    want <- c(mean(z),2*mean(z))
    close(c(q$record$left$error,q$record$right$error),want)
    want
},numeric(2))
joint <- pa("evaluate",receipts=rev(pairs))
stopifnot(joint$status=="Available",joint$declared==4L,joint$recorded==4L)
close(joint$value,mean(values[1,]-values[2,]))
close(joint$mcse,stats::sd(values[1,]-values[2,])/2)
close(joint$moments$physical_covariance,stats::cov(t(values)))
stopifnot(pa("evaluate",receipts=pairs[-4L])$status=="Withheld",
    pa("marginal")$paired_uncertainty=="Withheld")
wrong <- pairs
wrong[[1L]]$record$right <- pairs[[2L]]$record$right
wrong[[1L]]$sha256 <- fn("sl_w1e4_hash")(wrong[[1L]]$record)
refuse(pa("evaluate",receipts=wrong),"FINITE_PAIR_CUSTODY")
refuse(pa("evaluate",receipts=rep(pairs[1L],2L)),"FINITE_PAIR_CUSTODY")
reverse <- sl_finite_paired_normal(ps,namespace,"paired-r1",ids[[2L]],ids[[1L]],"plan")
stopifnot(reverse$plan_id!=joint$plan_id)
cat("MC19 PASS: exact shared allocation, independently rebuilt marginal transforms, paired covariance and MCSE, refusal controls\n")

# B3: physical attempts, independent accounting and untimed scientific audit.
sc <- rawToChar(load("wave2/ComposedMean.study.siml"));Encoding(sc)<-"UTF-8"
sc <- raw(small(sc,"4"))
cost_path <- new_path()
cost <- function(action,slots=NULL,retry=FALSE,reason=NULL)
    sl_finite_cost(sc,namespace,"cost-r1",cost_path,"warm_serial_shared_Statistics_v1",action,slots,retry,reason)
invisible(cost("start"))
ctx <- fn("sl_finite_cost_context_local")(sc,namespace,"cost-r1","warm_serial_shared_Statistics_v1")
s <- fn("sl_c5_event_scan_local")(cost_path,ctx$plan,ctx$header)
invisible(fn("sl_c5_event_append_local")(cost_path,ctx$plan,s,"begin",0L,1L,list(retry=FALSE)))
invisible(cost("recover",reason="qualification_pre_dispatch_interruption"))
stopifnot(cost("report")$identity$status[[1L]]=="Interrupted")
stopifnot(cost("report")$costs$shared$status=="Withheld")
invisible(cost("run",0L,TRUE))
remaining <- seq.int(1L,ctx$plan$identity$declared_units-1L)
invisible(cost("run",remaining))
r <- cost("audit",0:1)
stopifnot(all(r$identity$status=="Recorded"),r$identity$attempts[[1L]]==2L)
for(stage in names(r$costs)){
    reference <- vapply(r$measurements,function(x)x[[stage]]$end-x[[stage]]$start,numeric(1))
    close(r$costs[[stage]]$contributions,reference)
    close(r$costs[[stage]]$value,mean(reference))
    stopifnot(r$costs[[stage]]$status=="Available")
}
close(r$shared_path_cost,r$costs$shared$contributions+r$costs$incremental$contributions)
cat("PM14 PASS: actual standalone/shared/incremental clock observations, no double charge, durable interruption and untimed scientific replay\n")
