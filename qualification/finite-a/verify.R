args <- commandArgs(TRUE)
stopifnot(length(args)==2L)
root <- normalizePath(args[[1L]])
library(SimLang,lib.loc=normalizePath(args[[2L]]))
fn <- function(n)get(n,asNamespace("SimLang"))
profile <- fn("sl_installed_profile")()
raw <- function(x)charToRaw(enc2utf8(x))
load <- function(path)sl_read(file.path(root,path))
close <- function(actual,expected)stopifnot(isTRUE(all.equal(actual,expected,tolerance=5e-12,check.attributes=FALSE)))
refuse <- function(value,code=NULL) {
    e <- tryCatch(force(value),error=identity)
    stopifnot(inherits(e,"error"),is.null(code)||identical(e$code,code))
}

source <- load("finite-a/BinaryIntercept.siml")
namespace <- "finite-closure";revision <- "binary-intercept-r1";study <- "BinaryInterceptStudy"
purpose <- "compare_known_marginal_center"
graph <- function(action,path=NULL,slots=NULL,retry=FALSE,reason=NULL,store=NULL,anchor=NULL)
    sl_finite_graph(source,namespace,revision,study,action,path,slots,retry,reason,purpose,store,anchor)
refuse(sl_finite_graph(source,namespace,revision,study,"plan"),"FINITE_GRAPH_ACCESS")
refuse(sl_finite_graph(source,namespace,revision,study,"plan",purpose="other_use"),"ORACLE_REGISTRATION")
refuse(sl_finite_graph(source,namespace,"wrong-revision",study,"plan",purpose=purpose),"ORACLE_REGISTRATION")
refuse(sl_finite_graph(raw(paste(rawToChar(source),"# changed")),namespace,revision,study,"plan",purpose=purpose),"ORACLE_REGISTRATION")
plan <- graph("plan")
stopifnot(plan$identity$declared_units==4L,plan$identity$declared_streams==12L,
    isFALSE(plan$dispatch_authorized),isFALSE(plan$scientific_admission))
path <- tempfile()
invisible(graph("start",path))
life <- fn("sl_finite_graph_lifecycle_local")(source,namespace,revision,study,purpose)
p <- life$context$plan
s <- fn("sl_c5_event_scan_local")(path,p,life$header,life$validator)
invisible(fn("sl_c5_event_append_local")(path,p,s,"begin",2L,1L,list(retry=FALSE),life$validator))
invisible(graph("recover",path,reason="qualification_pre_dispatch_interruption"))
stopifnot(graph("report",path)$rows[[1L]]$cells$OracleRMSE$status=="Withheld")
r <- graph("run",path,2L,retry=TRUE)
stopifnot(r$status[[3L]]=="Recorded")
r <- graph("run",path,c(3L,0L,1L))
stopifnot(all(r$status=="Recorded"),r$attempts[[3L]]==2L)
cols <- lapply(r$terminal,function(q){
    v <- q$record
    e <- v$generator_audit$records
    u <- as.integer(e$U$sample$numerators[[1L]] / 4294967088 < .5)
    close(fn("sl_c4_values")(e$location$result$outcome)[[1]],1+u)
    z <- function(d,sigma){
        t <- d$sample$numerators / 4294967088
        1+u+sigma*sqrt(-2*log(t[c(1,3,5,7)]))*cos(2*pi*t[c(2,4,6,8)])
    }
    x <- z(e$X,1);y <- z(e$Y,2)
    close(unlist(fn("sl_c4_values")(v$generator_audit$observed$X$outcome)),x)
    close(unlist(fn("sl_c4_values")(v$generator_audit$observed$Y$outcome)),y)
    stopifnot(identical(names(v$releases),c("X","Y")),
        identical(e$X$parents,"U"),identical(e$Y$parents,"U"),
        identical(e$U$sample$primitive_steps,1L),identical(e$X$sample$primitive_steps,8L),
        identical(e$Y$sample$primitive_steps,8L),all(vapply(v$methods,function(m)
            identical(m$admission$estimate$status,"Admitted"),logical(1))))
    ids <- vapply(v$methods,function(m)if(is.null(m$regime))"ordinary"else"oracle","")
    stopifnot(sum(ids=="oracle")==1L)
    values <- vapply(v$methods,function(m)fn("sl_m1_numeric_bits_local")(m$outputs$estimate$record$result,"TEST"),0.0)
    close(unname(values),c(mean(x),stats::var(y),mean((y-1.5)^2)-.25))
    values
})
snapshot <- graph("report",path)
cells <- snapshot$rows[[1L]]$cells
error <- do.call(rbind,cols) - matrix(rep(c(1.5,4,4),each=4),nrow=4L)
want <- sqrt(colMeans(error^2))
close(vapply(cells[c("LocationRMSE","VarianceRMSE","OracleRMSE")],function(x)x$value,0.0),want)
stopifnot(is.null(cells$VarianceRMSE$regime),is.null(cells$LocationRMSE$regime),
    identical(cells$OracleRMSE$regime$revision,"LC80-r1"),
    !any(c("generator_audit","release","reference_bits","observation") %in% names(cells$OracleRMSE)))
invisible(graph("audit",path,0L))
archive <- tempfile();dir.create(archive)
anchor <- graph("export",path,store=archive)
stopifnot(identical(graph("inspect",store=archive,anchor=anchor),snapshot))
q <- r$terminal[[1L]]
q$record$releases$Y$value_sha256 <- q$record$releases$X$value_sha256
q$sha256 <- fn("sl_w1e4_hash")(q$record)
refuse(life$validator(q,p,0L),"FINITE_GRAPH_CUSTODY")
et <- r$terminal[[1L]]$record
m <- et$methods[[1L]]
wrong <- et$releases;wrong$X <- wrong$Y
equal_payload <- et$generator_audit
equal_payload$observed$Y <- equal_payload$observed$X
wrong$X$value_sha256 <- fn("sl_w1e4_hash")(equal_payload$observed$X)
refuse(fn("sl_finite_graph_session_local")(life$context,list(unit=et$unit),m$invocation,
    equal_payload,wrong),"FINITE_GRAPH_RELEASE")
o <- life$context$oracle
regime <- o$identity$regimes[[o$registration[["consumer"]]]]
granted <- regime$identity$grants[[1L]]$source_token
information <- fn("sl_d_information")(o$policy,granted)
stopifnot(fn("sl_d_access")(o$policy,m$invocation,information)$status=="denied")
base <- fn("sl_c15b_resolve")(source,profile,namespace,revision,study)
private <- fn("sl_i3_path")(fn("sl_key_token")(p$identity$generator),"local","U")
token <- base$source_nodes[[private]]
stopifnot(identical(base$policy$sources[[token]]$class,"generator_private"),
    fn("sl_d_access")(base$policy,m$invocation,fn("sl_d_information")(base$policy,token))$status=="denied")
bad <- sub("X | U ~ Normal(location, 1)","X | Y ~ Normal(location, 1)",rawToChar(source),fixed=TRUE)
refuse(fn("sl_c16a_elaborate")(raw(bad),profile,namespace,revision,study))
# The ordinary endpoint case uses the same science path and retains the reservation.
endpoint <- rawToChar(source);Encoding(endpoint)<-"UTF-8"
endpoint <- gsub("    method OracleVariance[^
]*
|        OracleRMSE[^
]*
","",endpoint)
endpoint <- sub("OracleRMSE, ","",endpoint,fixed=TRUE)
endpoint <- sub("Bernoulli(0.5)","Bernoulli(0)",endpoint,fixed=TRUE)
endpoint <- sub("mu : ℝ = 1.5","mu : ℝ = 1",endpoint,fixed=TRUE)
endpoint <- sub("replicates = 4","replicates = 1",endpoint,fixed=TRUE)
ed <- function(action,path,slots=NULL)
    sl_finite_graph(raw(endpoint),namespace,"endpoint-r1",study,action,path,slots)
ep <- tempfile()
invisible(ed("start",ep))
ev <- ed("run",ep,0L)
on <- ev$terminal[[1L]]$record$generator_audit$records$U
stopifnot(identical(ev$status,"Recorded"),on$allocation$budget==1L,
    on$sample$primitive_steps==0L,length(on$sample$numerators)==0L)
cat("LC51 LC56 LC80 PASS: actual Bernoulli/Normal graph, independent replay of both release values, ordinary/oracle outcomes, retry, protected report and producer mutation\n")

weighted <- load("finite-a/WeightedNormalMethods.siml")
ns <- "finite-a";rv <- "weighted-r1";st <- "ReboundNormalMethods"
path <- tempfile()
invisible(sl_m1_execute(weighted,ns,rv,st,path,"start"))
result <- function(x=weighted)sl_finite_weighted_report(x,ns,rv,st,path,"DesignWeights","LocationBias")
stopifnot(result()$status=="Withheld")
invisible(sl_m1_execute(weighted,ns,rv,st,path,"run",0:7))
w <- result()
ordinary <- sl_m1_report(weighted,ns,rv,st,path)
stopifnot(w$status=="Available",length(w$identity$scenario_map)==2L)
roster <- sl_m1_plan(weighted,ns,rv,st)$identity$blocks
counts <- vapply(roster[names(ordinary$rows)],function(x)x$count==4L,logical(1))
val <- vapply(ordinary$rows,function(x)x$cells$LocationBias$value,0.0)
close(w$value,.25*val[counts]+.75*val[!counts])
bad <- raw(sub("second_weight = 0.75","second_weight = 0.5",rawToChar(weighted),fixed=TRUE))
refuse(result(bad),"DESIGN_WEIGHT_NORMALIZATION")
bad <- raw(sub("second = Eight","second = Four",rawToChar(weighted),fixed=TRUE))
refuse(result(bad),"FINITE_WEIGHT_ROSTER")
cat("LC46 PASS: source-declared tagged measure, exact normalized weights, duplicate collapse, live scenario contributions and withheld incomplete cohort\n")
