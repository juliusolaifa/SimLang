args <- commandArgs(TRUE)
stopifnot(length(args)==3L)
root <- normalizePath(args[[1L]])
evidence <- normalizePath(args[[2L]])
library(SimLang,lib.loc=args[[3L]])
ns <- asNamespace("SimLang")
f <- function(n)get(n,ns)
sha <- function(p)digest::digest(file=p,algo="sha256",serialize=FALSE)
hash <- function(x)digest::digest(serialize(x,NULL,version=3),algo="sha256",serialize=FALSE)
native_dir <- file.path(root,"qualification/a4")
artifact <- function(name)file.path(evidence,name)
numeric_value <- function(x)f("sl_c4_values")(x$outcome)
tsv <- function(a,path)write.table(a,artifact(path),sep="\t",quote=FALSE,row.names=FALSE,na="")
ncheck <- 0L
check <- function(ok,label=deparse(substitute(ok))) {
    ncheck <<- ncheck+1L
    if(!isTRUE(ok))stop(sprintf("A4 check %d failed. %s",ncheck,paste(label,collapse=" ")),call.=FALSE)
}
near <- function(x,y,tol=2e-8)check(length(x)==length(y)&&all(is.finite(x))&&all(is.finite(y))&&
    all(abs(as.double(x)-as.double(y))<=tol*pmax(1,abs(as.double(y)))))
budget <- read.delim(file.path(native_dir,"REGISTERED_BUDGET.tsv"),check.names=FALSE)
check(all(budget$maximum[budget$scope=="supplied diagnostics"]==0L))
check(packageVersion("SimLang")=="0.0.0.9210"&&packageVersion("digest")=="0.6.39")
check(sha(f("sl_installed_manifest")())=="90aa13eb184a5c50eff1d01f099556605bd419519426534991af31cdeea74a9a")
check(sha(artifact("Q3-supplied-results.rds"))=="4aa1be30c157647c8ff45e435a36ce4ef3f7db6338ffd71053c65795a63cdf2e")
check(sha(artifact("Q3-supplied-typed-operands.rds"))=="8154b2ff125a31f548dea97840a607e110fd3bf1673dd63c173352177a5f429f")

meter <- new.env()
meter$forbidden <- 0L
deny <- quote({meter$forbidden <- meter$forbidden+1L;stop("A4 attempted work outside a zero-fit, zero-dispatch gate",call.=FALSE)})
for(n in c("sl_rc2_unit_local","sl_rc2_generator_local","sl_rc2_sample_local","sl_5b_step",
           "sl_regression_fit_local","sl_regression_host_local","sl_rc2_glm_call_local","sl_w3d3_fit_local"))
    suppressMessages(trace(n,deny,where=ns,print=FALSE))
for(n in c("lm","lm.fit","glm","glm.fit"))
    suppressMessages(trace(n,deny,where=asNamespace("stats"),print=FALSE))
tab <- list()
row <- function(probe,result,code,detail) {
    tab[[length(tab)+1L]] <<- data.frame(probe,result,code,detail)
    tsv(do.call(rbind,tab),"DIAGNOSTIC_RESULTS.tsv")
    cat(probe,result,code,detail,"\n")
}
refusal <- function(label,expr,codes=NULL) {
    v <- tryCatch(force(expr),error=identity)
    check(inherits(v,"error")&&any(startsWith(class(v),"simlang_")),label)
    code <- if(is.null(v$code))class(v)[[1L]]else v$code
    if(!is.null(codes))check(code %in% codes,label)
    row(label,"Refused",code,conditionMessage(v))
    invisible(v)
}
compile <- function(s)sl_compile(charToRaw(enc2utf8(s)),"a4-diagnostics","r1",capability="common_probability")
source_path <- file.path(native_dir,"A4_StatisticalInference.siml")
source <- sl_read(source_path)
parsed <- sl_parse_source(source)
decl <- parsed$tree$declarations
check(length(decl)==4L)
check(identical(vapply(decl, `[[`,character(1),"tag"),
    c("method_declaration","study_declaration","execute_declaration","report_declaration")))
study <- decl[[2L]]
check(study$name=="A4StatisticalInference")
row("Complete A4 module parser","Passed",sha(source_path),"One study with one reusable method, execute and report")
refusal("Complete A4 common compile",compile(rawToChar(source)),"TEMPLATE_TARGET_PROFILE")

resources <- list(max_scenarios=8,max_units=32,max_streams=32,max_elements_per_unit=80,
    max_observations=960,max_elements=1920,max_primitives=1440,max_methods=64,max_shared=0,
    max_fits=48,max_attempts=1,reserve_units=0)
v <- sl_validate(source,"a4-statistical-inference","r1","common_probability",
    study="A4StatisticalInference",resources=resources)
saveRDS(v,artifact("a4-prospective-refusal.rds"))
check(!isTRUE(v$dispatch_authorized))
check(any(grepl("TEMPLATE_TARGET_PROFILE",capture.output(str(v,max.level=8)),fixed=TRUE)))
row("Complete A4 prospective plan","Refused","TEMPLATE_TARGET_PROFILE","No admitted plan, allocation or dispatch")

probe <- paste(readLines(file.path(native_dir,"RegressionProbe.siml"),warn=FALSE),collapse="\n")
base <- compile(probe)
check(length(base$scenarios)==1L&&!isTRUE(base$dispatch_authorized))
row("Inherited coefficient and SE binding","Passed","static_control","Same-fit vector projections")
change <- function(old,new,s=probe) {
    check(grepl(old,s,fixed=TRUE),old)
    sub(old,new,s,fixed=TRUE)
}
local_binding <- function(line)change("    output point",paste0("    ",line,"\n    output point"))
refusal("Regression slope SE local projection",
    compile(local_binding("s = model_standard_errors(fit)")),"REGRESSION_PROJECTION")
refusal("Regression slope coordinate expression",
    compile(local_binding('b = coefficient_coordinate(fit, "slope")')))
refusal("Registered residual degrees of freedom",
    compile(local_binding("d = residual_degrees_of_freedom(fit)")))
refusal("Fitted log likelihood projection",
    compile(local_binding("ll = log_likelihood(fit)")))
refusal("Scenario-guarded restricted fit",
    compile(local_binding('restricted = if(model == 2, stats::regression(RFormula("y ~ 1"), data = data(x, y), model = model), 0)')))
refusal("ConfidenceSet port allowlist",
    compile(local_binding("output interval_port : ConfidenceSet(slope) = 0")),"TEMPLATE_PORT_PROFILE")
refusal("PValue port allowlist (isolated role)",
    compile(local_binding("output p_port : PValue(slope) = 0.5")),"TEMPLATE_PORT_PROFILE")
refusal("TestDecision port allowlist (isolated role)",
    compile(local_binding("output decision_port : TestDecision(slope) = 1 == 1")),"TEMPLATE_PORT_PROFILE")
for(kind in c("coverage","mean_interval_length","rejection_rate","size","power"))
    refusal(paste("Common metric binder",kind),
        compile(change("failure_rate(Full.point)",paste0(kind,"(Full.point)"))))
refusal("Privately bound generating slope",
    compile(change("n = context.n","n = context.beta1")),"TEMPLATE_SOURCE_PRIVATE")
a3 <- sl_read(file.path(root,"qualification/a3-r1/A3_RegressionAndCountModel.siml"))
cap <- sl_validate(a3,"a4-fit-ceiling-control","r1","common_probability",resources=resources)
check(any(grepl("RC2_RESOURCE",capture.output(str(cap,max.level=8)),fixed=TRUE)))
saveRDS(cap,artifact("blanket-fit-budget-refusal.rds"))
row("Two unconditional fits across the original roster","Refused","RC2_RESOURCE_WORK",
    "64 fit slots exceed the A4 48-fit ceiling. Control only, no substitute A4 source.")


# Exercise the production nominal-role kernels with already scoped source roles.
old_profile <- f("sl_installed_profile")()
old_source <- sl_read(file.path(root,"qualification/wave2/MeanTests.study.siml"))
metadata <- read.delim(file.path(root,"qualification/wave2/MeanTests.nominal.tsv"),colClasses="character")
legacy_key <- function(kind,id)f("sl_key")(kind,f("sl_i3_path")("wave2","MeanTests",id),"r1")
meta <- list(schema="SimLang-W2B1-metadata-v0.1",source_sha256=metadata$source_sha256[[1L]],
    study=legacy_key("study","study"),entries=lapply(seq_len(nrow(metadata)),function(i)
        list(port=list(producer=legacy_key("method",metadata$method[[i]]),output=metadata$output[[i]]),
            target=legacy_key("target",metadata$target[[i]]),level=metadata$level[[i]],
            rule=metadata$rule[[i]],boundary=metadata$boundary[[i]])))
legacy <- f("sl_w2b1_contracts")(old_source,old_profile,"wave2","r1",meta)
reg <- legacy$static$ir$rho
decisions <- unlist(legacy$scenarios[[1L]]$roles,recursive=FALSE,use.names=FALSE)
check(length(decisions)==2L)
d <- decisions[[1L]]
other <- decisions[[2L]]
q <- d$qualifiers
p <- f("sl_d_role")(reg,"PValue",d$identity,f("sl_c_type")("Probability"),
    list(port=q$port,test=q$test,convention="two_sided"))
decision <- function(d,boundary="retain_on_equality"){
    q <- d$qualifiers
    q$level <- "0.05"
    q$rule <- "p_lt_alpha"
    q$boundary <- boundary
    f("sl_d_role")(reg,"TestDecision",d$identity,d$carrier,q)
}
check(!f("sl_d_test_relation")(reg,p,decision(d))$runnable)
refusal("Wrong test identity",f("sl_d_test_relation")(reg,p,decision(other)),"TEST_ALIGNMENT")
wrong <- unlist(legacy$scenarios[[2L]]$roles,recursive=FALSE,use.names=FALSE)[[1L]]
refusal("Wrong hypothesis instance",f("sl_d_test_relation")(reg,p,decision(wrong)),"TARGET_ALIGNMENT")
refusal("Incompatible significance tie rule",
    f("sl_d_test_relation")(reg,p,decision(d,"reject_on_equality")),"DECISION_RULE")
row("Inherited nominal inferential relations","Passed","legacy_role_controls",
    "Exact test identity, hypothesis instance and boundary, with no calibration or dispatch.")

profile <- f("sl_installed_profile")()
value <- function(x) {
    check(x$status=="Available"&&!isTRUE(x$dispatch_authorized))
    numeric_value(x)
}
evaluate <- function(expr,state=list(env=list(),store=list()))f("sl_e4_core")(
    expr,profile,state$env,state$store,"a4-supplied",rc2=TRUE)
state <- function(x) {
    type <- f("sl_c_type")("Real")
    env <- lapply(x,function(a)f("sl_c_binding")(type,authorized=TRUE))
    store <- lapply(names(x),function(n)
        f("sl_e4_input")(f("sl_a4_realize")(type,list(x[[n]]),"native",n),type))
    list(env=env,store=setNames(store,names(x)))
}
legacy_interval <- function(expr,s=state(list()))f("sl_w1c4_core")(NULL,s,expr,profile,"a4-interval")
normal_interval <- evaluate("interval(0.2, 0.3)")
check(normal_interval$status=="Diagnostic"&&normal_interval$outcome$code=="UNSUPPORTED_CARRIER")
row("Common interval representation","Refused",normal_interval$outcome$code,"Legacy preview exists")
backward <- legacy_interval("interval(2, 1)")
check(backward$status=="Diagnostic"&&backward$outcome$code=="MATHEMATICAL_DOMAIN")
zero <- evaluate("b / s",state(list(b=0.2,s=0)))
check(zero$status!="Available")
negative <- evaluate("sqrt(-0.00001)")
check(negative$status!="Available")
row("Zero SE, reversed interval and negative square root","Passed","guarded",
    "Numeric controls only. No native LR classification.")
for(level in c("0","1","-0.1","1.1"))
    refusal(paste("Nominal level",level),f("sl_d_level")(level),"LEVEL")
check(identical(f("sl_d_level")("0.05"),f("sl_b_scalar")("0.05")$exact))
check(identical(f("sl_d_level")("0.95"),f("sl_b_scalar")("0.95")$exact))

registry <- f("sl_regression_registry_local")()
x <- rep(c(-1,1),each=10)
check(f("sl_regression_validity_local")(registry$normal_full,rep(1,20),as.double(seq_len(20)))$reason=="rank_deficient_design")
check(f("sl_regression_validity_local")(registry$poisson_full,x,c(rep(0,10),rep(2,10)))$reason=="poisson_finite_mle_nonexistent")
check(f("sl_regression_validity_local")(registry$poisson_full,x,c(rep(2,10),rep(0,10)))$reason=="poisson_finite_mle_nonexistent")
check(f("sl_regression_validity_local")(registry$poisson_intercept,x,rep(0,20))$reason=="poisson_finite_mle_nonexistent")
check(f("sl_regression_validity_local")(registry$poisson_intercept,x,c(rep(0,10),rep(2,10)))$status=="Available")
row("A3 prefit validity controls","Passed","rank_and_existence","Zero fitting calls")

ops <- readRDS(artifact("Q3-supplied-typed-operands.rds"))
fits <- readRDS(artifact("Q3-supplied-results.rds"))
check(length(ops)==4L&&length(fits)==8L)
out <- list()
fit_digest <- character()
for(i in seq_along(ops)){
    a <- ops[[i]]
    b <- fits[[2L*i-1L]]
    c <- fits[[2L*i]]
    x <- numeric_value(a$generated$record$observed$x)
    y <- numeric_value(a$generated$record$observed$y)
    n <- a$n
    normal <- a$family=="Normal"
    check(identical(x,rep(c(-1,1),each=n/2L))&&length(y)==n&&n %in% c(20L,40L))
    check(hash(a$generated$record)==a$generated$sha256)
    for(r in list(b,c)){
        got <- r$fit$record
        check(got$observation_sha256==a$generated$sha256&&r$observation_sha256==a$generated$sha256&&
            got$operands_sha256==hash(list(x,y))&&hash(got)==r$fit$sha256&&identical(got$unit,a$task$unit)&&
            identical(got$plan_id,a$task$plan_id)&&identical(got$invocation,r$method)&&got$fit$status=="Available")
        fit_digest <- c(fit_digest,r$fit$sha256)
    }
    p <- b$fit$record$fit
    r <- c$fit$record$fit
    check(identical(p$estimated,list("intercept","slope"))&&identical(r$estimated,list("intercept"))&&
        identical(r$coefficient_bits$slope,"0000000000000000")&&length(r$se_bits)==1L)
    project <- function(receipt,se=FALSE) {
        kind <- if(se)"model_standard_errors"else"coefficients"
        type <- f("sl_c_type")(if(se)"NonnegativeReal"else"Real",list(f("sl_c_dim")(2L)))
        f("sl_regression_projection_local")(receipt,"a4-retained-projection",list(type=type,kind=kind))
    }
    point <- value(project(b$fit))
    se <- value(project(b$fit,TRUE))
    near(point,b$point,0); near(se,b$se,0)
    check(all(se>0))
    # Gaussian and Poisson references are analytical for the fixed balanced design.
    if(normal){
        beta <- c(mean(y),mean(x*y))
        qr_residual <- y-beta[[1L]]-beta[[2L]]*x
        se_ref <- sqrt(sum(qr_residual^2)/(n*(n-2L)))
    }else{
        totals <- c(sum(y[x==-1]),sum(y[x==1]))
        check(all(totals>0)&&sum(y)>0&&isTRUE(p$diagnostics$converged)&&isTRUE(r$diagnostics$converged))
        rates <- totals/(n/2)
        beta <- c(mean(log(rates)),diff(log(rates))/2)
        se_ref <- sqrt(sum(1/totals)/4)
        near(c$point,c(log(mean(y)),0))
        near(c$se,1/sqrt(sum(y)))
    }
    near(point,beta)
    near(se,rep(se_ref,2L))
    s <- state(list(b=point[[2L]],s=se[[2L]],df=as.double(n-2L)))
    stat <- value(evaluate("b / s",s))
    reference_stat <- beta[[2L]]/se_ref
    near(stat,reference_stat)
    u <- value(evaluate("2 * cdf(Normal(0, 1), -abs(b / s))",s))
    k <- value(evaluate("quantile(Normal(0, 1), 0.975)",s))
    near(u,2*stats::pnorm(abs(reference_stat),lower.tail=FALSE))
    near(k,stats::qnorm(0.975),2e-14)
    add <- function(procedure,stat,df,pvalue,critical,limits,li0=NA_real_,li1=NA_real_,restricted_id="") {
        out[[length(out)+1L]] <<- data.frame(family=a$family,n,procedure,statistic=stat,df,pvalue,
            reject=pvalue<0.05,critical,lower=limits[[1L]],upper=limits[[2L]],
            restricted_loglik=li0,full_loglik=li1,full_fit_sha256=b$fit$sha256,restricted_fit_sha256=restricted_id)
    }
    interval <- function(k,critical) {
        q <- legacy_interval("interval(b - k * s, b + k * s)",state(list(b=point[[2L]],s=se[[2L]],k=k)))
        check(q$status=="Available"&&q$outcome$payload$kind=="closed_interval"&&!isTRUE(q$dispatch_authorized))
        bits <- q$outcome$payload[c("lower_bits","upper_bits")]
        lim <- unname(vapply(bits,f("sl_a4_unhex"),numeric(1)))
        near(lim,beta[[2L]]+c(-1,1)*critical*se_ref)
        near(do.call(f("sl_c4_interval_length"),unname(bits))$value,diff(lim),0)
        lim
    }
    comp <- function(k)f("sl_w2b2_compare_bits")(f("sl_a4_hex")(abs(stat)),f("sl_a4_hex")(k))
    check(identical(comp(k)$decision,u<0.05))
    add("Normal Wald",stat,NA_integer_,u,k,interval(k,stats::qnorm(0.975)))
    if(normal){
        w <- value(evaluate("2 * cdf(StudentT(df), -abs(b / s))",s))
        kt <- value(evaluate("quantile(StudentT(df), 0.975)",s))
        near(w,2*stats::pt(abs(reference_stat),n-2L,lower.tail=FALSE))
        near(kt,stats::qt(0.975,n-2L),2e-14)
        check(identical(comp(kt)$decision,w<0.05))
        add("Student t",stat,n-2L,w,kt,interval(kt,stats::qt(0.975,n-2L)))
    }else{
        # Independent analytic log-likelihood using the receipts' coefficients.
        ll1 <- sum(stats::dpois(y,exp(point[[1L]]+point[[2L]]*x),log=TRUE))
        ll0 <- sum(stats::dpois(y,exp(c$point[[1L]]),log=TRUE))
        constant <- sum(lgamma(y+1))
        near(ll1,sum(totals*log(rates)-totals)-constant)
        near(ll0,sum(y)*log(mean(y))-sum(y)-constant)
        statistic <- 2*(ll1-ll0)
        check(is.finite(statistic)&&statistic>=0)
        tail <- value(evaluate("2 * cdf(Normal(0, 1), -sqrt(lr))",state(list(lr=statistic))))
        near(tail,stats::pchisq(statistic,1L,lower.tail=FALSE),2e-14)
        add("Likelihood ratio",statistic,1L,tail,stats::qchisq(0.95,1L),rep(NA_real_,2L),
            ll0,ll1,c$fit$sha256)
    }
}
tsv(do.call(rbind,out),"SUPPLIED_INFERENCE_REFERENCES.tsv")
check(length(fit_digest)==8L&&!anyDuplicated(fit_digest))
row("Q3 fit receipt projections and supplied reference arithmetic","Passed","8 archived fits",
    "Native CDFs and quantiles, legacy interval and decision previews. Likelihoods computed independently. Zero fits.")

binary <- f("sl_c4_inferential_binary")
rate <- c(1,0,1,1)
check(binary(rate,4L,4L,"coverage")$value==0.75)
check(binary(rate,4L,4L,"rejection_rate")$denominator==4L)
check(binary(rate,4L,4L,"size",TRUE)$value==0.75)
check(binary(rate,4L,4L,"power",FALSE)$value==0.75)
check(binary(rate,4L,4L,"size",FALSE)$status=="EmptyEligibleCohort")
check(binary(rate,4L,4L,"power",NA)$reason=="unknown_eligibility")
check(binary(c(NA,0,1,1),4L,4L,"rejection_rate")$status=="Withheld")
check(is.null(binary(c(NA,0,1,1),4L,4L,"rejection_rate")$denominator))
q <- f("sl_c4_interval_length_reduce")(c(1,2,3,4),4L,4L)
near(q$value,2.5,0)
se_binary <- f("sl_c4_binary_rate_mcse")(3L,4L)
bernoulli_plugin <- sqrt(0.75*0.25/4)
near(se_binary,sd(rate)/2,2e-14)
check(se_binary>bernoulli_plugin)
paired <- f("sl_c4_paired_binary_mcse")(list(n00=0L,n01=1L,n10=1L,n11=2L))
near(paired$mcse,sd(c(-1,1,0,0))/2,2e-14)
zero_pair <- f("sl_c4_paired_binary_mcse")(list(n00=2L,n01=0L,n10=0L,n11=2L))
check(zero_pair$mcse==0&&!zero_pair$population_zero_variance_established)
row("Existing inferential reduction and MCSE kernels","Passed","internal_only",
    "Exact denominators and eligibility, explicit missing-role withholding, unpaired and paired variance conventions differ.")

roster <- expand.grid(n=c(20L,40L),family=c("Gaussian","Poisson"),beta1=c(0,0.5),KEEP.OUT.ATTRS=FALSE)
roster$beta0 <- 0.5
roster$replicates <- 4L
roster$responses <- roster$n*roster$replicates
roster$primitives <- ifelse(roster$family=="Gaussian",2L,1L)*roster$responses
roster$fit_ceiling <- ifelse(roster$family=="Gaussian",1L,2L)*roster$replicates
roster$procedures <- 2L*roster$replicates
check(identical(unname(colSums(roster[c("replicates","responses","primitives","fit_ceiling","procedures")])),
    c(32,960,1440,48,64)))
tsv(roster,"ANALYTICAL_ROSTER.tsv")
theory <- subset(roster,family=="Gaussian",select=c("n","beta0","beta1"))
theory$df <- theory$n-2L
theory$noncentrality <- theory$beta1*sqrt(theory$n)
theory$student_critical <- stats::qt(.975,theory$df)
theory$wald_critical <- stats::qnorm(.975)
theory$student_coverage <- 2*stats::pt(theory$student_critical,theory$df)-1
theory$wald_coverage <- 2*stats::pt(theory$wald_critical,theory$df)-1
power <- function(k)stats::pt(-k,theory$df,ncp=theory$noncentrality)+
    stats::pt(k,theory$df,ncp=theory$noncentrality,lower.tail=FALSE)
theory$student_reject <- power(theory$student_critical)
theory$wald_reject <- power(theory$wald_critical)
near(theory$student_reject[theory$beta1==0],rep(0.05,2L),2e-12)
near(theory$wald_reject[theory$beta1==0],1-theory$wald_coverage[theory$beta1==0],2e-12)
tsv(theory,"GAUSSIAN_EXACT_REFERENCES.tsv")

check(meter$forbidden==0L)
tsv(data.frame(native_fits=0,independent_fits=0,scientific_attempts=0,responses=0,rng_transitions=0,
    native_a4_procedures=0,ledger_events=0,ledger_bytes=0,checkpoint_bytes=0,guard_calls=meter$forbidden),
    "COMPUTATIONAL_ACCOUNTING.tsv")
cat("A4 DIAGNOSTIC PASS.",ncheck,"assertions. A4 native acceptance NO-GO. Zero scientific work.\n")
