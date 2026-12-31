source(file.path(commandArgs(TRUE)[[1L]],"qualification/a4-r1/helpers.R"))
no_optimizers()
no_dispatch()
forbidden <- c("sl_regression_fit_local","sl_rc2_fit_from_state_local")
for(n in forbidden)
    suppressMessages(trace(n,quote(stop("Unbudgeted fit boundary",call.=FALSE)),where=ns,print=FALSE))
orig <- ctx()
p <- orig$context$plan
h <- p$identity
check(!p$dispatch_authorized&&!p$scientific_admission&&length(h$blocks)==8L&&h$declared_units==32L)
check(identical(unlist(h$resources$declared_work),
    c(observations=960,elements=1920,primitives=1440,methods=32,shared=0,fits=48,procedures=64)))
for(field in c("max_fits","max_procedures")){
    small<-policy()
    small[[field]]<-small[[field]]-1
    refuse(f("sl_rc2_resource_inventory_local")(small,h$resources$roster,h$blocks,
        orig$context$verified$scenarios,h$methods),"RC2_RESOURCE_WORK")
}
witnesses <- setNames(vector("list",length(h$scenario_order)),h$scenario_order)
roster <- do.call(rbind,lapply(h$scenario_order,function(sid){
    m <- orig$context$verified$scenarios[[sid]]$methods[[1L]]
    full <- h$blocks[[sid]]$streams$y$row_family=="Normal"
    active <- sum(vapply(m$ports,function(z)!identical(z$active,FALSE),logical(1)))
    fits <- Filter(function(z)!is.null(z$adapter)&&!identical(z$active,FALSE),m$locals)
    check(length(m$ports)==10L&&active==if(full)8L else 7L)
    check(length(fits)==if(full)1L else 2L)
    check(sum(vapply(m$inference,function(z)isTRUE(z$active),logical(1)))==2L)
    check(identical(m$ports$wald_probability$role$identity,m$ports$wald_decision$role$identity))
    check(!identical(m$ports$wald_probability$role$qualifiers$test,m$ports$student_probability$role$qualifiers$test))
    point <- m$ports$point
    witness <- f("sl_regression_mcse_model_local")(orig$context,sid,point$port,m,point)
    check(identical(is.null(witness),!full))
    if(full)check(identical(witness$basis$kind,"independent_fixed_design_gaussian")&&
        identical(witness$basis$scenario,sid)&&identical(witness$target,point$role$identity)&&
        all(unlist(witness$basis$row_steps)==2L))
    witnesses[sid] <<- list(witness)
    data.frame(scenario=sid,family=h$blocks[[sid]]$streams$y$row_family,replications=4L,
        declared_ports=10L,active_ports=active,active_fits=length(fits),procedures=2L,
        prospective_gaussian_model_basis=!is.null(witness))
}))
write_tsv(roster,"A4-prospective-roster.tsv")
put(witnesses,"A4-prospective-model-bases.rds")
put(p,"A4-prospective-plan.rds")
write_tsv(data.frame(source_sha256=h$source_sha256,manifest_sha256=h$software_manifest_sha256,
    plan_id=p$plan_id,allocation_sha256=hash(h$allocation)), "A4-prospective-identity.tsv")
legacy_fit <- file.path(evidence,"Q3-supplied-results.rds")
legacy_data <- file.path(evidence,"Q3-supplied-typed-operands.rds")
check(sha(legacy_fit)=="4aa1be30c157647c8ff45e435a36ce4ef3f7db6338ffd71053c65795a63cdf2e")
check(sha(legacy_data)=="8154b2ff125a31f548dea97840a607e110fd3bf1673dd63c173352177a5f429f")
received <- readRDS(legacy_fit)
supplied <- readRDS(legacy_data)
project <- function(receipt,kind,coordinate=NULL,type="Real")
    f("sl_inf_coordinate_local")(receipt,list(type=f("sl_c_type")(type),kind=kind,coordinate=coordinate),"Q3-received")
equations <- list()
for(i in seq_along(supplied)){
    a <- supplied[[i]]
    b <- received[[2L*i-1L]]
    c <- received[[2L*i]]
    x <- values(a$generated$record$observed$x)
    y <- values(a$generated$record$observed$y)
    n <- a$n
    check(identical(x,rep(c(-1,1),each=n/2L))&&length(y)==n)
    check(hash(a$generated$record)==a$generated$sha256)
    for(z in list(b,c)){
        q <- z$fit$record
        check(hash(q)==z$fit$sha256&&identical(q$observation_sha256,a$generated$sha256)&&
            identical(q$operands_sha256,hash(list(x,y)))&&identical(q$unit,a$task$unit))
    }
    beta <- values(project(b$fit,"coordinate","slope"))
    se <- values(project(b$fit,"coordinate_se","slope","NonnegativeReal"))
    fixed <- project(c$fit,"coordinate_se","slope","NonnegativeReal")
    check(fixed$status=="Unavailable"&&fixed$outcome$reasons[[1L]]$code=="fixed_coordinate_has_no_se")
    near(values(project(c$fit,"coordinate","slope")),0,0)
    gaussian <- a$family=="Normal"
    if(gaussian){
        near(beta,mean(x*y))
        near(se,sqrt(sum((y-mean(y)-mean(x*y)*x)^2)/(n*(n-2L))))
        near(n-b$fit$record$fit$diagnostics$rank,n-2L,0)
    }else{
        totals <- c(sum(y[x==-1]),sum(y[x==1]))
        near(beta,diff(log(totals/(n/2)))/2)
        near(se,sqrt(sum(1/totals)/4))
    }
    stat <- beta/se
    profile <- f("sl_installed_profile")()
    calc <- function(text)values(f("sl_e4_core")(text,profile,list(),list(),"A4-R1-supplied",rc2=TRUE))
    normal_p <- calc(sprintf("2 * cdf(Normal(0, 1), %.17g)",-abs(stat)))
    near(normal_p,2*pnorm(-abs(stat)),1e-13)
    normal_k <- calc("quantile(Normal(0, 1), 0.975)")
    near(normal_k,qnorm(.975),1e-13)
    endpoint <- function(k){
        text<-sprintf("interval(%.17g, %.17g)",beta-k*se,beta+k*se)
        v<-f("sl_w1c4_core")(NULL,list(env=list(),store=list()),text,profile,"A4-R1-supplied-interval")
        check(v$status=="Available")
        as.double(vapply(v$outcome$payload[c("lower_bits","upper_bits")],f("sl_a4_unhex"),numeric(1)))
    }
    normal_limits <- endpoint(normal_k)
    near(normal_limits,beta+c(-1,1)*qnorm(.975)*se)
    if(gaussian){
        alternate <- calc(sprintf("2 * cdf(StudentT(%d), %.17g)",n-2L,-abs(stat)))
        near(alternate,2*pt(-abs(stat),n-2L),1e-13)
        critical <- calc(sprintf("quantile(StudentT(%d), 0.975)",n-2L))
        near(critical,qt(.975,n-2L),1e-13)
        near(endpoint(critical),beta+c(-1,1)*qt(.975,n-2L)*se)
    }else{
        means <- totals/(n/2L)
        observed <- f("sl_inf_poisson_objective_local")(totals,rep(n/2L,2),means)
        target <- sum(totals*log(means)-(n/2L)*means)
        check(observed[[1L]]<=target&&observed[[2L]]>=target)
        llf <- sum(dpois(y,exp(b$point[[1L]]+b$point[[2L]]*x),log=TRUE))
        llr <- sum(dpois(y,exp(c$point[[1L]]),log=TRUE))
        lr <- 2*(llf-llr)
        alternate <- calc(sprintf("2 * cdf(Normal(0, 1), -sqrt(%.17g))",lr))
        near(alternate,pchisq(lr,df=1L,lower.tail=FALSE),1e-13)
    }
    equations[[i]]<-data.frame(family=a$family,n,beta,se,statistic=stat,p_wald=normal_p,p_other=alternate,
        lower=normal_limits[[1L]],upper=normal_limits[[2L]],parent_fit_sha256=b$fit$sha256)
}
write_tsv(do.call(rbind,equations),"SUPPLIED_REFERENCE_COMPARISONS.tsv")

# These operands are arithmetic fixtures, never execution receipts in a
# ledger. The historical Q3 evidence above retains its original custody.
sample_x <- rep(c(-1,1),each=10L)
sample_y <- rep(c(1,3),each=10L)
profiles <- f("sl_regression_registry_local")(TRUE)
make_operand <- function(type,beta,rows=sample_y){
    key <- paste0("poisson_",type,"_inference")
    entry <- profiles[[key]]
    rank <- if(type=="full")2L else 1L
    v <- list(status="Available",coefficient_bits=as.list(setNames(vapply(beta,f("sl_a4_hex"),character(1)),
        c("intercept","slope"))),estimated=entry$estimated,
        diagnostics=list(converged=TRUE,rank=rank),host_attempted=FALSE)
    v$inference <- f("sl_inf_fit_evidence_local")(entry,v,sample_x,rows,rank,20L-rank)
    a <- list(plan_id="supplied",unit=list(scenario="supplied",replicate=1L),observation_sha256="supplied",
        operands_sha256=hash(list(sample_x,rows)),invocation="supplied",name=type,fit=v)
    list(record=a,sha256=hash(a))
}
full <- make_operand("full",c(log(3)/2,log(3)/2))
restrict <- make_operand("intercept",c(log(2),0))
lr <- f("sl_inf_lr_local")
truth <- 2*sum(c(10,30)*log(2*c(10,30)/40))
value <- lr(full,restrict,sample_x,sample_y,"supplied-lr")
check(value$status=="Available")
near(values(value),truth,1e-12)
check(f("sl_a4_unhex")(value$proof$ordering_bits[[1L]])>0)
bad <- restrict
bad$record$observation_sha256 <- "wrong-observation"
bad$sha256 <- hash(bad$record)
check(lr(full,bad,sample_x,sample_y,"supplied-mismatch")$outcome$reasons[[1L]]$code=="incompatible_likelihood_operands")
check(lr(restrict,full,sample_x,sample_y,"supplied-nonnested")$outcome$reasons[[1L]]$code=="unsupported_likelihood_nesting")
check(lr(full,restrict,rev(sample_x),sample_y,"supplied-wrong-design")$status=="Unavailable")
bad <- restrict
bad$record$fit$inference$likelihood$bits <- f("sl_a4_hex")(1)
bad$sha256 <- hash(bad$record)
check(lr(full,bad,sample_x,sample_y,"supplied-wrong-likelihood")$outcome$reasons[[1L]]$code=="incompatible_likelihood_value")
equal_y <- rep(2,20L)
equal_full <- make_operand("full",c(log(2),0),equal_y)
equal_restricted <- make_operand("intercept",c(log(2),0),equal_y)
equal <- lr(equal_full,equal_restricted,sample_x,equal_y,"supplied-tie")
check(equal$status=="Available"&&values(equal)==0&&equal$proof$basis=="structurally_equal_fitted_likelihood")
# An arbitrarily small represented change gives uncertain ordering. No clamp.
rounded <- make_operand("full",c(log(2),1e-10),equal_y)
uncertain<-lr(rounded,equal_restricted,sample_x,equal_y,"supplied-uncertain")
check(uncertain$status=="Unavailable"&&uncertain$outcome$reasons[[1L]]$code=="likelihood_order_unresolved")
negative<-make_operand("full",c(log(2),0.1),equal_y)
check(lr(negative,equal_restricted,sample_x,equal_y,"supplied-negative")$status=="Unavailable")
bad<-full
bad$record$fit$se_bits$slope<-f("sl_a4_hex")(0)
bad$sha256<-hash(bad$record)
check(project(bad,"coordinate_se","slope","NonnegativeReal")$outcome$reasons[[1L]]$code=="invalid_statistical_se")
check(f("sl_regression_validity_local")(profiles$poisson_full_inference,sample_x,rep(c(0,2),each=10L))$reason==
    "poisson_finite_mle_nonexistent")
refuse(f("sl_d_level")("1"),"LEVEL")
refuse(f("sl_d_level")("0"),"LEVEL")

m <- orig$context$verified$scenarios[[h$scenario_order[[1L]]]]$methods[[1L]]
rr <- orig$context$verified$ir$rho
wrong <- m$ports$wald_decision$role
refuse(f("sl_d_test_relation")(rr,m$ports$student_probability$role,wrong),"TEST_ALIGNMENT")
other <- orig$context$verified$scenarios[[h$scenario_order[[2L]]]]$methods[[1L]]$ports$wald_decision$role
refuse(f("sl_d_test_relation")(rr,m$ports$wald_probability$role,other),"TARGET_ALIGNMENT")
refuse(f("sl_inf_branch_local")(sl_parse_source(charToRaw("if(a == 2, 1, not_applicable())"),"expression")$tree,
    list(a=list(status="satisfied",actual=list(source=list(form="observed"),value=f("sl_b_scalar")("2"))))),
    "INFERENCE_GUARD")
near(f("sl_c4_binary_rate_mcse")(3L,4L),sd(c(1,1,1,0))/2,1e-15)
near(f("sl_c4_paired_binary_mcse")(list(n00=1L,n01=1L,n10=2L,n11=0L))$mcse,
    sd(c(0,-1,1,1))/2,1e-15)
check(f("sl_c4_inferential_binary")(c(1,NA_real_),2L,2L,"coverage")$status=="Withheld")
check(f("sl_c4_inferential_binary")(c(1,0),2L,2L,"size",FALSE)$status=="EmptyEligibleCohort")
near(f("sl_c4_inferential_binary")(c(1,0),2L,2L,"power",FALSE)$value,0.5,0)
near(f("sl_c4_interval_length_reduce")(c(1,3),2L,2L)$value,2,0)

source(file.path(dir,"supplied-inference-boundaries.R"))
supplied_inference_boundaries(orig, lr, full, restrict, sample_x, sample_y)

# Prospectively bind the actual custody source, without opening a ledger.
fixed_life<-ctx(TRUE)
fixed_plan<-fixed_life$context$plan
check(fixed_plan$identity$resources$declared_work$primitives==0&&
    fixed_plan$identity$resources$declared_work$fits==6&&
    fixed_plan$identity$resources$declared_work$procedures==8&&
    fixed_plan$identity$resources$declared_work$observations==4&&
    fixed_plan$identity$resources$declared_work$elements==160)
put(fixed_plan,"DETERMINISTIC_PROSPECTIVE_PLAN.rds")
source(file.path(dir,"supplied-method.R"))
supplied_method(fixed_life)
write_tsv(data.frame(native_fits=0L,independent_fits=0L,unit_attempts=0L,rng_transitions=0L),
    "SUPPLIED_WORK.tsv")
cat("A4-R1 SUPPLIED AND PROSPECTIVE PASS.",count,"assertions. Zero scientific attempts, fits and RNG transitions.\n")
