a <- commandArgs(TRUE)
stopifnot(length(a) %in% 2:3)
library(SimLang,lib.loc=normalizePath(a[[2L]]))
preflight <- length(a)==3L && identical(a[[3L]],"preflight")
stopifnot(length(a)==2L || preflight)
root <- normalizePath(a[[1L]])
ns <- asNamespace("SimLang")
f <- function(n)get(n,ns)
q <- setNames(integer(10L),paste0("Q",1:10))
check <- function(g,ok,...) {
    q[[g]] <<- q[[g]]+1L
    if(!isTRUE(ok))stop(sprintf("RC3 %s assertion %d failed: %s %s",g,q[[g]],
        paste(deparse(substitute(ok)),collapse=" "),paste(...,collapse=" ")),call.=FALSE)
}
near <- function(g,x,y)check(g,length(x)==length(y)&&
    all(abs(as.double(x)-as.double(y))<=1e-10*pmax(1,abs(as.double(y)))))
error_code <- function(g,expr,code) {
    e <- tryCatch(force(expr),error=identity)
    check(g,inherits(e,"error")&&identical(e$code,code),c(e$code,e$message))
}
seed <- function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))
    get(".Random.seed",.GlobalEnv,inherits=FALSE) else NULL
seed_before <- seed()
kind_before <- RNGkind()
key <- f("sl_key_token")
hex <- f("sl_a4_hex")
value <- f("sl_c4_values")
units <- c("unit1","unit2","unit3")
columns <- c("11","12","22")
out <- file.path(getwd(),"rc3-evidence")
dir.create(out,showWarnings=FALSE)
plan_budget <- read.delim(file.path(root,"qualification","rc3","COMPUTATION_PLAN.tsv"),check.names=FALSE)

.rc3_counters <- new.env(parent=emptyenv())
tracked <- c("sl_rc2_sample_local","sl_5b_step","sl_rc2_fit_from_state_local",
    "sl_c4_scalar_functional","sl_c4_joint_moments","sl_6c_moments","sl_c4_comparison",
    "sl_rc3_weighted_local")
for(n in tracked){
    .rc3_counters[[n]] <- 0L
    tracer <- substitute({
        c3 <- get(".rc3_counters",.GlobalEnv)
        c3[[entry]] <- c3[[entry]]+1L
    },list(entry=n))
    suppressMessages(trace(n,tracer=tracer,where=ns,print=FALSE))
}

# Q1: inherited operation, sampling and component contracts are present.
info <- sl_capabilities()
check("Q1",length(getNamespaceExports("SimLang"))==38L)
check("Q1",identical(names(f("sl_rc2_sampler_profiles")()),
    c("Normal","Bernoulli","PointMass","StudentT","MVNormal","Binomial","Poisson","Uniform","Exponential")))
check("Q1",length(f("sl_c2_catalog")())==55L&&length(f("sl_c2_rc2s_signatures")())==8L)
check("Q1",is.null(info$operation_realizations[[f("sl_i3_path")("call","covariance_factor")]]))
check("Q1",identical(info$validation$common_probability$execution_scope,"bounded_explicit_serial_probability_graph"))
check("Q1",identical(f("sl_6c_contract")("fixed_iid_normal_mean_delta_v1")$mc_denominator,"R"))
book <- read.delim(system.file("provenance","specification-revisions.tsv",package="SimLang"))
check("Q1",identical(book$revision,c("v0.4.1","v0.5.0-rc8 plus adopted editorial revision","v1.0.0")))
check("Q1",identical(plan_budget$declared_units[1L],3L)&&identical(plan_budget$primitive_transitions[1L],24L))

# Q2: separate contributions and transformations.
e <- c(-1,1,2)
theta <- 3
for(metric in c("bias","mse","rmse","mae")){
    r <- f("sl_rc3_scalar_reduce_local")(list(operation=metric),e+theta,theta,3L,3L)
    check("Q2",r$status=="Available"&&r$denominator==3L)
    near("Q2",r$value,switch(metric,bias=2/3,mse=2,rmse=sqrt(2),mae=4/3))
}
check("Q2",identical(f("sl_c4_inferential_binary")(c(1,0,1),3L,3L,"size",FALSE)$status,
    "EmptyEligibleCohort"))
check("Q2",identical(f("sl_c4_inferential_binary")(c(1,0,1),3L,3L,"power",FALSE)$value,2/3))
check("Q2",identical(f("sl_c4_interval_length")(hex(-2),hex(3))$value,5))
check("Q2",identical(f("sl_c4_point_functional")(c(Inf,1),0,"bias",2L,2L)$reason,"nonfinite_estimate"))
error_code("Q2",f("sl_c4_point_functional")(c(NaN,1),0,"bias",2L,2L),"POINT_CONTRIBUTIONS")

# Q3: eligibility, incomplete evidence and failure are different events.
p <- f("sl_rc3_scalar_reduce_local")(list(operation="bias"),c(1,NA,2),0,3L,2L)
check("Q3",p$status=="Withheld"&&is.null(p$denominator)&&p$reason=="incomplete_declared_cohort")
p <- f("sl_rc3_scalar_reduce_local")(list(operation="bias"),c(1,NA,2),0,3L,3L)
check("Q3",p$status=="Withheld"&&p$reason=="incomplete_admitted_operands")
p <- f("sl_fixed_terminal_failure_local")(4L,1L,0L,1L)
check("Q3",p$status=="Withheld"&&is.null(p$denominator))
check("Q3",f("sl_fixed_terminal_failure_local")(4L,0L,0L,1L)$value==1/4)
s <- f("sl_c4_population_states")(c("Covered","TerminalScientificFailure","ValidReferenceUnavailable","Pending"),4L)
check("Q3",identical(s$successful,c(TRUE,FALSE,TRUE,NA))&&identical(s$available,c(TRUE,FALSE,FALSE,NA)))
r <- f("sl_c7_penalty_reduce_local")(c("Covered","Uncovered","TerminalScientificFailure"),3L,2)
near("Q3",r$value,1);check("Q3",r$denominator==3L)
r <- f("sl_c7_penalty_reduce_local")(c("Covered","Uncovered","Unresolved"),3L,2)
check("Q3",r$status=="Withheld"&&is.null(r$denominator))
near("Q3",f("sl_c4_joint_success_coverage")(3L,1L,1L,1L)$value,1/3)
condition <- setNames(rep(TRUE,4L),c("fixed_iid_outer","finite_second_moment","population_regular","reference_compatible"))
ratio <- f("sl_c4_regular_delta")(list(c(2,0,4),c(1,0,1)),units,units,c("loss","eligible"),
    c("loss","eligible"),3L,"conditional_ratio",condition)
near("Q3",ratio$point,3)
ratio0 <- f("sl_c4_regular_delta")(list(rep(0,3),rep(0,3)),units,units,c("loss","eligible"),
    c("loss","eligible"),3L,"conditional_ratio",condition)
check("Q3",ratio0$status=="UndefinedObservedDenominator")

# Q4: ordered, potentially singular represented sample covariance.
joint <- f("sl_c4_joint_moments")(list(1:3+0,2*(1:3),rep(4,3)),units,units,columns,columns,3L)
check("Q4",joint$status=="MomentsAvailable"&&joint$denominator==3L&&
    identical(names(joint$mean),columns)&&joint$covariance_denominator=="R-1")
near("Q4",joint$mean,c(2,4,4))
near("Q4",joint$physical_covariance,matrix(c(1,2,0,2,4,0,0,0,0),3L))
check("Q4",identical(unname(joint$observed_zero_variation),c(FALSE,FALSE,TRUE))&&
    !joint$population_zero_variance_established&&!joint$scientific_admission)
error_code("Q4",f("sl_c4_joint_moments")(list(1:3+0,2*(1:3),rep(4,3)),units,units,
    rev(columns),columns,3L),"CONTRIBUTION_ALIGNMENT")
m <- f("sl_c4_joint_moments")(list(1.0),units[1L],units[1L],"x","x",1L)
check("Q4",m$status=="InsufficientReplications")
m <- f("sl_c4_joint_moments")(list(c(1,NA,3)),units,units,"x","x",2L)
check("Q4",m$status=="Withheld"&&m$joint_available==2L)
error_code("Q4",f("sl_c4_joint_moments")(list(c(1,Inf,3)),units,units,"x","x",3L),"CONTRIBUTION_VALUES")
m <- f("sl_c4_joint_moments")(list(c(-1e160,0,1e160)),units,units,"x","x",3L)
check("Q4",m$status=="MomentsAvailable"&&m$physical_unrepresentable[1L,1L]&&is.finite(m$scale[[1L]]))

# Q5: independent known moments, zero variation, unsupported premises.
mc <- f("sl_6c_moments")(e)
near("Q5",mc$mcse,c(sqrt(7)/3,sqrt(1/8)))
near("Q5",mc$covariance$physical,matrix(c(7/9,1/(3*sqrt(2)),1/(3*sqrt(2)),1/8),2L))
mc0 <- f("sl_6c_moments")(rep(0,3))
check("Q5",mc0$status[["rmse"]]=="NonregularObservedZeroRMSE"&&mc0$zero_sample_variation[["bias"]])
condition[["finite_second_moment"]] <- NA
z <- f("sl_c4_regular_delta")(list(e^2),units,units,"squares","squares",3L,"sqrt_expectation",condition)
check("Q5",z$status=="Withheld"&&z$reason=="model_premises_unestablished"&&!z$uncertainty_authorized)

# Q6: joint pairing checks and covariance of the difference.
pn <- c("left","right")
contrast <- matrix(c(1,-1),1L,dimnames=list("difference",pn))
pm <- setNames(rep(TRUE,6L),c("fixed_iid_outer","finite_second_moment","population_regular",
    "reference_compatible","joint_dependence_compatible","conditional_population_model"))
pair <- function(k=units,recorded=3L,pop="complete_eligible",mask=list(rep(TRUE,3),rep(TRUE,3)),
    premises=pm,side=c(2,3,0))f("sl_c4_comparison")(list(c(1,3,-1),side),k,units,pn,pn,recorded,
    mask,pop,contrast,"identity",premises,"scenario","scenario")
r <- pair()
near("Q6",r$point,-2/3);near("Q6",r$mcse,1/3)
check("Q6",r$uncertainty_status=="ConditionalNumericalPreviewAvailable"&&
    !r$scientific_admission&&r$denominator==3L)
error_code("Q6",pair(rev(units)),"CONTRIBUTION_ALIGNMENT")
error_code("Q6",pair(c("unit1","unit1","unit3")),"CONTRIBUTION_ALIGNMENT")
pm[["conditional_population_model"]] <- FALSE
r <- pair(pop="jointly_available",mask=list(c(TRUE,FALSE,TRUE),rep(TRUE,3)),premises=pm)
check("Q6",r$denominator==2L&&r$uncertainty_status=="Withheld"&&r$uncertainty_reason=="model_premises_unestablished")
r <- pair(mask=list(c(TRUE,NA,TRUE),rep(TRUE,3)))
check("Q6",r$status=="Withheld"&&is.null(r$denominator))

# Q7: exact fixed weights, optional supplied joint covariance, no fallback.
names2 <- c("scenario1","scenario2")
weights <- setNames(list(c(1,4),c(3,4)),names2)
wx <- setNames(c(2,6),names2)
loadings <- matrix(c(2,0,1,3),2L,byrow=TRUE,dimnames=list(names2,c("a","b")))
wp <- setNames(rep(TRUE,4L),c("fixed_linear_map","joint_covariance_model",
    "reference_compatible","replication_structure_compatible"))
z <- f("sl_rc3_weighted_local")(weights,wx,names2,loadings,wp)
near("Q7",z$value,5);near("Q7",z$uncertainty$standard_deviation,sqrt(106)/4)
check("Q7",!z$uncertainty$scientific_admission&&!z$uncertainty$covariance_estimated)
check("Q7",is.null(f("sl_rc3_weighted_local")(weights,wx,names2)$uncertainty))
wp[["joint_covariance_model"]] <- FALSE
z <- f("sl_rc3_weighted_local")(weights,wx,names2,loadings,wp)
check("Q7",z$uncertainty$status=="Withheld"&&z$value==5)
wx[[2L]] <- NA_real_
z <- f("sl_rc3_weighted_local")(weights,wx,names2,loadings,wp)
check("Q7",z$status=="Withheld"&&is.null(z$value)&&is.null(z$uncertainty))
error_code("Q7",f("sl_rc3_weighted_local")(weights,rev(wx),names2),"RC3_WEIGHT_ALIGNMENT")
error_code("Q7",f("sl_rc3_weighted_local")(setNames(list(c(1,4),c(1,4)),names2),wx,names2),"RC3_WEIGHT_MEASURE")

# Q8 and Q9: actual source-access and request bindings before any execution.
file <- system.file("examples","rc3","CommonNormalMetrics.siml",package="SimLang",mustWork=TRUE)
src <- sl_read(file)
namespace <- "rc3-qualification"
revision <- "r1"
cap <- "common_probability"
store <- "results/rc3-common-metrics"
label <- "rc3-common-metrics"
mutate <- function(s,old,new)charToRaw(enc2utf8(sub(old,new,rawToChar(s),fixed=TRUE)))
validate <- function(s=src)sl_validate(s,namespace,revision,cap)
check("Q8",identical(validate()$status,"ProspectivePlanValidated"))
c0 <- sl_compile(src,namespace,revision,capability=cap)
check("Q8",!c0$dispatch_authorized&&!c0$scientific_admission&&!c0$runnable)
life <- f("sl_rc2_lifecycle_local")(src,namespace,revision,store=store,snapshot_label=label)
ctx <- life$context
h <- ctx$plan$identity
sid <- h$scenario_order[[1L]]
keys <- setNames(life$header$request$keys,life$header$request$columns)
check("Q8",f("sl_rc3_normal_model_local")(ctx,sid,list(evaluation=keys$Bias)))
stopifnot(h$declared_units==3L&&h$declared_streams==3L)
r <- validate(mutate(src,"mean(X)","mean(X) + center"))
check("Q8",r$status=="ContractRefused"&&r$diagnostics[[1L]]$code=="TEMPLATE_BODY_REFERENCE")
r <- validate(mutate(src,"Bias = bias(First.point)","Bias = bias(First.point, uncertainty = none)"))
check("Q8",r$status=="ContractRefused"&&r$diagnostics[[1L]]$code=="RC3_UNCERTAINTY_REQUEST")
r <- validate(mutate(src,"paired_difference(Bias, OtherBias)","paired_difference(Bias, Risk)"))
check("Q8",r$status=="ContractRefused"&&r$diagnostics[[1L]]$code=="RC3_PAIR_ALIGNMENT")
r <- validate(mutate(src,"mcse(Bias)","mcse(RiskMCSE)"))
check("Q8",r$status=="ContractRefused"&&r$diagnostics[[1L]]$code=="RC3_EVALUATION_ORDER")
p0 <- mutate(src,"Normal(center, 1)","PointMass(center)")
pc <- f("sl_rc2_lifecycle_local")(p0,namespace,revision,store=store,snapshot_label=label)$context
check("Q8",!f("sl_rc3_normal_model_local")(pc,pc$plan$identity$scenario_order[[1L]],list(evaluation=keys$Bias)))
variant <- charToRaw(enc2utf8(gsub("RootError","RenamedRoot",rawToChar(src),fixed=TRUE)))
variant <- mutate(variant,"mean(X)","mean(x = X)")
check("Q9",identical(validate(variant)$status,"ProspectivePlanValidated"))
check("Q9",!identical(f("sl_m1_source_hash")(src),f("sl_m1_source_hash")(variant)))
modified <- mutate(variant,"fit = First.point","fit = Second.point")
check("Q9",identical(validate(modified)$status,"ProspectivePlanValidated"))

# Structured result coordinates stay source-bound. An empty prefix
# provides neither moments nor a model premise.
structured <- sl_read(file.path(root,"qualification","rc1","structured.siml"))
structured <- mutate(structured,"bias(Rotate.rotated, uncertainty = none)",
    "bias(Rotate.rotated)\n        StructuredMCSE = mcse(RotatedBias)")
structured <- mutate(structured,"table(RotatedBias)","table(RotatedBias, StructuredMCSE)")
check("Q4",identical(validate(structured)$status,"ProspectivePlanValidated"))
args0 <- list(structured,NULL,NULL,namespace,revision,cap,"results/rc1-structured",
    "rc1-structured",file.path(out,"structured-empty"))
invisible(do.call(sl_execute,c(args0,action="start")))
strow <- do.call(sl_report,args0)$rows[[1L]]$cells
check("Q4",identical(strow$RotatedBias$coordinates,c("1","2"))&&
    identical(strow$StructuredMCSE$status,"Withheld")&&is.null(strow$StructuredMCSE$value))

# Qualified weighted point production route, checked at an empty retained prefix.
weighted <- sl_read(file.path(root,"qualification","finite-a","WeightedNormalMethods.siml"))
wa <- list(weighted,"rc3-weight-regression","r1","ReboundNormalMethods",file.path(out,"weighted-empty"))
invisible(do.call(sl_m1_execute,c(wa,action="start")))
z <- do.call(sl_finite_weighted_report,c(wa,list(measure="DesignWeights",evaluation="LocationBias")))
check("Q7",z$status=="Withheld"&&is.null(z$value)&&identical(z$uncertainty,"NotRequested"))

path <- file.path(out,"native-ledger")
labels <- list(src,NULL,NULL,namespace,revision,cap,store,label,path)
start <- do.call(sl_execute,c(labels,action="start"))
check("Q8",identical(start$recorded,0L))
initial <- do.call(sl_report,labels)$rows[[sid]]$cells
check("Q3",initial$Bias$status=="Withheld"&&initial$Bias$cohort$pending==3L&&is.null(initial$Bias$denominator))
check("Q3",initial$Paired$status=="Withheld"&&initial$BiasMCSE$status=="Withheld")

recorded <- 0L
retained_calls <- 0L
retained_steps <- 0L
if(!preflight){
    prior <- Sys.getenv("RC3_RETAINED_EVIDENCE")
    stopifnot(nzchar(prior))
    prior_ledger <- file.path(prior,"native-ledger")
    check("Q8",identical(readRDS(file.path(path,"header.rds")),
        readRDS(file.path(prior_ledger,"header.rds"))))
    events <- list.files(prior_ledger,"^e-[[:digit:]]+[.]rds$",full.names=TRUE)
    check("Q8",length(events)==6L&&all(file.copy(events,path)))
    run <- readRDS(file.path(prior,"public-run.rds"))
    recorded <- run$recorded
    saveRDS(run,file.path(out,"public-run.rds"))
    check("Q8",identical(recorded,3L),capture.output(str(run)))
    state <- f("sl_c5_event_scan_local")(path,ctx$plan,life$header,life$validator)
    report <- do.call(sl_report,labels)
    saveRDS(list(plan=ctx$plan,report=report),file.path(out,"plan-report.rds"))
    check("Q8",identical(report,readRDS(file.path(prior,"plan-report.rds"))$report))
    cells <- report$rows[[sid]]$cells
    samples <- lapply(state$terminal,function(t)t$record$observation$record$records$Y$sample)
    retained_calls <- length(samples)
    retained_steps <- sum(vapply(samples,function(s)s$primitive_steps,integer(1)))
    check("Q10",retained_calls==recorded&&retained_steps==plan_budget$primitive_transitions[1L])
    errors <- vapply(state$terminal,function(t){
        x <- value(t$record$observation$record$observed$Y$outcome)
        check("Q4",length(x)==4L&&all(is.finite(x)))
        sum(x)/4
    },numeric(1))
    expected <- c(Bias=mean(errors),Risk=sqrt(mean(errors^2)),MeanSquare=mean(errors^2),Absolute=mean(abs(errors)))
    for(n in names(expected)){
        check("Q2",cells[[n]]$status=="Available"&&cells[[n]]$denominator==3L)
        near("Q2",cells[[n]]$value,expected[[n]])
    }
    near("Q2",cells$Staged$value,expected[["Risk"]])
    near("Q6",cells$Paired$value,0)
    check("Q6",cells$PairedMCSE$status=="ModelBasedMCSEAvailable")
    near("Q6",cells$PairedMCSE$value,0)
    check("Q6",!cells$PairedMCSE$population_zero_variance_established)
    h0 <- cbind(errors,errors^2)
    J <- diag(c(1,1/(2*sqrt(mean(errors^2)))))
    V <- J%*%stats::cov(h0)%*%J/3
    near("Q5",cells$BiasMCSE$value,sqrt(V[1L,1L]))
    near("Q5",cells$RiskMCSE$value,sqrt(V[2L,2L]))
    near("Q5",cells$StagedMCSE$value,sqrt(V[2L,2L]))
    near("Q5",cells$BiasMCSE$joint$physical,V)
    check("Q5",identical(vapply(cells$BiasMCSE$joint$evaluations,key,character(1)),
        unname(vapply(keys[c("Bias","Risk")],key,character(1))))&&
        identical(cells$BiasMCSE$point_sha256,f("sl_w1e4_hash")(cells$Bias)))
    check("Q8",identical(report$identity$prefix_tip,state$tip)&&
        identical(report$snapshot_id,f("sl_w1e4_hash")(report$identity)))
    wrong <- cells$Bias
    wrong$port$producer$id <- "wrong-even-if-numerically-equal"
    error_code("Q8",f("sl_rc3_column_local")(ctx,sid,1:3,wrong),"RC3_CONTRIBUTION_CUSTODY")
    wrong <- cells$Bias
    wrong$contributions <- rev(wrong$contributions)
    error_code("Q6",f("sl_rc3_column_local")(ctx,sid,1:3,wrong),"RC3_CONTRIBUTION_CUSTODY")
    refs <- data.frame(unit=1:3,error=errors,squared_error=errors^2)
    write.table(refs,file.path(out,"independent-contributions.tsv"),sep="\t",row.names=FALSE,quote=FALSE)
}

reference <- readLines(system.file("library-reference","SimLang-Standard-Library-Reference.md",package="SimLang",mustWork=TRUE),warn=FALSE)
start_doc <- which(reference=="~~~simlang")
end_doc <- which(reference=="~~~"&seq_along(reference)>start_doc)[1L]
check("Q10",length(start_doc)==1L&&all(vapply(reference[seq.int(start_doc+1L,end_doc-1L)],function(x)
    grepl(x,rawToChar(src),fixed=TRUE),logical(1))))
check("Q10",identical(seed(),seed_before)&&identical(kind_before,RNGkind()))
check("Q10",.rc3_counters$sl_rc2_sample_local==0L&&
    .rc3_counters$sl_5b_step==0L&&.rc3_counters$sl_rc2_fit_from_state_local==0L)
accounting <- data.frame(rc3_stochastic_units=recorded,retained_generator_calls=retained_calls,
    retained_primitive_transitions=retained_steps,
    new_stochastic_units=0L,generator_calls=.rc3_counters$sl_rc2_sample_local,
    primitive_transitions=.rc3_counters$sl_5b_step,fits=.rc3_counters$sl_rc2_fit_from_state_local,
    retries=0L,replays=0L,inherited_rc2_units=24L,regenerated_rc2_units=0L,
    scalar_reductions=.rc3_counters$sl_c4_scalar_functional,joint_moments=.rc3_counters$sl_c4_joint_moments,
    normal_joint_mcse=.rc3_counters$sl_6c_moments,paired_comparisons=.rc3_counters$sl_c4_comparison,
    weighted_reductions=.rc3_counters$sl_rc3_weighted_local)
write.table(accounting,file.path(out,"computation.tsv"),sep="\t",row.names=FALSE,quote=FALSE)
for(g in names(q))cat(sprintf("RC3 %s %s PASS; %d focused assertions\n",g,
    if(preflight)"PREFLIGHT"else"NATIVE",q[[g]]))
print(accounting,row.names=FALSE)
