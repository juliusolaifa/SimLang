source(file.path(commandArgs(TRUE)[[1L]],"qualification/a3-r1/helpers.R"))
check(as.character(packageVersion("SimLang"))=="0.0.0.9210")
prevent(c("sl_rc2_unit_local","sl_rc2_generator_local","sl_rc2_sample_local","sl_5b_open","sl_5b_step"))
stage <- "Q1"
entries <- f("sl_regression_registry_local")()
valid <- f("sl_regression_validity_local")
full <- entries$poisson_full
reduced <- entries$poisson_intercept
x <- rep(c(-1,1),each=10)
positive <- rep(c(1,2),10)
zero <- numeric(20L)
check(identical(valid(full,x,positive)$status,"Available"))
for(y in list(positive*(x==-1),positive*(x==1),zero))
    check(identical(valid(full,x,y)$reason,"poisson_finite_mle_nonexistent"))
check(identical(valid(reduced,x,positive*(x==1))$status,"Available"))
check(identical(valid(reduced,x,zero)$reason,"poisson_finite_mle_nonexistent"))
check(identical(valid(full,c(-1,0,1),c(0,3,0))$status,"Available"))
check(identical(valid(full,rep(1,20L),positive)$reason,"rank_deficient_design"))
check(identical(valid(reduced,rep(1,20L),positive)$status,"Available"))
check(identical(valid(full,x,positive[-1L])$status,"Invalid"))
check(identical(valid(full,x,replace(positive,1L,-1))$status,"Invalid"))
check(identical(valid(full,x,replace(positive,1L,1.25))$status,"Invalid"))
check(identical(valid(full,x,replace(positive,1L,4097))$status,"Unresolved"))
disposition <- f("sl_regression_result_local")
check(identical(disposition(full,list(converged=FALSE),list(),NULL)$reason,"glm_iteration_nonconvergence"))
check(identical(disposition(full,NULL,list(),"backend failure")$reason,"external_adapter_error"))
check(identical(disposition(full,list(converged=TRUE),list("boundary"),NULL)$reason,"external_adapter_warning"))
missing_information <- structure(list(coefficients=setNames(c(0.5,0.25),c("(Intercept)","x")),
    rank=2L,converged=TRUE),class="lm")
z <- disposition(full,missing_information,list(),NULL)
check(z$status=="Available"&&is.null(z$se_bits))
missing_information$coefficients[[2L]] <- Inf
check(identical(disposition(full,missing_information,list(),NULL)$reason,"regression_numerical_rank_or_coefficient"))
expr <- function(s)f("sl_e4_core")(s,profile,list(),list(),"a3-row-domain",rc2=TRUE)
z <- expr("IndependentPoisson(vector([0, 2, 0]))")
check(z$status=="Available"&&identical(unlist(z$outcome$payload$rc2$row_steps),c(0L,1L,0L)))
check(expr("IndependentPoisson(vector([1, -1]))")$status!="Available")
check(expr("IndependentPoisson(vector([1, 1025]))")$status=="Unavailable")
check(expr("IndependentNormal(vector([1, 2]), 0)")$status!="Available")
check(expr("IndependentRows(2, vector([1, 2]), 2)")$status!="Available")
check(expr("repeat_blocks(21, -1, 1)")$status!="Available")
done()

# All eight source scenarios and both projected fit structures must pass
# prospective checks before the first supplied-operand fit.
stage <- "Q4"
frozen <- fixture("frozen-A3-source.siml")
check(digest::digest(frozen,algo="sha256",serialize=FALSE)==
    "9c68240743a0231d690b5248e34796ca21e6dc43d369c10c0a13d52530bcce18")
replace_authored_calls <- function(s){
    z <- paste(Filter(function(line)!grepl("^ *#",line),strsplit(rawToChar(s),"\n",fixed=TRUE)[[1L]]),collapse="\n")
    table <- c("RegressionFit("="stats::regression(","RegressionStandardErrors("="model_standard_errors(",
        'vector([coef(fit)["(Intercept)"], coef(fit)["x"]])'="coefficients(fit)",
        'vector([coef(fit)["(Intercept)"], 0])'="coefficients(fit)",
        "BalancedCovariates(n)"="repeat_blocks(n, -1, 1)",
        "RegressionResponses(model, eta, 1)"="IndependentRows(model, eta, 1)")
    for(n in names(table))z <- gsub(n,table[[n]],z,fixed=TRUE)
    paste0(z,"\n")
}
check(identical(charToRaw(enc2utf8(replace_authored_calls(frozen))),source_a3))
ctx <- ctx_make()
h <- ctx$plan$identity
check(h$declared_units==32L&&h$declared_streams==32L&&length(h$scenario_order)==8L&&
    h$resources$roster$max_events==64&&h$replication$seed==20260303L)
check(identical(unname(unlist(h$resources$declared_work)),c(960,1920,1440,64,0,64)))
check(!ctx$plan$dispatch_authorized&&!ctx$plan$scientific_admission)
v <- sl_validate(source_a3,"a3-regression","r1","common_probability",resources=policy())
check(identical(v$status,"ProspectivePlanValidated"),if(length(v$diagnostics))v$diagnostics[[1L]]$message else "")
p <- policy()
p$max_primitives <- 1439
v <- sl_validate(source_a3,"a3-regression","r1","common_probability",resources=p)
check(identical(v$diagnostics[[1L]]$code,"RC2_RESOURCE_WORK"))
invalid_link <- edit(source_a3,'RFormula("y ~ x")','RFormula("y ~ x + offset(x)")')
refuse(ctx_make(invalid_link),"REGRESSION_CONTRACT")
invalid_selector <- edit(source_a3,"model : ℕ₊ = [1, 2]","model : ℕ₊ = [1, 3]")
refuse(ctx_make(invalid_selector),"ROW_FAMILY")
v <- sl_validate(edit(source_a3,"public(n, model)","public(n)"),"a3-regression","r1",
    "common_probability",resources=policy())
check(identical(v$status,"ContractRefused"))
case_rows <- list()
model_witnesses <- list()
for(b in h$blocks){
    task <- f("sl_rc2_task_local")(ctx$plan,b$first_slot)
    scenario <- ctx$verified$scenarios[[b$scenario]]
    nsamp <- values(list(outcome=b$premises$n$outcome))
    family <- b$streams$y$row_family
    cap <- nsamp*if(family=="Normal")2L else 1L
    check(b$replications==4L&&task$streams$y$record$request$budget==cap)
    check(identical(names(scenario$observed),c("x","y")))
    projected <- f("sl_rc2_generator_walk_local")(ctx,task,function(...)list(result=NULL,sample=NULL))
    check(projected$records$y$law$status=="Available",projected$records$y$law$outcome$code)
    near(values(projected$store$x),rep(c(-1,1),each=nsamp/2L),0)
    d <- projected$records$y$law$outcome$payload$rc2
    check(identical(d$family,family)&&d$steps==cap&&length(d$rows)==nsamp)
    beta <- vapply(c("beta0","beta1"),function(n)values(list(outcome=b$premises[[n]]$outcome)),numeric(1))
    ref <- f("sl_rc1_reference_outcome_local")(ctx$verified,profile,scenario$instances[[1L]])
    near(f("sl_c4_values")(ref),beta,0)
    models <- lapply(scenario$methods,function(m){
        check(identical(names(m$inputs),c("n","model","x","y")))
        check(identical(m$inputs$x$actual$source$owner,h$generator)&&
            identical(m$inputs$y$actual$source$owner,h$generator))
        f("sl_rc3_affine_model_local")(ctx,b$scenario,m$ports$point$role$qualifiers$port)
    })
    check(all(vapply(models,is.null,logical(1))==(family=="Poisson")),family)
    if(family=="Normal"){
        check(identical(models[[1L]]$basis,models[[2L]]$basis))
        for(m in models){
            full <- any(m$slope[2L,]!=0)
            expected <- diag(c(1,as.double(full)))/nsamp
            near(tcrossprod(m$slope/m$denominator),expected)
        }
        model_witnesses[b$scenario] <- list(models)
    }
    case_rows[[b$scenario]] <- data.frame(scenario=b$scenario,n=nsamp,family=family,
        beta0=beta[[1L]],beta1=beta[[2L]],transitions_per_unit=cap,replicates=4L,
        plan_sha256=ctx$plan$plan_id)
}
check(length(model_witnesses)==4L)
write_tsv(do.call(rbind,case_rows),"Q4-prospective-roster.tsv")
saveRDS(list(plan=ctx$plan,witnesses=model_witnesses),file.path(out,"Q4-prospective-proof.rds"))
done()

stage <- "Q3 prefit"
# Stage the four deterministic operand sets before invoking the host fitter.
b <- Filter(function(b)values(list(outcome=b$premises$beta1$outcome))==0.5,h$blocks)
delivery <- function(law,stream,name){
    d <- law$outcome$payload$rc2
    k <- d$steps
    numerators <- floor(seq(0.18,0.86,length.out=k)*4294967088)
    u <- numerators*(1/4294967088)
    z <- f("sl_rc2_transform_local")(law$outcome,u,numerators)
    check(z$status=="Available",z$code)
    n <- stream$response_rows
    x <- rep(c(-1,1),each=n/2)
    eta <- 0.5+0.5*x
    ref <- if(d$family=="Normal")eta+sqrt(-2*log(u[2*seq_len(n)-1]))*cos(2*pi*u[2*seq_len(n)])else
        stats::qpois(u,exp(eta))
    near(z$value,ref,if(d$family=="Normal")2e-15 else 0)
    result <- f("sl_a4_realize")(stream$type,as.list(z$value),"native","supplied-row-transform",n)
    list(result=f("sl_e4_record")(result,exact=rep(d$family=="Poisson",n)),
        sample=NULL)
}
observe <- function(task,x,y){
    row <- list(producer=h$generator,unit=task$unit,plan_id=task$plan_id,
        observed=list(x=x,y=y),status="Available")
    list(record=row,sha256=hash(row))
}
supplied <- function(task,n,name,x){
    entry <- ctx$verified$scenarios[[task$unit$scenario]]$observed[[name]]
    t <- entry$type
    o <- f("sl_a4_realize")(t,as.list(x),"native","supplied-data",n)
    check(o$status=="Available")
    f("sl_e4_record")(o,exact=rep(TRUE,n))
}
inputs <- lapply(b,function(block){
    task <- f("sl_rc2_task_local")(ctx$plan,block$first_slot)
    n <- task$streams$y$response_rows
    family <- task$streams$y$row_family
    x <- rep(c(-1,1),each=n/2)
    y <- if(family=="Normal")0.5+0.5*x+rep(c(-0.25,0.25),length.out=n)else rep(c(1,2,3,2),length.out=n)
    z <- f("sl_rc2_generator_walk_local")(ctx,task,delivery)
    check(!z$halt&&identical(names(z$store)[(length(z$store)-2L):length(z$store)],c("x","eta","y")))
    list(task=task,n=n,family=family,
        direct=observe(task,supplied(task,n,"x",x),supplied(task,n,"y",y)),
        generated=observe(task,z$store$x,z$store$y))
})
stopifnot(length(inputs)==4L)
m <- ctx$verified$scenarios[[inputs[[1L]]$task$unit$scenario]]$methods[[1L]]
r <- inputs[[1L]]
wrong <- r$generated
wrong$record$producer$revision <- "stale"
wrong$sha256 <- hash(wrong$record)
refuse(f("sl_rc2_method_session_local")(ctx,r$task,m$owner,m,wrong,list()),"RC2_OBSERVATION_CUSTODY")
access_key <- f("sl_i3_path")(f("sl_key_token")(m$owner),"input","y")
denied <- ctx
denied$verified$access[[access_key]]$status <- "unauthorized"
refuse(f("sl_rc2_method_session_local")(denied,r$task,m$owner,m,r$generated,list()),"M1_ACCESS")
done()
if(length(args)>2L&&args[[3L]]=="no-fit")quit(save="no")
run_fits <- function(kind){
    stage <<- if(kind=="direct")"Q2"else"Q3"
    meter$host <- meter$fit_boundary <- meter$independent <- 0L
    meter_fit(8L,8L,8L)
    on.exit({
        budget_report()
        suppressMessages(untrace("sl_regression_host_local",where=ns))
        suppressMessages(untrace("sl_rc2_fit_from_state_local",where=ns))
    })
    results <- list()
    for(i in inputs){
        task <- i$task
        obs <- i[[kind]]
        x <- values(obs$record$observed$x)
        y <- values(obs$record$observed$y)
        for(key in h$methods){
            m <- ctx$verified$scenarios[[task$unit$scenario]]$methods[[f("sl_key_token")(key)]]
            session <- f("sl_rc2_method_session_local")(ctx,task,key,m,obs,list())
            actual <- f("sl_m1_realize_method_local")(ctx,task,key,NULL,obs$sha256,TRUE,session)
            a <- f("sl_m1_admit_method_local")(ctx,task,key,actual$outputs,obs$sha256,TRUE,actual$adapter_fits)
            full <- length(a$point$coefficient_layout$estimated)==2L
            fit <- actual$adapter_fits[[1L]]
            check(identical(a$point$status,"Admitted")&&identical(a$se$status,"Admitted"),fit$record$fit$reason)
            check(identical(a$se$fit_sha256,fit$sha256)&&identical(a$se$estimate_sha256,actual$outputs$point$sha256))
            check(identical(a$point$coefficient_layout$structurally_fixed,if(full)list()else list("slope")))
            expected <- reference_fit(x,y,i$family,full)
            point <- values(actual$outputs$point$record$result)
            se <- values(actual$outputs$se$record$result)
            near(point,expected$point)
            near(se,expected$se)
            if(!full)check(identical(point[[2L]],0))
            results[[length(results)+1L]] <- list(method=key,point=point,se=se,expected=expected,
                fit=fit,observation_sha256=obs$sha256)
        }
    }
    check(meter$host==8L&&meter$fit_boundary==8L&&meter$independent==8L)
    saveRDS(results,file.path(out,paste0(stage,"-supplied-results.rds")))
    done()
}
run_fits("direct")
run_fits("generated")
cat("A3-R1 supplied-operand gate PASS\n")
