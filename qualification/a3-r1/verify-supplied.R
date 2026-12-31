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
se <- f("sl_regression_se_local")
one <- matrix(c(0.5,0.25),nrow=1L,dimnames=list("(Intercept)",c("Estimate","Std. Error")))
check(identical(se(one,"(Intercept)"),c("(Intercept)"=0.25)))
two <- rbind(one,x=c(0.1,0.125))
check(identical(se(two,c("(Intercept)","x")),c("(Intercept)"=0.25,x=0.125)))
check(is.null(se(one,"x"))&&is.null(se(two,c("x","(Intercept)"))))
information <- f("sl_regression_poisson_se_local")
X <- cbind(1,x)
lambda <- ifelse(x==-1,1.75,2.25)
near(information(X,lambda,c("(Intercept)","x")),rep(sqrt((1/17.5+1/22.5)/4),2L),2e-15)
near(information(X[,1L,drop=FALSE],lambda,"(Intercept)"),1/sqrt(sum(lambda)),2e-15)
check(is.null(information(X,c(0,lambda[-1L]),c("(Intercept)","x"))))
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
    # Exercise the actual bias-cell route with an empty prefix. No fake
    # scientific receipts are produced to claim positive MCSE.
    route <- ctx
    route$report_models <- setNames(models,vapply(scenario$methods,function(m)
        f("sl_rc3_port_token_local")(m$ports$point$role$qualifiers$port),character(1)))
    bias <- Filter(function(e)identical(e$contract$template$operation,"structured_error_first_moment"),
        scenario$evaluations)
    check(length(bias)==2L)
    empty <- list(status=rep("Pending",h$declared_units),terminal=vector("list",h$declared_units))
    for(e in bias){
        cell <- f("sl_m2_evaluation_cell_local")(route,empty,b$scenario,
            seq.int(b$first_slot,b$last_slot)+1L,e$contract$key)
        check(identical(cell$status,"Withheld")&&identical(cell$metric_layout$metric,
            if(family=="Normal")"vector_bias"else NULL))
    }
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
# Inject a pure result into the real output ABI before any fit. Port and
# invocation keys have different canonical field order in the common IR.
sid <- names(model_witnesses)[[1L]]
task <- f("sl_rc2_task_local")(ctx$plan,h$blocks[[sid]]$first_slot)
for(key in h$methods){
    m <- ctx$verified$scenarios[[sid]]$methods[[f("sl_key_token")(key)]]
    spec <- m$locals$fit$adapter
    layout <- spec$estimated
    z <- list(status="Available",regression=TRUE,estimated=layout,
        coefficient_bits=list(intercept=f("sl_a4_hex")(0.5),slope=f("sl_a4_hex")(if(length(layout)==1L)0 else 0.5)),
        se_bits=as.list(setNames(rep(f("sl_a4_hex")(0.125),length(layout)),unlist(layout))))
    r <- list(entry_sha256=spec$entry_sha256,unit=task$unit,invocation=key,
        observation_sha256=hash("injected-pure-result"),plan_id=task$plan_id,fit=z)
    fit <- list(record=r,sha256=hash(r))
    outputs <- setNames(lapply(names(m$ports),function(n){
        p <- m$ports[[n]]
        v <- f("sl_regression_projection_local")(fit,paste0("output:",n),p$projection)
        check(identical(v$status,"Available"),v$outcome$code)
        row <- list(unit=task$unit,port=p$role$qualifiers$port,role=p$role,definition=m$definition,
            procedure=m$procedure,plan_id=task$plan_id,observation_sha256=r$observation_sha256,
            status=v$status,result=v)
        list(record=row,sha256=hash(row))
    }),names(m$ports))
    gate <- f("sl_m1_admit_method_local")(ctx,task,key,outputs,r$observation_sha256,TRUE,list(fit=fit))
    check(all(vapply(gate,function(g)g$status=="Admitted",logical(1))))
    wrong <- fit
    wrong$record$invocation$revision <- "stale"
    wrong$sha256 <- hash(wrong$record)
    refuse(f("sl_m1_admit_method_local")(ctx,task,key,outputs,r$observation_sha256,TRUE,list(fit=wrong)),
        "REGRESSION_FIT_CUSTODY")
}
write_tsv(do.call(rbind,case_rows),"Q4-prospective-roster.tsv")
saveRDS(list(plan=ctx$plan,witnesses=model_witnesses),file.path(out,"Q4-prospective-proof.rds"))
done()

mode <- if(length(args)>2L)args[[3L]]else "all"
stopifnot(mode %in% c("all","no-fit","static-only","Q2","Q2-remaining","Q2-poisson-tail","Q2-intercept","Q3"))
q2 <- startsWith(mode,"Q2")
if(mode=="static-only")quit(save="no")

stage <- "supplied input prefit"
meter$operands <- 0L
cat("Registered stage budgets: Q2 up to 8 native and 8 independent fits;",
    "Q3 up to 180 supplied operands, 8 native and 8 independent fits;",
    "zero integrated units and zero primitive transitions. Mode",mode,"\n")
# Stage the four deterministic operand sets before invoking the host fitter.
b <- Filter(function(b)values(list(outcome=b$premises$beta1$outcome))==0.5,h$blocks)
delivery <- function(law,stream,name){
    d <- law$outcome$payload$rc2
    k <- d$steps
    check(meter$operands+k<=180L)
    meter$operands <- meter$operands+k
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
    direct <- observe(task,supplied(task,n,"x",x),supplied(task,n,"y",y))
    generated <- NULL
    if(!q2){
        z <- f("sl_rc2_generator_walk_local")(ctx,task,delivery)
        check(!z$halt&&identical(names(z$store)[(length(z$store)-2L):length(z$store)],c("x","eta","y")))
        generated <- observe(task,z$store$x,z$store$y)
    }
    list(task=task,n=n,family=family,direct=direct,generated=generated)
})
check(length(inputs)==4L&&meter$operands==if(q2)0L else 180L)
saveRDS(inputs,file.path(out,paste0(mode,"-supplied-typed-operands.rds")))
write_tsv(data.frame(mode=mode,datasets=length(inputs),supplied_primitive_operands=meter$operands,
    scientific_units=0L,primitive_transitions=0L),"supplied-prefit-accounting.tsv")
m <- ctx$verified$scenarios[[inputs[[1L]]$task$unit$scenario]]$methods[[1L]]
r <- inputs[[1L]]
valid_source <- if(q2)r$direct else r$generated
wrong <- valid_source
wrong$record$producer$revision <- "stale"
wrong$sha256 <- hash(wrong$record)
refuse(f("sl_rc2_method_session_local")(ctx,r$task,m$owner,m,wrong,list()),"RC2_OBSERVATION_CUSTODY")
access_key <- f("sl_i3_path")(f("sl_key_token")(m$owner),"input","y")
denied <- ctx
denied$verified$access[[access_key]]$status <- "unauthorized"
refuse(f("sl_rc2_method_session_local")(denied,r$task,m$owner,m,valid_source,list()),"M1_ACCESS")
done()
if(mode=="no-fit")quit(save="no")
run_fits <- function(kind,selected=seq_len(8L),retained_reference=NULL){
    stage <<- if(kind=="direct")"Q2"else"Q3"
    meter$host <- meter$fit_boundary <- meter$independent <- meter$method <- 0L
    meter$rows <- sum(vapply(inputs,function(i)as.double(i$n),numeric(1)))
    budget <- length(selected)
    cat("Registered invocation indices",paste(selected,collapse=","),"for",stage,"\n")
    independent_budget <- if(is.null(retained_reference))budget else 0L
    meter_fit(budget,budget,independent_budget)
    on.exit({
        budget_report()
        suppressMessages(untrace("sl_regression_host_local",where=ns))
        suppressMessages(untrace("sl_rc2_fit_from_state_local",where=ns))
    })
    results <- list()
    index <- 0L
    if(kind=="direct"){
        first <- inputs[[1L]]
        check(identical(first$family,"Normal")&&first$n==20&&
            identical(vapply(h$methods,function(k)endsWith(k$id,"4:Full"),logical(1)),c(TRUE,FALSE)))
    }
    for(i in inputs){
        task <- i$task
        obs <- i[[kind]]
        x <- values(obs$record$observed$x)
        y <- values(obs$record$observed$y)
        for(key in h$methods){
            index <- index+1L
            if(!index%in%selected)next
            m <- ctx$verified$scenarios[[task$unit$scenario]]$methods[[f("sl_key_token")(key)]]
            session <- f("sl_rc2_method_session_local")(ctx,task,key,m,obs,list())
            check(meter$method<budget)
            meter$method <- meter$method+1L
            actual <- f("sl_m1_realize_method_local")(ctx,task,key,NULL,obs$sha256,TRUE,session)
            saveRDS(list(kind=kind,task=task,observation=obs,method=actual),
                file.path(out,paste0(stage,"-attempt-",index,".rds")))
            a <- f("sl_m1_admit_method_local")(ctx,task,key,actual$outputs,obs$sha256,TRUE,actual$adapter_fits)
            full <- length(a$point$coefficient_layout$estimated)==2L
            fit <- actual$adapter_fits[[1L]]
            check(identical(a$point$status,"Admitted")&&identical(a$se$status,"Admitted"),fit$record$fit$reason,fit$record$fit$se_reason)
            check(identical(a$se$fit_sha256,fit$sha256)&&identical(a$se$estimate_sha256,actual$outputs$point$sha256))
            check(identical(a$point$coefficient_layout$structurally_fixed,if(full)list()else list("slope")))
            expected <- if(is.null(retained_reference))reference_fit(x,y,i$family,full)else{
                r <- retained_reference$gaussian
                check(identical(index,2L)&&!full&&i$family=="Normal"&&length(y)==20L)
                check(identical(r$source_fit$record$operands_sha256,hash(list(x,y)))&&
                    identical(r$source_fit$sha256,hash(r$source_fit$record)))
                r$expected
            }
            point <- values(actual$outputs$point$record$result)
            se <- values(actual$outputs$se$record$result)
            near(point,expected$point)
            near(se,expected$se)
            if(!full)check(identical(point[[2L]],0))
            results[[length(results)+1L]] <- list(case_index=index,method=key,point=point,se=se,
                expected=expected,fit=fit,observation_sha256=obs$sha256)
            saveRDS(results,file.path(out,paste0(stage,"-supplied-results.rds")))
        }
    }
    check(meter$host==budget&&meter$fit_boundary==budget&&meter$independent==independent_budget)
    saveRDS(results,file.path(out,paste0(stage,"-supplied-results.rds")))
    done()
}
if(mode %in% c("all","Q2"))run_fits("direct")
if(mode=="Q2-remaining")run_fits("direct",3:8)
if(mode=="Q2-poisson-tail")run_fits("direct",6:8)
if(mode=="Q2-intercept"){
    ref_path <- Sys.getenv("SIMLANG_A3_R1_RETAINED_Q2")
    check(file.exists(ref_path))
    retained <- readRDS(ref_path)
    check(identical(retained$native_fit_count,0L)&&identical(retained$independent_fit_count,1L))
    run_fits("direct",2L,retained_reference=retained)
}
if(mode %in% c("all","Q3"))run_fits("generated")
cat(sprintf("A3-R1 supplied-operand gate %s PASS\n",mode))
