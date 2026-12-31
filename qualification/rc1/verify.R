args <- commandArgs(TRUE)
stopifnot(length(args)%in%c(2L,3L))
root <- normalizePath(args[[1L]])
library(SimLang,lib.loc=normalizePath(args[[2L]]))
static_only <- length(args)==3L && identical(args[[3L]],"static")
stopifnot(length(args)==2L || static_only)
ns <- asNamespace("SimLang")
fn <- function(n)get(n,ns)
sha <- function(x)digest::digest(x,algo="sha256",serialize=FALSE)
hash <- fn("sl_w1e4_hash")
key_token <- fn("sl_key_token")
nsid <- "RC1NativeQualification"
rev <- "r1"
cap <- "common_scientific"
fixtures <- c(scalar=8L,variant=4L,structured=4L,shared=4L)
counts <- setNames(integer(9L),paste0("Q",1:9))
check <- function(g,ok){
    counts[[g]] <<- counts[[g]]+1L
    if(!isTRUE(ok))stop(sprintf("RC1 %s assertion %d failed: %s",g,counts[[g]],
        paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE)
}
near <- function(g,x,y)check(g,isTRUE(all.equal(as.double(x),as.double(y),tolerance=2e-13)))
refuse <- function(g,expr,code){
    e <- tryCatch(force(expr),error=function(e)e)
    check(g,inherits(e,"error")&&identical(e$code,code))
}
source_of <- function(n)sl_read(file.path(root,"qualification","rc1",paste0(n,".siml")))
mutate <- function(src,a,b){
    t <- enc2utf8(rawToChar(src))
    stopifnot(grepl(a,t,fixed=TRUE))
    charToRaw(sub(a,b,t,fixed=TRUE))
}
validated_refusal <- function(g,src,code){
    v <- sl_validate(src,nsid,rev,cap)
    check(g,identical(v$status,"ContractRefused")&&
        identical(v$diagnostics[[1L]]$code,code)&&!v$dispatch_authorized)
}
info <- sl_capabilities()
check("Q1",length(getNamespaceExports("SimLang"))==38L)
check("Q1",identical(info$validation[[cap]]$execution_scope,"bounded_explicit_serial_batches"))
check("Q1",all(c("m1","m2","finite_graph","finite_weighted","finite_reference",
    "finite_paired","finite_cost","finite_loss") %in% names(info$qualified_profiles)))
registry <- info$operation_realizations
catalog <- fn("sl_c2_catalog")()
scoped <- fn("sl_c2_rc2s_signatures")()
check("Q1",identical(setdiff(names(registry),names(scoped)),names(catalog)))
check("Q1",identical(names(fn("sl_rc1_registry_local")()),names(catalog)))
for(k in names(scoped)){
    r <- registry[[k]]
    check("Q1",identical(r$signature,scoped[[k]])&&r$common_probability_expression&&
        !r$common_method_expression&&!r$dispatch_authorized)
}
for(k in names(catalog)){
    e <- registry[[k]]
    check("Q1",identical(e$signature,catalog[[k]])&&identical(e$key$revision,e$signature$revision)&&
        e$mathematically_recognized&&!e$dispatch_authorized&&
        identical(e$scientific_admission,"requires_separate_typed_procedure_contract"))
}
reg <- function(form,n)registry[[fn("sl_i3_path")(form,n)]]
check("Q1",reg("call","mean")$common_method_expression)
check("Q1",isTRUE(reg("call","interval")$represented_preview)&&!reg("call","interval")$common_method_expression)
check("Q1",identical(reg("call","StudentT")$registered_sampling$student_t3,fn("sl_c2_sampler_profile")("student_t3")))
check("Q1",all(c("scalar_normal","standard_normal") %in% names(reg("call","Normal")$registered_sampling)))
legacy_registry <- fn("sl_rc1_registry_local")()
for(law in c("Binomial","Poisson","Uniform","Gamma","Exponential","IndependentPoisson")){
    entry <- legacy_registry[[fn("sl_i3_path")("call",law)]]
    check("Q1",entry$mathematically_recognized&&!length(entry$registered_sampling))
}
for(law in c("Gamma","IndependentPoisson"))
    check("Q1",!length(reg("call",law)$registered_sampling))

scalar <- source_of("scalar")
variant <- source_of("variant")
structured <- source_of("structured")
shared_src <- source_of("shared")
validated_refusal("Q8",mutate(scalar,"ℝ(count)","ℝ(2)"),"TEMPLATE_INPUT_SHAPE")
validated_refusal("Q8",mutate(structured,"target center : ℝ(2)","target center : ℝ(3)"),"TEMPLATE_TARGET_CARRIER")
validated_refusal("Q8",mutate(scalar,"targets.center)","targets.missing)"),"UNRESOLVED_NAME")
validated_refusal("Q8",mutate(scalar,"sum(data / count)","mystery(data)"),"TEMPLATE_BODY_REFERENCE")
validated_refusal("Q8",mutate(scalar,"sum(data / count)","sd(data)"),"RC1_REALIZATION")
validated_refusal("Q8",mutate(scalar,"Estimate(population)","StandardError(population)"),"TEMPLATE_PORT_PROFILE")
validated_refusal("Q8",mutate(shared_src,"Common.average","Common.missing"),"RC1_SHARED_PORT")
validated_refusal("Q7",mutate(shared_src,"mean(Y)","mu"),"RC1_SHARED_ACCESS")
private <- mutate(scalar,"input data : ℝ(count)","input data : ℝ(count)\n    input secret : ℝ")
private <- mutate(private,"count = context.n, data = observed.Y","count = context.n, data = observed.Y, secret = context.mu")
validated_refusal("Q7",private,"TEMPLATE_SOURCE_PRIVATE")
validated_refusal("Q7",mutate(private,"public(n)","public(n, mu)"),"M1_INFORMATION")
validated_refusal("Q7",mutate(shared_src,"public(n)","public(n, mu)"),"M1_INFORMATION")
checksums <- list()
reference_rows <- list()
before <- if(exists(".Random.seed",.GlobalEnv,inherits=FALSE)) .Random.seed else NULL
numeric_output <- function(row){
    if(row$result$status!="Available")return(NULL)
    vapply(row$result$outcome$payload$items,function(a)fn("sl_a4_unhex")(a$bits),numeric(1))
}
compare <- function(n,methods,x,count){
    ports <- lapply(methods,function(m)lapply(m$outputs,function(r)numeric_output(r$record)))
    expected <- switch(n,scalar=list(mean(x),(3*mean(x)+1)/4),
        variant=list(mean(x)+0.5),
        structured={
            m <- colMeans(matrix(x,nrow=count,ncol=2L,byrow=TRUE))
            list(c((2*m[1L]+m[2L])/3,(2*m[2L]-m[1L])/3))
        },shared=list(mean(x),(mean(x)+1)/2))
    for(j in seq_along(expected))near("Q3",ports[[j]][[1L]],expected[[j]])
    if(n=="variant"){
        check("Q3",is.null(ports[[1L]][[2L]]))
        check("Q3",identical(methods[[1L]]$admission$shifted$status,"Admitted")&&
            identical(methods[[1L]]$admission$undefined$status,"Withheld"))
    }
    expected
}
# Tracing observes actual sampler and declared-operation dispatch counts.
# It performs neither real work nor a replay.
if(!static_only){
    .rc1_counts <- new.env(parent=emptyenv())
    .rc1_counts$generated <- 0L
    .rc1_counts$shared <- 0L
    invisible(trace("sl_m1_observe_local",where=ns,print=FALSE,tracer=quote({
        c0 <- get(".rc1_counts",.GlobalEnv)
        c0$generated <- c0$generated+1L
    })))
    invisible(trace("sl_w1c4_core",where=ns,print=FALSE,tracer=quote({
        if(identical(id,"operation:average")){
            c0 <- get(".rc1_counts",.GlobalEnv)
            c0$shared <- c0$shared+1L
        }
    })))
}
evidence <- file.path(getwd(),"rc1-evidence")
dir.create(evidence,showWarnings=FALSE)
for(n in names(fixtures)){
    src <- source_of(n)
    ast <- sl_parse_source(src)$tree$declarations
    study <- Filter(function(d)identical(d$tag,"study_declaration"),ast)[[1L]]$name
    c0 <- sl_compile(src,nsid,rev,study,cap)
    v <- sl_validate(src,nsid,rev,cap,study=study)
    l <- fn("sl_rc1_lifecycle_local")(src,nsid,rev,study)
    ctx <- l$context
    p <- v$contract
    check("Q2",identical(v$status,"ProspectivePlanValidated")&&identical(p,ctx$plan))
    check("Q2",identical(names(c0$ir$B),c("A","D","G","T","M","E","R"))&&
        !c0$runnable&&!c0$dispatch_authorized&&!c0$scientific_admission&&
        !p$registered_state_realized&&!p$dispatch_authorized&&!p$scientific_admission)
    check("Q2",identical(sha(src),p$identity$source_sha256)&&
        identical(hash(c0$ir),p$identity$ir_sha256)&&
        identical(hash(p$identity),p$plan_id)&&identical(p$identity$declared_units,fixtures[[n]]))
    check("Q2",identical(p$identity$dependency_graph,c0$computational)&&
        identical(p$identity$information$policy,c0$policy)&&
        identical(p$identity$information$access,c0$access)&&
        all(lengths(lapply(p$identity$typed_dependencies,`[[`,"methods"))>0L))
    check("Q2",all(vapply(p$identity$information$policy$grants,function(g)
        !identical(g$mode,"oracle"),logical(1))))
    tampered <- c0
    tampered$dispatch_authorized <- TRUE
    if(n=="scalar"){
        refuse("Q2",fn("sl_m1_context_local")(src,nsid,rev,study,tampered,rc1=TRUE),"IR_REPLAY")
        refuse("Q7",sl_execute(src,NULL,NULL,nsid,rev,cap,"results/rc1-scalar","rc1-scalar",
            tempfile(),action="start",metadata=list(oracle=TRUE)),"RC1_PUBLIC_REQUEST")
    }
    for(m in p$identity$typed_dependencies[[1L]]$methods)
        check("Q3",identical(m$procedure$basis,"typed_source_authored_estimator")&&
            identical(m$procedure$calibration,"not_established"))
    s <- ctx$verified$scenarios[[1L]]
    target <- s$instances[[1L]]
    if(n=="variant"){
        check("Q4",identical(fn("sl_d_target_get")(c0$ir$rho,target$key)$definition$operator,"+"))
        near("Q4",fn("sl_c4_values")(fn("sl_rc1_reference_outcome_local")(c0,ctx$profile,target)),2.5)
        equal_source <- mutate(src,"shifted_location : ℝ = mu + 0.5",
            "shifted_location : ℝ = mu + 0.5\n        equal_wrong : ℝ = mu + 0.5")
        equal_ir <- sl_compile(equal_source,nsid,rev,study,cap)
        inst <- equal_ir$scenarios[[1L]]$instances
        check("Q8",length(inst)==2L&&!identical(inst[[1L]]$key,inst[[2L]]$key))
        wrong <- fn("sl_d_role")(equal_ir$ir$rho,"Truth",inst[[2L]],fn("sl_c_type")("Real"))
        estimate <- equal_ir$scenarios[[1L]]$evaluations[[1L]]$estimate
        refuse("Q8",fn("sl_d_relation")(equal_ir$ir$rho,"error",estimate,wrong),"TARGET_ALIGNMENT")
    }
    if(n=="structured"){
        check("Q4",identical(fn("sl_d_array_shape")(fn("sl_d_target_get")(c0$ir$rho,target$key)$carrier),list(2L)))
        near("Q4",fn("sl_c4_values")(fn("sl_rc1_reference_outcome_local")(c0,ctx$profile,target)),c(0,0))
    }
    store <- paste0("results/rc1-",n)
    label <- paste0("rc1-",n)
    path <- file.path(evidence,paste0("ledger-",n))
    start <- sl_execute(src,NULL,NULL,nsid,rev,cap,store,label,path,action="start")
    check("Q9",identical(start$recorded,0L))
    initial <- sl_report(src,NULL,NULL,nsid,rev,cap,store,label,path)
    check("Q9",all(vapply(initial$rows,function(r)
        all(vapply(r$cells,function(c)identical(c$status,"Withheld"),logical(1))),logical(1))))
    if(n=="scalar"){
        shifted <- c(src,charToRaw("\n# different source revision\n"))
        refuse("Q9",sl_report(shifted,NULL,NULL,nsid,rev,cap,store,label,path),"LEDGER_HEADER")
        refuse("Q9",sl_report(src,NULL,NULL,nsid,rev,cap,store,"wrong-label",path),"RC1_REQUEST_CUSTODY")
    }
    if(static_only){
        task <- fn("sl_m1_task_local")(p,0L)
        x <- as.double(seq_len(task$count*if(ctx$m2)2L else 1L))
        receipt <- "deterministic_observation"
        shared <- fn("sl_rc1_shared_realize_local")(ctx,task,x,receipt)
        fn("sl_rc1_shared_check_local")(ctx,task,shared,receipt)
        r <- lapply(p$identity$methods,function(key){
            row <- fn("sl_m1_realize_method_local")(ctx,task,key,x,receipt,TRUE,shared=shared)
            row$admission <- fn("sl_m1_admit_method_local")(ctx,task,key,row$outputs,receipt,TRUE)
            row
        })
        compare(n,r,x,task$count)
        next
    }
    executed <- sl_execute(src,NULL,NULL,nsid,rev,cap,store,label,path,action="run",
        slots=seq.int(0L,fixtures[[n]]-1L))
    check("Q9",identical(executed$recorded,fixtures[[n]]))
    state <- fn("sl_c5_event_scan_local")(path,p,l$header,l$validator)
    report <- sl_report(src,NULL,NULL,nsid,rev,cap,store,label,path)
    check("Q9",identical(report$identity$schema,"SimLang-RC1-report-v1")&&
        identical(report$snapshot_id,hash(report$identity))&&
        identical(report$identity$prefix_tip,state$tip))
    checksums[[n]] <- data.frame(fixture=n,study=study,units=fixtures[[n]],source_sha256=sha(src),
        plan_id=p$plan_id,snapshot_id=report$snapshot_id)
    expected <- vector("list",fixtures[[n]])
    for(i in seq_along(state$terminal)){
        unit <- state$terminal[[i]]$record
        check("Q5",all(vapply(unit$methods,function(m)
            identical(m$observation_sha256,unit$observation$receipt_sha256),logical(1))))
        x <- vapply(unit$observation$sample$payload$items,function(a)fn("sl_a4_unhex")(a$bits),numeric(1))
        task <- fn("sl_m1_task_local")(p,as.integer(i-1L))
        expected[[i]] <- compare(n,unit$methods,x,task$count)
        if(n=="shared"){
            check("Q6",length(unit$shared)==1L)
            producer <- unit$shared[[1L]]
            link <- lapply(unit$methods,function(m)m$shared_inputs[[1L]])
            check("Q6",identical(link[[1L]],link[[2L]])&&
                identical(link[[1L]]$producer_sha256,producer$sha256)&&
                identical(link[[1L]]$port,producer$record$ports[[1L]]$port))
            if(i==1L){
                forged <- producer
                forged$record$ports[[1L]]$port$producer$id <- "same-numeric-wrong-producer"
                forged$sha256 <- hash(forged$record)
                bad <- unit$shared;bad[[1L]] <- forged
                refuse("Q8",fn("sl_rc1_shared_check_local")(ctx,task,bad,unit$observation$receipt_sha256),
                    "COMP_ALIAS_CUSTODY")
            }
        }
        reference_rows[[length(reference_rows)+1L]] <- data.frame(fixture=n,slot=i-1L,
            scenario=unit$unit$scenario,observation_sha256=unit$observation$receipt_sha256,
            observations=paste(sprintf("%.17g",x),collapse=","),
            independent_results=paste(vapply(expected[[i]],function(y)
                paste(sprintf("%.17g",y),collapse=","),character(1)),collapse=" | "))
    }
    for(j in seq_along(report$rows)){
        row<-report$rows[[j]]
        cohort <- which(vapply(state$terminal,function(r)identical(r$record$unit$scenario,row$scenario),logical(1)))
        for(k in seq_along(row$cells)){
            cell<-row$cells[[k]]
            if(n=="variant"&&k==2L){
                check("Q9",identical(cell$status,"Withheld")&&cell$evaluable==0L)
                next
            }
            truth<-switch(n,scalar=2,variant=2.5,structured=c(0,0),shared=2)
            oracle<-Reduce(`+`,lapply(expected[cohort],function(u)u[[k]]-truth))/length(cohort)
            near("Q9",cell$value,oracle)
            check("Q9",identical(cell$status,"Available")&&cell$denominator==length(cohort))
        }
    }
    saveRDS(list(plan=p,report=report),file.path(evidence,paste0(n,"-results.rds")))
}
if(!static_only){
    check("Q5",.rc1_counts$generated==20L)
    check("Q6",.rc1_counts$shared==4L)
    untrace("sl_m1_observe_local",where=ns)
    untrace("sl_w1c4_core",where=ns)
    write.table(do.call(rbind,checksums),file.path(evidence,"fixtures.tsv"),sep="\t",quote=FALSE,row.names=FALSE)
    write.table(do.call(rbind,reference_rows),file.path(evidence,"independent-references.tsv"),
        sep="\t",quote=FALSE,row.names=FALSE)
    write.table(data.frame(new_logical_units=20L,generator_invocations=20L,
        explicit_replays=0L,retries=0L,shared_port_invocations=4L),
        file.path(evidence,"computation.tsv"),sep="\t",quote=FALSE,row.names=FALSE)
}
check("Q7",identical(before,if(exists(".Random.seed",.GlobalEnv,inherits=FALSE)) .Random.seed else NULL))
for(k in names(counts))cat(sprintf("RC1 %s %s PASS; %d focused assertions\n",k,
    if(static_only)"DETERMINISTIC"else"NATIVE",counts[[k]]))
