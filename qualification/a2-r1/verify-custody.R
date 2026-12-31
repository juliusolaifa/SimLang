source(file.path(commandArgs(TRUE)[[1L]],"qualification/a2-r1/helpers.R"))
s <- sl_read(file.path(fixtures,"StructuredDeterministicCustody.siml"))
p <- policy(2,8,16,40,0,6,24,8)
cap <- "common_probability"
namespace <- "a2r1-custody"
revision <- "r1"
store <- "results/a2-r1-custody"
label <- "a2-r1-custody"
public <- list(s,NULL,NULL,namespace,revision,cap,store,label)
ledger <- file.path(out,"custody-ledger")
seal_dir <- file.path(out,"custody-seal")
dir.create(seal_dir,showWarnings=FALSE)
run <- function(action,...)do.call(sl_execute,c(public,list(path=ledger,resources=p,action=action,...)))
report <- function(path=ledger)do.call(sl_report,c(public,list(path=path,resources=p)))
seal <- function(action,...)do.call(sl_snapshot,c(public,list(seal_store=seal_dir,resources=p,action=action,...)))
measure <- function(label,expr){
    time <- system.time(x<-force(expr))
    save_table(data.frame(stage=label,elapsed_seconds=unname(time[["elapsed"]]),object_bytes=as.double(object.size(x))),
        paste0("timing-",label,".tsv"))
    x
}
tree_bytes <- function(path){
    files <- list.files(path,recursive=TRUE,all.files=TRUE,full.names=TRUE)
    if(file.exists(path)&&!dir.exists(path))files<-path
    sum(file.size(files))
}
meter <- new.env(parent=emptyenv())
meter$samples <- 0L
meter$observations <- 0L
meter$elements <- 0L
meter$shared <- 0L
meter$methods <- 0L
for(n in c("sl_5b_step","sl_rc2_fit_from_state_local"))
    suppressMessages(trace(n,where=ns,print=FALSE,tracer=quote(stop("unapproved primitive or fit"))))
suppressMessages(trace("sl_rc2_sample_local",where=ns,print=FALSE,tracer=quote({
    stopifnot(identical(D$type$law,"PointMass"),D$payload$rc2$steps==0L,
        identical(D$payload$rc2$profile$algorithm,"vector-point-mass-exact-v1"),
        meter$samples<8L,count==2L)
    width <- f("sl_c4_shape")(t)[[2L]]
    stopifnot(width%in%2:3,meter$elements+count*width<=40L)
    meter$samples <- meter$samples+1L
    meter$observations <- meter$observations+count
    meter$elements <- meter$elements+count*width
})))
for(entry in c("sl_rc1_shared_realize_local","sl_m1_realize_method_local")){
    field <- if(entry=="sl_rc1_shared_realize_local")"shared"else"methods"
    code <- substitute({
        stopifnot(meter[[field]]<cap)
        meter[[field]] <- meter[[field]]+1L
    },list(field=field,cap=if(field=="shared")8L else 24L))
    suppressMessages(trace(entry,where=ns,print=FALSE,tracer=code))
}
account <- function(stage,seal=0){
    z <- data.frame(stage=stage,units=meter$samples,observations=meter$observations,
        elements=meter$elements,shared=meter$shared,methods=meter$methods,
        primitives=0L,fits=0L,replays=0L,ledger_bytes=tree_bytes(ledger),seal_bytes=seal)
    print(z)
    save_table(z,paste0("work-",stage,".tsv"))
}
base <- f("sl_rc2_lifecycle_local")(s,namespace,revision,resources=p)
h <- base$context$plan$identity
check(h$declared_units==8L&&h$declared_streams==8L&&h$resources$declared_work$primitives==0)
init <- measure("start",run("start"))
check(init$declared==8L&&init$recorded==0L)
empty <- report()
check(all(vapply(empty$rows,function(r)r$cells$MeanBias$status=="Withheld",logical(1))))
if(length(args)>2L&&args[[3L]]=="empty-only"){
    for(sid in h$scenario_order){
        scenario <- base$context$verified$scenarios[[sid]]
        for(method in scenario$methods){
            input <- method$inputs$statistic
            source <- input$actual$source
            shared <- scenario$operations[[f("sl_key_token")(source$owner)]]$ports[[source$name]]
            check(identical(input$expected,shared$type)&&identical(input$actual$type,shared$type))
            check(identical(input$formal$name,"statistic")&&
                identical(f("sl_b_dim_names")(input$formal$type),"dimension"))
        }
    }
    account("empty-only")
    done("Q6 empty prefix")
    quit(save="no")
}
first <- measure("dispatch-4",run("run",slots=c(7L,2L,0L,6L)))
account("first")
check(first$recorded==4L&&first$attempts==4L,unlist(first$counts))
partial <- report()
check(all(vapply(partial$rows,function(r)r$cells$MeanBias$status=="Withheld",logical(1))))
finished <- measure("dispatch-final-4",run("run",slots=c(1L,3L,5L,4L)))
account("finished")
check(finished$recorded==8L&&finished$attempts==8L&&finished$state$sequence==16L)
check(identical(unlist(as.list(meter)[c("samples","observations","elements","shared","methods")],use.names=FALSE),
    c(8L,16L,40L,8L,24L)))
view <- measure("live-report",report())
check(length(view$rows)==2L)
for(j in seq_along(view$rows)){
    r <- view$rows[[j]]
    b <- h$blocks[[r$scenario]]
    q <- f("sl_c4_shape")(b$streams$X$type)[[2L]]
    axes <- as.character(seq_len(q))
    by_method <- list(Mean=rep(1,q),Uniform=rep(.8,q),Coordinate=c(.8,rep(1,q-1L)))
    check(r$declared==4L&&r$attempts==4L)
    for(n in names(by_method)){
        c <- r$cells
        err <- by_method[[n]]-1
        bias <- c[[paste0(n,"Bias")]]
        mse <- c[[paste0(n,"MSE")]]
        rmse <- c[[paste0(n,"RMSE")]]
        check(identical(bias$coordinates,axes)&&all(c(bias$denominator,mse$denominator,rmse$denominator)==4L))
        near(bias$value,err)
        near(mse$value,tcrossprod(err))
        near(rmse$quadratic_risk,sum(err^2))
        near(rmse$value,sqrt(sum(err^2)))
    }
    comparisons <- list(UniformMinusMean=c("Uniform","Mean"),CoordinateMinusMean=c("Coordinate","Mean"),
        CoordinateMinusUniform=c("Coordinate","Uniform"))
    for(n in names(comparisons))near(r$cells[[n]]$value,
        by_method[[comparisons[[n]][[1L]]]]-by_method[[comparisons[[n]][[2L]]]])
    uncertainty <- r$cells[endsWith(names(r$cells),"MCSE")]
    check(length(uncertainty)==12L&&all(vapply(uncertainty,function(x)
        x$status!="ModelBasedMCSEAvailable"&&is.null(x$value),logical(1))))
}
for(i in 0:7){
    task <- f("sl_rc2_task_local")(base$context$plan,i)
    receipt <- finished$state$terminal[[i+1L]]
    check(isTRUE(f("sl_rc2_receipt_check_local")(base$context,i,receipt)))
    r <- receipt$record
    stream <- r$observation$record$records$X$sample
    obs <- r$observation$record$observed$X
    width <- f("sl_c4_shape")(obs$outcome$type)[[2L]]
    check(identical(r$unit,task$unit)&&stream$count==2L&&stream$primitive_steps==0L)
    near(value(obs),rep(1,2*width),tol=0)
    check(length(r$shared)==1L&&length(r$methods)==3L)
    for(m in r$methods){
        link <- m$shared_inputs$statistic
        check(identical(link$producer_sha256,r$shared[[1L]]$sha256)&&
            identical(link$result_sha256,r$shared[[1L]]$record$ports$average$result_sha256))
    }
}
bad <- finished$state$terminal[[1L]]
k <- names(bad$record$methods)[[1L]]
bad$record$methods[[k]]$shared_inputs$statistic$port$output <- "wrong_but_equal"
bad$sha256 <- f("sl_w1e4_hash")(bad$record)
refuse(f("sl_rc2_receipt_check_local")(base$context,0L,bad),"RC1_SHARED_CUSTODY")
bad <- finished$state$terminal[[1L]]
bad$record$observation$record$observed$X$outcome$payload$shape[[2L]] <- 4L
bad$record$observation$sha256 <- f("sl_w1e4_hash")(bad$record$observation$record)
bad$sha256 <- f("sl_w1e4_hash")(bad$record)
refuse(f("sl_rc2_receipt_check_local")(base$context,0L,bad),"RC2_OBSERVATION_CUSTODY")
anchor <- measure("seal",seal("seal",path=ledger))
check(identical(measure("restore-seal",seal("restore",anchor=anchor)),view))
continued <- file.path(out,"custody-continued")
check(identical(measure("continue",seal("continue",anchor=anchor,path=continued)),view))
check(identical(report(continued),view))
bad <- anchor
bad$sha256 <- strrep("0",64L)
refuse(seal("restore",anchor=bad),"SEAL_DIGEST")
export <- file.path(out,"custody-report.rds")
ea <- do.call(sl_export_report,c(public,list(export_path=export,action="publish",path=ledger,resources=p)))
verification <- do.call(sl_export_report,c(public,list(export_path=export,action="verify",path=ledger,resources=p,anchor=ea)))
check(isTRUE(verification$verified)&&identical(verification$anchor,ea))
account("sealed",tree_bytes(seal_dir))
saveRDS(list(plan=base$context$plan,receipt=finished$state$terminal,report=view,seal=anchor,export=ea),
    file.path(out,"DETERMINISTIC_CUSTODY.rds"))
done("Q6 custody")
