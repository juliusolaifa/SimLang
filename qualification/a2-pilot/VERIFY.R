# Independent mathematical and receipt verification using base R only.
args <- commandArgs(TRUE)
stopifnot(length(args)==1L)
out <- normalizePath(args[[1L]],mustWork=TRUE)
read <- function(name) readRDS(file.path(out,name))
tab <- function(x,name) write.table(x,file.path(out,name),sep="\t",quote=FALSE,row.names=FALSE)
checks <- 0L
check <- function(ok) {
    checks <<- checks+1L
    if(!isTRUE(ok))stop(paste("A2 independent assertion",checks,deparse(substitute(ok))),call.=FALSE)
}
near <- function(a,b,tolerance=2e-12) {
    check(length(a)==length(b)&&all(is.finite(a))&&all(is.finite(b))&&
        all(abs(as.numeric(a)-as.numeric(b))<=tolerance*pmax(1,abs(b))))
}
bits <- function(h) {
    stopifnot(is.character(h),length(h)==1L,grepl("^[0-9a-f]{16}$",h))
    k <- seq.int(1L,15L,by=2L)
    readBin(as.raw(strtoi(substring(h,k,k+1L),16L)),"double",n=1L,size=8L,endian="big")
}
numbers <- function(outcome) {
    stopifnot(identical(outcome$status,"Available"))
    unname(vapply(outcome$payload$items,function(x) {
        stopifnot(identical(x$kind,"binary64"))
        bits(x$bits)
    },numeric(1)))
}
equal_word <- function(x,y)stopifnot(identical(as.double(x),as.double(y)))
m1 <- 4294967087
m2 <- 4294944443
mul_mod <- function(a,b,m) {
    total <- 0
    while(b>0) {
        if(b%%2==1) total <- (total+a)%%m
        a <- 2*a%%m
        b <- floor(b/2)
    }
    total
}
mat_vec <- function(A,x,m) vapply(seq_len(nrow(A)),function(i)
    sum(vapply(seq_along(x),function(j)mul_mod(A[i,j],x[j],m),numeric(1)))%%m,numeric(1))
square_mod <- function(A,m) sapply(seq_len(ncol(A)),function(k)mat_vec(A,A[,k],m))
jump_matrix <- function(A,m) {
    for(i in seq_len(127L))A <- square_mod(A,m)
    A
}
stream_initial <- function(seed,count) {
    w <- numeric(6L)
    advance <- function(x)(69069*x+1)%%4294967296
    for(i in seq_len(50L))seed <- advance(seed)
    for(i in seq_along(w)) {
        seed <- advance(seed)
        while(seed>=m2)seed <- advance(seed)
        w[[i]] <- seed
    }
    A <- matrix(c(0,1,0,0,0,1,m1-810728,1403580,0),3L,byrow=TRUE)
    B <- matrix(c(0,1,0,0,0,1,m2-1370589,0,527612),3L,byrow=TRUE)
    JA <- jump_matrix(A,m1)
    JB <- jump_matrix(B,m2)
    starts <- vector("list",count)
    for(i in seq_len(count)) {
        starts[[i]] <- w
        w <- c(mat_vec(JA,w[1:3],m1),mat_vec(JB,w[4:6],m2))
    }
    starts
}
verify_stream <- function(sample,record,config,start,n,q){
    K <- 2L*n*q
    check(identical(sample$algorithm,"factor-mvnormal-box-muller-v1")&&sample$count==n&&
        sample$primitive_steps==K&&length(sample$numerators)==K&&sample$start$used==0L&&sample$cursor$used==K)
    for(cursor in list(sample$start,sample$cursor))
        check(identical(cursor$config,config)&&identical(cursor$record,record))
    equal_word(sample$start$state,start)
    state <- start
    for(j in seq_len(K)){
        a <- (mul_mod(state[[2L]],1403580,m1)-mul_mod(state[[1L]],810728,m1))%%m1
        b <- (mul_mod(state[[6L]],527612,m2)-mul_mod(state[[4L]],1370589,m2))%%m2
        word <- if(a>b)a-b else a-b+m1
        equal_word(word,sample$numerators[[j]])
        state <- c(state[2:3],a,state[5:6],b)
    }
    equal_word(state,sample$cursor$state)
    u <- sample$numerators/(m1+1)
    odd <- seq.int(1L,K,by=2L)
    matrix(sqrt(-2*log(u[odd]))*cos(2*pi*u[odd+1L]),n,q,byrow=TRUE)
}
verify_covariance <- function(law,p,rho){
    check(identical(law$type$law,"MVNormal")&&identical(law$status,"Available"))
    d <- law$payload$rc2
    sigma <- matrix(rho,p,p)
    diag(sigma) <- 1
    recorded <- matrix(vapply(d$parameters$covariance,bits,numeric(1)),p,p,byrow=TRUE)
    check(identical(recorded,sigma)&&identical(vapply(d$parameters$mean,bits,numeric(1)),rep(1,p)))
    check(d$factor$rank==p&&d$factor$order==p&&d$steps==2L*p&&
        identical(d$profile$algorithm,"factor-mvnormal-box-muller-v1"))
    pivot <- unlist(d$factor$pivots,use.names=FALSE)
    check(identical(sort(pivot),seq_len(p)))
    factor <- matrix(vapply(d$factor$factor_bits,bits,numeric(1)),p,p,byrow=TRUE)
    independent <- matrix(0,p,p)
    independent[pivot,] <- t(chol(sigma[pivot,pivot,drop=FALSE]))
    near(tcrossprod(factor),sigma)
    near(factor,independent)
    check(identical(d$evidence$covariance$scope,
        if(rho==0)"exact_on_represented_inputs"else"approximate_no_general_error_bound"))
    cert <- d$factor$source_certificate
    if(rho==0){
        check(is.null(cert))
    }else{
        check(!is.null(cert)&&identical(d$factor$algorithm,"source-decimal-strict-pd-pivot-cholesky-r1"))
        check(identical(unlist(cert$shape,use.names=FALSE),c(p,p))&&cert$denominator==1000000&&
            identical(as.double(unlist(cert$source_grid,use.names=FALSE)),as.double(t(sigma))*cert$denominator)&&
            min(eigen(sigma,symmetric=TRUE,only.values=TRUE)$values)>
                cert$strict_pd_margin_numerator/cert$denominator)
    }
    list(factor=independent,sigma=sigma,descriptor=d)
}
same_key <- function(a,b) {
    fields <- c("id","kind","revision")
    check(is.list(a)&&is.list(b)&&length(a)==3L&&length(b)==3L&&
        setequal(names(a),fields)&&setequal(names(b),fields))
    identical(a[fields],b[fields])
}
unfactored <- function(x) {
    check(identical(x$representation,"factored_binary64_delta_covariance"))
    outer(x$scale,x$scale)*x$normalized
}
comparison <- function(cell,expected,cohort,source,outputs,target) {
    reference <- cell$reference
    rr <- reference$record
    check(identical(cell$target,target)&&identical(rr$target,target)&&identical(rr$use,cell$evaluation)&&
        identical(rr$source_sha256,source)&&identical(rr$form,"Exact")&&identical(rr$admission,"Admitted"))
    check(identical(unlist(rr$axes$order,use.names=FALSE),as.character(seq_len(length(numbers(rr$outcome)))))&&
        all(numbers(rr$outcome)==1)&&
        all(vapply(rr$outcome$payload$items,function(z)identical(z$relation,"exact"),logical(1))))
    obs <- cell$contributions
    check(length(obs)==4L&&identical(lapply(obs,`[[`,"unit"),cohort)&&
        identical(vapply(obs,`[[`,character(1),"output_sha256"),outputs))
    for(r in 1:4){
        check(identical(obs[[r]]$status,"Admitted")&&identical(obs[[r]]$reference_sha256,reference$sha256)&&
            identical(names(obs[[r]]$value),colnames(expected)))
        near(obs[[r]]$value,expected[r,])
    }
    check(identical(cell$coordinates,colnames(expected))&&cell$recorded==4L&&cell$evaluable==4L)
}
status <- function(cell,expected){
    check(identical(cell$status,expected)&&identical(cell$denominator,4L))
}
plan <- read("STATIC_RECEIPTS.rds")$A2_PROSPECTIVE$contract
attach <- read("preflight-identities.rds")
h <- plan$identity
models <- read("verified-affine-models.rds")
ref_rows <- read.delim(file.path(out,"PROSPECTIVE_AFFINE_WITNESSES.tsv"))
native_report <- read("final-report.rds")
publication <- read("public-report-export.rds")$report
pub_check <- read("public-report-verification.rds")
check(isTRUE(pub_check$verified)&&identical(publication$status,"CompleteRecorded")&&
    publication$recorded==32L&&publication$attempts==32L&&
    identical(publication$identity[names(native_report$identity)],native_report$identity)&&
    identical(publication$snapshot_id,native_report$snapshot_id)&&identical(publication$rows,native_report$rows))
check(identical(plan$plan_id,attach$plan_id)&&identical(plan$plan_id,native_report$identity$plan_id)&&
    identical(h$source_sha256,native_report$identity$source_sha256)&&length(attach$address_tokens)==32L&&
    !anyDuplicated(attach$address_tokens)&&identical(names(models),h$scenario_order))
ledger_dir <- file.path(out,"ledger")
header <- read("ledger/header.rds")
files <- list.files(ledger_dir,"^e-[0-9]{6}[.]rds$",full.names=TRUE)
events <- lapply(files,readRDS)
check(length(events)==64L&&identical(header$plan_id,plan$plan_id)&&
    identical(header$request,native_report$identity$request))
check(identical(vapply(events,function(e)e$record$slot,integer(1)),rep(0:31,each=2L))&&
    identical(vapply(events,function(e)e$record$kind,character(1)),rep(c("begin","finish"),32))&&
    identical(vapply(events,function(e)e$record$sequence,integer(1)),1:64))
for(i in seq_along(events)){
    r <- events[[i]]$record
    check(r$attempt==1L&&identical(r$plan_id,plan$plan_id))
    if(i>1L)check(identical(r$previous_sha256,events[[i-1L]]$sha256))
}
check(identical(events[[64]]$sha256,native_report$identity$prefix_tip))
units <- lapply(events[seq.int(2L,64L,2L)],function(e)e$record$detail)
check(identical(lapply(units,`[[`,"sha256"),native_report$identity$receipt_versions))
for(n in c(8L,16L,24L,32L)){
    pre <- sprintf("checkpoint-%03d",n)
    checkpoint <- read(file.path(pre,"a2-multivariate-estimator-comparison.rds"))
    originals <- c(file.path(ledger_dir,"header.rds"),files[seq_len(2L*n)])
    raw <- lapply(originals,function(f)readBin(f,"raw",n=file.info(f)$size))
    check(identical(unname(checkpoint$events),raw)&&
        identical(checkpoint$report$identity$prefix_tip,events[[2L*n]]$sha256))
}
starts <- stream_initial(h$config$seed,length(units))
target_rows <- estimate_rows <- observation_rows <- performance_rows <- joint_rows <- groups <- witness_rows <- list()
expected_methods <- c("SampleMean","Uniform","Coordinate")
native_labels <- c(SampleMean="Mean",Uniform="Uniform",Coordinate="Coordinate")
pair_index <- list(UniformMinusMean=c("Uniform","SampleMean"),CoordinateMinusMean=c("Coordinate","SampleMean"),
                   CoordinateMinusUniform=c("Coordinate","Uniform"))
theory <- read.delim(file.path(out,"POPULATION_RISK.tsv"))
count <- c(observations=0,elements=0,steps=0,shared=0,methods=0)
for (sid in h$scenario_order){
    block <- h$blocks[[sid]]
    n <- as.integer(numbers(block$premises$n$outcome))
    q <- as.integer(numbers(block$premises$p$outcome))
    rho <- numbers(block$premises$rho$outcome)
    truth <- rep(1,q)
    spec <- sprintf("n%02d-p%d-rho%.1f",n,q,rho)
    axes <- as.character(seq_len(q))
    coord <- which(upper.tri(matrix(0,q,q),diag=TRUE),arr.ind=TRUE)
    coord <- coord[order(coord[,1L],coord[,2L]),,drop=FALSE]
    ij <- paste(coord[,1L],coord[,2L],sep=",")
    projections <- list(SampleMean=diag(q),Uniform=.8*diag(q),Coordinate=diag(c(.8,rep(1,q-1L))))
    roster <- lapply(1:4,function(i)list(study=h$study,scenario=sid,replicate=i))
    model <- models[[sid]]
    out_values <- setNames(lapply(expected_methods,function(m)matrix(NA_real_,4L,q)),expected_methods)
    out_hash <- setNames(lapply(expected_methods,function(m)character(4)),expected_methods)
    row <- Filter(function(x)identical(x$scenario,sid),native_report$rows)[[1L]]
    check(row$declared==4L&&row$attempts==4L&&row$status_counts[["Recorded"]]==4L)
    for (replication in 1:4){
        slot <- block$first_slot+replication-1L
        receipt <- units[[slot+1L]]
        unit <- receipt$record
        check(identical(unit$unit,roster[[replication]])&&identical(unit$plan_id,plan$plan_id)&&
            identical(unit$status,"Recorded")&&unit$slot==slot)
        check(length(unit$shared)==1L&&length(unit$methods)==3L)
        obs <- unit$observation$record
        check(identical(obs$producer,h$generator)&&identical(obs$unit,unit$unit)&&identical(obs$plan_id,plan$plan_id))
        draw <- obs$records$X
        check(identical(obs$status,"Available")&&identical(obs$observed$X,draw$result)&&
            identical(draw$result$outcome$payload$order,"row-major")&&
            identical(unlist(draw$result$outcome$payload$shape,use.names=FALSE),c(n,q)))
        draw_state <- verify_stream(draw$sample,h$allocation$records[[slot+1L]],h$allocation$config,starts[[slot+1L]],n,q)
        distribution <- verify_covariance(draw$law$outcome,q,rho)
        expected_x <- sweep(draw_state%*%t(distribution$factor),2L,truth,"+")
        x <- matrix(numbers(draw$result$outcome),n,q,byrow=TRUE)
        near(x,expected_x)
        shared <- unit$shared[[1L]]
        port <- shared$record$ports$average
        check(identical(shared$record$unit,unit$unit)&&identical(shared$record$observation_sha256,unit$observation$sha256)&&
            identical(shared$record$plan_id,plan$plan_id))
        avg <- colMeans(x)
        near(numbers(port$result$outcome),avg)
        for (m in expected_methods){
            pm <- model[[m]]$proof
            method <- Filter(function(a)same_key(a$invocation,pm$port$producer),unit$methods)[[1L]]
            output <- method$outputs$point
            admission <- method$admission$point
            link <- method$shared_inputs$statistic
            basis <- pm$basis
            check(identical(admission$status,"Admitted")&&identical(admission$output_sha256,output$sha256)&&
                identical(output$record$observation_sha256,unit$observation$sha256)&&
                identical(output$record$unit,unit$unit)&&identical(output$record$port,pm$port)&&
                identical(output$record$role$identity,pm$target))
            check(identical(pm$profile,"affine_vector")&&identical(pm$axes,axes)&&
                identical(basis$producer,obs$producer)&&identical(basis$scenario,sid)&&basis$count==n&&basis$width==q&&
                identical(basis$component,"X")&&identical(basis$sampler,draw$sample$start$record$request$contract)&&
                identical(basis$parameters,distribution$descriptor$parameters)&&
                identical(basis$factor,distribution$descriptor$factor))
            check(identical(pm$shared$statistic$form,"operation")&&
                same_key(pm$shared$statistic$owner,shared$record$operation)&&
                identical(pm$shared$statistic$name,"average")&&identical(link$port,port$port)&&
                identical(link$producer_sha256,shared$sha256)&&identical(link$result_sha256,port$result_sha256))
            near(pm$slope/pm$denominator,projections[[m]],0)
            near(pm$offset,rep(0,q),0)
            y <- numbers(output$record$result$outcome)
            expected <- as.vector(projections[[m]]%*%avg)
            near(y,expected)
            out_values[[m]][replication,] <- y
            out_hash[[m]][replication] <- output$sha256
            estimate_rows[[length(estimate_rows)+1L]] <- data.frame(slot,spec,replication,method=m,
                coordinate=seq_len(q),computed=y,reference=expected,output_sha256=output$sha256)
        }
        groups[[length(groups)+1L]] <- data.frame(slot,scenario=sid,spec,replication,n,p=q,rho,
            source_covariance_certificate=!is.null(distribution$descriptor$factor$source_certificate),
            law_sha256=draw$sample$law_sha256,unit_sha256=receipt$sha256,observation_sha256=unit$observation$sha256,
            shared_sha256=shared$sha256,recorded_primitives=draw$sample$primitive_steps,
            max_observation_delta=max(abs(x-expected_x)),max_mean_delta=max(abs(numbers(port$result$outcome)-avg)))
        observation_rows[[length(observation_rows)+1L]] <- data.frame(slot,observation=rep(seq_len(n),each=q),
            coordinate=rep(seq_len(q),n),native=as.double(t(x)),reference=as.double(t(expected_x)))
        count <- count+c(n,n*q,2L*n*q,1L,3L)
    }

    errors <- lapply(out_values,function(x)sweep(x,2L,truth,"-"))
    for(m in expected_methods){
        cells <- row$cells
        label <- native_labels[[m]]
        witness <- model[[m]]
        selected <- ref_rows[ref_rows$scenario==sid&ref_rows$method==m,]
        check(nrow(selected)==1L&&identical(selected$basis_sha256,witness$basis_sha256)&&
            identical(selected$projection_sha256,witness$projection_sha256))
        witness_rows[[length(witness_rows)+1L]] <- data.frame(spec,method=m,
            basis_sha256=witness$basis_sha256,projection_sha256=witness$projection_sha256,verified_receipts=4L)
        e <- errors[[m]]
        hcols <- list(Bias=setNames(as.data.frame(e),axes),
            MSE=setNames(as.data.frame(vapply(seq_len(nrow(coord)),function(i)e[,coord[i,1L]]*e[,coord[i,2L]],numeric(4))),ij),
            RMSE=data.frame(quadratic_risk=rowSums(e*e)))
        names(hcols$Bias) <- axes
        stat <- list(Bias=colMeans(e),MSE=crossprod(e)/4,RMSE=sqrt(mean(rowSums(e*e))))
        scale <- c(Bias=1,MSE=1,RMSE=1/(2*stat$RMSE))
        all_cols <- list()
        for(kind in names(hcols)){
            measured <- cells[[paste0(label,kind)]]
            U <- cells[[paste0(label,kind,"MCSE")]]
            contribution <- as.matrix(hcols[[kind]])
            cname <- colnames(contribution)
            type <- c(Bias="vector_bias",MSE="vector_mse",RMSE="vector_rmse")[[kind]]
            colnames(contribution) <- cname
            status(measured,"Available")
            status(U,"ModelBasedMCSEAvailable")
            comparison(measured,contribution,roster,h$source_sha256,out_hash[[m]],witness$proof$target)
            near(measured$value,stat[[kind]])
            if(kind=="MSE"){
                check(identical(rownames(measured$value),axes)&&identical(colnames(measured$value),axes))
            }
            if(kind=="RMSE")near(measured$quadratic_risk,mean(rowSums(e*e)))
            V <- cov(contribution)/4*scale[[kind]]^2
            near(U$value,sqrt(diag(V)))
            near(unfactored(U$numerical$covariance),V)
            check(identical(names(U$value),cname)&&same_key(U$operand,measured$evaluation)&&
                !U$ideal_law_exactness&&!U$population_zero_variance_established)
            assumption <- U$procedure$assumptions
            check(identical(assumption$basis_sha256,witness$basis_sha256)&&
                identical(assumption$port,witness$proof$port)&&identical(assumption$axes,axes)&&
                identical(assumption$population_error_moment_order,if(kind=="Bias")2L else 4L)&&
                identical(U$procedure$uncertainty,"empirical_model_conditional_plugin"))
            colnames(contribution) <- paste(type,cname,sep=":")
            all_cols[[kind]] <- contribution*scale[[kind]]
            performance_rows[[length(performance_rows)+1L]] <- data.frame(spec,method=m,metric=kind,
                coordinate=cname,plugin_mcse=as.double(U$value),base_R_mcse=sqrt(diag(V)),denominator=4L)
        }
        joined <- do.call(cbind,all_cols)
        for(kind in names(hcols)){
            U <- cells[[paste0(label,kind,"MCSE")]]
            j <- U$joint
            check(!is.null(j)&&setequal(j$rows,colnames(joined))&&!anyDuplicated(j$rows)&&
                length(j$evaluations)==3L)
            cov_join <- cov(joined[,j$rows,drop=FALSE])/4
            near(unfactored(j),cov_join)
            joint_rows[[length(joint_rows)+1L]] <- data.frame(spec,method=m,requested=kind,
                coordinate_count=length(j$rows),max_abs_difference=max(abs(unfactored(j)-cov_join)))
        }
        row_theory <- theory[theory$scenario==spec&theory$method==m,]
        check(nrow(row_theory)==1L)
        target_rows[[length(target_rows)+1L]] <- data.frame(spec,method=m,empirical_risk=mean(rowSums(e*e)),
            population_risk=row_theory$risk,empirical_rmse=stat$RMSE,population_rmse=row_theory$multivariate_RMSE,
            plugin_rmse_mcse=cells[[paste0(label,"RMSEMCSE")]]$value,
            population_delta_rmse_mcse=row_theory$MCSE_RMSE_delta)
    }
    for(pair in names(pair_index)){
        r <- pair_index[[pair]]
        x <- errors[[r[[1L]]]]-errors[[r[[2L]]]]
        a <- row$cells[[pair]]
        u <- row$cells[[paste0(pair,"MCSE")]]
        status(a,"Available")
        status(u,"ModelBasedMCSEAvailable")
        check(same_key(u$operand,a$evaluation)&&identical(names(a$value),axes)&&identical(names(u$value),axes)&&
            length(u$procedure$assumptions)==2L&&!u$population_zero_variance_established)
        near(a$value,colMeans(x))
        V <- cov(x)/4
        near(u$value,sqrt(diag(V)))
        near(unfactored(u$numerical$covariance),V)
        performance_rows[[length(performance_rows)+1L]] <- data.frame(spec,method=pair,metric="PairedBias",
            coordinate=axes,plugin_mcse=as.double(u$value),base_R_mcse=sqrt(diag(V)),denominator=4L)
    }
}
check(identical(as.double(count),c(1120,2800,5600,32,96))&&length(witness_rows)==24L)
tab(do.call(rbind,groups),"verified-units.tsv")
tab(do.call(rbind,observation_rows),"verified-observation-coordinates.tsv")
tab(do.call(rbind,estimate_rows),"verified-estimates.tsv")
tab(do.call(rbind,witness_rows),"verified-witnesses.tsv")
tab(do.call(rbind,performance_rows),"verified-plugin-mcse.tsv")
tab(do.call(rbind,joint_rows),"verified-joint-blocks.tsv")
tab(do.call(rbind,target_rows),"empirical-population-comparison.tsv")
cat("A2 INDEPENDENT BASE R PASS",checks,"assertions. All 32 receipts and 24 witnesses verified.\n")
