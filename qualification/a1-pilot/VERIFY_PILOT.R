# Independent base R verifier. Reads native bytes only and never dispatches.
args <- commandArgs(TRUE)
stopifnot(length(args) == 2L)
out <- normalizePath(args[[1L]], mustWork = TRUE)
source(args[[2L]])
near <- function(x,y,tol=1e-10) {
    stopifnot(length(x)==length(y),all(is.finite(x)),all(is.finite(y)),
        all(abs(x-y)<=tol*pmax(1,abs(y))))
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
normal_receipt <- function(s,allocation,starts,mu,sigma2,n) {
    stopifnot(identical(s$algorithm,"normal-box-muller-represented-v1"),
        s$count==n,s$primitive_steps==2*n,length(s$numerators)==2*n,
        identical(s$start$config,allocation$config),identical(s$cursor$config,allocation$config),
        identical(s$cursor$record,s$start$record),s$start$used==0,s$cursor$used==2*n)
    slot <- s$start$record$slot+1L
    stopifnot(identical(s$start$record,allocation$records[[slot]]))
    state <- starts[[slot]]
    equal_word(state,s$start$state)
    for(j in seq_along(s$numerators)) {
        a <- (mul_mod(state[[2]],1403580,m1)-mul_mod(state[[1]],810728,m1))%%m1
        b <- (mul_mod(state[[6]],527612,m2)-mul_mod(state[[4]],1370589,m2))%%m2
        word <- if(a>b)a-b else a-b+m1
        equal_word(word,s$numerators[[j]])
        state <- c(state[2:3],a,state[5:6],b)
    }
    equal_word(state,s$cursor$state)
    u <- s$numerators/(m1+1)
    j <- seq.int(1L,2L*n,by=2L)
    mu + sqrt(sigma2)*sqrt(-2*log(u[j]))*cos(2*pi*u[j+1L])
}
read_events <- function(path, plan, report) {
    header <- readRDS(file.path(path,"header.rds"))
    stopifnot(identical(header$plan_id,plan$plan_id))
    files <- list.files(path,"^e-[0-9]+[.]rds$",full.names=TRUE)
    stopifnot(length(files)>0L)
    events <- lapply(files,readRDS)
    for(i in seq_along(events)) {
        e <- events[[i]]$record
        stopifnot(e$sequence==i,identical(e$plan_id,plan$plan_id))
        if(i>1L) stopifnot(identical(e$previous_sha256,events[[i-1L]]$sha256))
    }
    stopifnot(identical(tail(events,1L)[[1L]]$sha256,report$identity$prefix_tip),
        identical(report$identity$plan_id,plan$plan_id))
    events
}
finish_events <- function(events) Filter(function(e)identical(e$record$kind,"finish"),events)

close_key <- function(key, name) endsWith(key$id, paste0(nchar(name, type = "bytes"), ":", name))
tab <- function(x,name) write.table(x,file.path(out,name),sep="\t",quote=FALSE,row.names=FALSE,na="NA")
# Native canonical and runtime orderings can differ for the same key.
key_fields <- function(x) {
    stopifnot(is.list(x),length(x)==3L,setequal(names(x),c("id","kind","revision")))
    x[c("id","kind","revision")]
}
same_key <- function(a,b) identical(key_fields(a),key_fields(b))
verify <- function() {
    plan <- readRDS(file.path(out, "original-A1-prospective-plan.rds"))
    preflight <- readRDS(file.path(out, "preflight-identities.rds"))
    report <- readRDS(file.path(out, "final-report.rds"))
    witness <- readRDS(file.path(out, "applicability-witnesses.rds"))
    header <- readRDS(file.path(out, "ledger", "header.rds"))
    h <- plan$identity
    stopifnot(identical(plan$plan_id,preflight$plan_id), identical(report$identity$plan_id,plan$plan_id),
        identical(report$identity$source_sha256,h$source_sha256),
        identical(report$identity$software_manifest_sha256,h$software_manifest_sha256),
        identical(report$identity$request,header$request), h$declared_units==180L,
        h$replication$policy=="fixed", h$replication$scope=="per_scenario", h$config$seed==20260301L,
        h$replication$replicates==10L, length(h$blocks)==18L,
        identical(names(witness),h$scenario_order), length(preflight$address_tokens)==180L,
        !anyDuplicated(preflight$address_tokens))
    ledger <- file.path(out,"ledger")
    events <- read_events(ledger,plan,report)
    stopifnot(length(events)==360L,
        identical(vapply(events,function(e) e$record$kind,character(1)),rep(c("begin","finish"),180L)),
        identical(vapply(events,function(e) e$record$slot,integer(1)),rep(0:179,each=2L)),
        all(vapply(events,function(e)e$record$attempt==1L,logical(1))))
    finishes <- finish_events(events)
    receipts <- lapply(finishes,function(e)e$record$detail)
    stopifnot(identical(report$identity$receipt_versions,unname(lapply(receipts,function(r)r$sha256))))
    starts <- stream_initial(h$config$seed,180L)
    identities <- do.call(rbind,lapply(h$blocks,function(b)
        as.data.frame(lapply(b$premises[c("n","mu","sigma2")],function(p)numbers(p$outcome)))))
    grid <- a1_grid()
    token <- function(x) sprintf("%d:%d:%d",x$n,x$mu,x$sigma2)
    stopifnot(!anyDuplicated(token(identities)),setequal(token(identities),token(grid)))
    ids <- c("Mean","Shrink","Shift")
    methods <- vapply(a1_methods,function(name) {
        m <- which(vapply(h$methods,close_key,logical(1),name))
        stopifnot(length(m)==1L)
        m
    },integer(1))
    points <- joints <- pairs <- ports <- verified_units <- list()
    observations <- transitions <- shared_work <- evaluation_work <- 0L
    for (i in seq_along(h$blocks)) {
        block <- h$blocks[[i]]
        s <- identities[i,]
        R <- block$replications
        index <- seq.int(block$first_slot,block$last_slot)+1L
        units <- lapply(seq_len(R),function(r)list(study=h$study,scenario=block$scenario,replicate=r))
        estimates <- matrix(NA_real_,R,3L,dimnames=list(NULL,a1_methods))
        errors_obs <- numeric(R)
        errors_output <- numeric(R)
        expected_ports <- lapply(methods,function(m) {
            key <- h$methods[[m]]
            list(output="point",producer=key[c("id","kind","revision")])
        })
        target <- NULL
        models <- witness[[block$scenario]]
        proofs <- lapply(expected_ports,function(port) {
            m <- Filter(function(v)identical(v$proof$port,port),models)
            stopifnot(length(m)==1L)
            m[[1L]]
        })
        basis_hash <- vapply(proofs,`[[`,character(1),"basis_sha256")
        stopifnot(length(unique(basis_hash))==1L)
        for (j in seq_along(proofs)) {
            proof <- proofs[[j]]$proof
            b <- proof$basis
            stopifnot(identical(proof$slope,list(c(1,1),c(4,5),c(1,1))[[j]]),
                identical(proof$offset,list(c(0,1),c(0,1),c(1,10))[[j]]),
                identical(b$scenario,block$scenario), identical(b$producer,h$generator),
                identical(b$component,"X"), b$count==s$n,
                identical(proofs[[j]]$input$form,"operation"), identical(proofs[[j]]$input$name,"average"))
            near(bits(b$parameters$mean[[1L]]),s$mu)
            near(bits(b$parameters$variance[[1L]]),s$sigma2)
        }
        for (k in seq_along(index)) {
            slot <- index[[k]]
            u <- units[[k]]
            receipt <- receipts[[slot]]
            r <- receipt$record
            obs <- r$observation$record
            draw <- obs$records$X
            sample <- draw$sample
            start <- sample$start$record
            address <- start$request$address
            stopifnot(identical(r$plan_id,plan$plan_id), identical(r$slot,slot-1L),
                identical(r$unit,u), identical(obs$unit,u), identical(obs$plan_id,plan$plan_id),
                identical(obs$producer,h$generator), identical(obs$status,"Available"),
                identical(names(obs$observed),"X"), identical(obs$observed$X,draw$result),
                identical(start,h$allocation$records[[slot]]), start$slot == slot-1L,
                identical(address$scenario,u$scenario), identical(address$replicate,u$replicate),
                identical(address$namespace,h$namespace),identical(address$role,"data"),
                identical(draw$law$outcome$type$law,"Normal"), length(draw$parents)==0L,
                length(r$shared)==1L, length(r$methods)==3L)
            expected_obs <- normal_receipt(sample,h$allocation,starts,s$mu,s$sigma2,s$n)
            x <- numbers(obs$observed$X$outcome)
            near(x,expected_obs)
            errors_obs[[k]] <- max(abs(x-expected_obs))
            ave <- sum(x)/length(x)
            aux <- r$shared[[1L]]
            port <- aux$record$ports$average
            stopifnot(length(aux$record$ports)==1L, identical(aux$record$unit,u), identical(port$unit,u),
                identical(aux$record$observation_sha256,r$observation$sha256),
                identical(aux$record$plan_id,plan$plan_id))
            near(numbers(port$result$outcome),ave)
            for (j in seq_along(a1_methods)) {
                proof <- proofs[[j]]$proof
                b <- proof$basis
                m <- r$methods[[methods[[j]]]]
                output <- m$outputs$point
                link <- m$shared_inputs$statistic
                stopifnot(identical(proof$port,output$record$port), identical(b$sampler,start$request$contract),
                    identical(b$parameters,draw$law$outcome$payload$rc2$parameters),
                    identical(b$count,sample$count), identical(m$invocation,h$methods[[methods[[j]]]]),
                    identical(m$unit,u), identical(output$record$unit,u),
                    identical(m$observation_sha256,r$observation$sha256),
                    identical(m$admission$point$status,"Admitted"), !length(m$adapter_fits),
                    identical(m$admission$point$role$identity,proof$target),
                    identical(m$admission$point$output_sha256,output$sha256),
                    identical(link$port,port$port), identical(port$port$producer[c("id","kind","revision")],proofs[[j]]$input$owner[c("id","kind","revision")]),
                    identical(link$producer_sha256,aux$sha256), identical(link$result_sha256,port$result_sha256))
                y <- numbers(output$record$result$outcome)
                estimate_reference <- a1_a[[j]]*ave+a1_b[[j]]
                near(y,estimate_reference)
                errors_output[[k]] <- max(errors_output[[k]],abs(y-estimate_reference))
                estimates[k,j] <- y
                evaluation_work <- evaluation_work+1L
            }
            target <- proofs[[1L]]$proof$target
            observations <- observations+length(x)
            transitions <- transitions+sample$primitive_steps
            shared_work <- shared_work+length(r$shared)
        }
        row <- report$rows[[i]]
        cells <- row$cells
        stopifnot(identical(row$scenario,block$scenario),identical(row$declared,R),
            length(cells)==24L,row$status_counts[["Recorded"]]==R,row$attempts==R)
        empirical <- a1_empirical(estimates,s$mu)
        ideal <- a1_population(s$n,s$mu,s$sigma2,R)
        s_label <- sprintf("n%03d-mu%d-v%d",s$n,s$mu,s$sigma2)
        verified_units[[i]] <- data.frame(scenario=s_label,slot=index-1L,
            replicate=seq_len(R),observations=s$n,observation_max_abs_delta=errors_obs,
            estimator_max_abs_delta=errors_output,receipt_sha256=report$identity$receipt_versions[index] |> unlist())
        for (j in seq_along(ids)) {
            for (metric in a1_metrics) {
                key <- paste0(ids[[j]],switch(metric,bias="Bias",mse="MSE",rmse="RMSE"))
                point <- cells[[key]]
                uc <- cells[[paste0(key,"MCSE")]]
                proof <- proofs[[j]]$proof
                a <- uc$procedure$assumptions
                stopifnot(identical(point$status,"Available"), identical(uc$status,"ModelBasedMCSEAvailable"),
                    point$denominator==R, uc$denominator==R, point$declared==R, point$evaluable==R,
                    identical(point$target,target), identical(point$reference$target,point$target),
                    identical(point$reference$form,"Exact"), identical(point$reference$use,point$evaluation),
                    identical(point$port,proof$port), identical(point$reference$source_sha256,h$source_sha256),
                    same_key(uc$operand,point$evaluation), identical(uc$target,point$target),
                    identical(lapply(point$contributions,function(x)x$unit),units),
                    identical(a$id,"fixed_iid_affine_normal_mean_delta_v1"),
                    identical(a$reference,"exact_fixed"), identical(a$port,proof$port),
                    identical(a$basis_sha256,basis_hash[[j]]), identical(a$slope,proof$slope),
                    identical(a$offset,proof$offset), identical(a$population_error_moment_order,
                        if(metric=="bias") 2L else 4L),
                    identical(a$covariance_denominator,"R-1"), identical(a$mc_denominator,"R"),
                    !a$fallback, !uc$ideal_law_exactness, !uc$population_zero_variance_established)
                near(bits(point$reference$bits),s$mu)
                for (k in seq_along(units)) {
                    c <- point$contributions[[k]]
                    m <- receipts[[index[[k]]]]$record$methods[[methods[[j]]]]
                    stopifnot(identical(c$status,"Admitted"),
                        identical(c$output_sha256,m$outputs$point$sha256),
                        identical(c$reference_sha256,point$reference$sha256))
                    near(c$value,estimates[k,j])
                }
                k <- paste(a1_methods[[j]],metric,sep=".")
                ref_point <- empirical$point[[k]]
                ref_se <- sqrt(empirical$covariance[k,k])
                near(point$value,ref_point)
                near(uc$value,ref_se)
                ideal_point <- ideal$point[[k]]
                ideal_se <- sqrt(ideal$covariance[k,k])
                points[[length(points)+1L]] <- data.frame(scenario=s_label,method=a1_methods[[j]],metric,
                    R,point=point$value,reference_point=ref_point,point_abs_delta=abs(point$value-ref_point),
                    mcse=uc$value,reference_mcse=ref_se,mcse_abs_delta=abs(uc$value-ref_se),
                    ideal_point,ideal_mcse=ideal_se,scaled_departure=(ref_point-ideal_point)/ideal_se)
                if(metric %in% c("bias","rmse")) {
                    joint <- uc$joint
                    order <- joint$rows
                    stopifnot(identical(order,c(metric,if(metric=="bias")"rmse"else"bias")),
                        same_key(joint$evaluations[[1L]],point$evaluation),
                        same_key(joint$evaluations[[2L]],cells[[paste0(ids[[j]],if(metric=="bias")"RMSE"else"Bias")]]$evaluation),
                        !any(joint$physical_unrepresentable))
                    keys <- paste(a1_methods[[j]],order,sep=".")
                    ref <- empirical$covariance[keys,keys]
                    near(as.numeric(joint$physical),as.numeric(ref))
                    near(as.numeric(joint$normalized)*joint$scale^2,as.numeric(ref))
                    if(metric=="bias")
                        joints[[length(joints)+1L]] <- data.frame(scenario=s_label,method=a1_methods[[j]],
                            row=rep(order,2L),column=rep(order,each=2L),native=as.numeric(joint$physical),
                            reference=as.numeric(ref),abs_delta=abs(as.numeric(joint$physical)-as.numeric(ref)))
                }
            }
            ports[[length(ports)+1L]] <- data.frame(scenario=s_label,method=a1_methods[[j]],witness=basis_hash[[j]],
                verified_records=R,target_revision=proof$target$key$revision,
                slope=a1_a[[j]],offset=a1_b[[j]])
        }
        for (contrast in names(a1_pairs)) {
            pair <- a1_pairs[[contrast]]
            j <- match(pair,a1_methods)
            ref_cells <- cells[paste0(ids[j],"Bias")]
            c <- cells[[contrast]]
            u <- cells[[paste0(contrast,"MCSE")]]
            d <- empirical$errors[,j[[1L]]]-empirical$errors[,j[[2L]]]
            ref <- mean(d)
            ref_se <- sd(d)/sqrt(R)
            constant <- identical(contrast,"ShiftMinusMean")
            stopifnot(identical(c$status,"Available"),identical(u$status,"ModelBasedMCSEAvailable"),
                c$denominator==R,u$denominator==R,same_key(u$operand,c$evaluation),
                identical(lapply(c$operands,key_fields),unname(lapply(ref_cells,function(x)key_fields(x$evaluation)))),
                identical(u$numerical$ideal_model_zero_contrast_variance,constant),
                !u$population_zero_variance_established,
                identical(unname(vapply(u$procedure$assumptions,`[[`,character(1),"basis_sha256")),
                    unname(basis_hash[j])))
            covariance <- u$numerical$covariance
            near(c$value,ref)
            near(u$value,ref_se)
            near(as.numeric(covariance$normalized)*covariance$scale^2,var(d)/R)
            ideal_pair <- a1_contrast(ideal,pair,"bias")
            ideal_pair[[2L]] <- abs(diff(a1_a[pair]))*sqrt(s$sigma2/(s$n*R))
            pairs[[length(pairs)+1L]] <- data.frame(scenario=s_label,contrast,R,native=c$value,
                reference=ref,point_abs_delta=abs(c$value-ref),mcse=u$value,
                reference_mcse=ref_se,mcse_abs_delta=abs(u$value-ref_se),ideal_bias=ideal_pair[[1L]],
                ideal_mcse=ideal_pair[[2L]],ideal_constant=constant)
        }
    }
    stopifnot(observations==8400L,transitions==16800L,shared_work==180L,evaluation_work==540L)
    consumption <- read.delim(file.path(out,"batch-accounting.tsv"))
    stopifnot(nrow(consumption)==8L,identical(consumption$recorded_total,c(seq.int(24L,168L,by=24L),180L)),
        sum(consumption$draws)==180L,sum(consumption$observations)==observations,
        sum(consumption$primitives)==transitions,sum(consumption$shared)==shared_work,
        sum(consumption$methods)==evaluation_work,
        all(consumption[c("interrupted","fits","replacements","retries","scientific_replays")]==0L))
    checkpoints <- read.delim(file.path(out,"checkpoint-accounting.tsv"))
    stopifnot(nrow(checkpoints)==8L,identical(checkpoints$recorded,consumption$recorded_total))
    for (i in seq_len(nrow(checkpoints))) {
        n <- checkpoints$recorded[[i]]
        file <- file.path(out,sprintf("checkpoint-%03d",n),"a1-estimator-comparison.rds")
        z <- readRDS(file)
        anchor <- readRDS(file.path(out,sprintf("anchor-%03d.rds",n)))
        stopifnot(identical(anchor$sha256,checkpoints$sha256[[i]]),
            identical(anchor$snapshot_id,z$report$snapshot_id),length(z$events)==2L*n+1L,
            checkpoints$retained_event_bytes[[i]]==sum(lengths(z$events)),
            checkpoints$checkpoint_bytes[[i]]==file.info(file)$size)
        for (name in names(z$events)) {
            p <- file.path(ledger,name)
            stopifnot(identical(z$events[[name]],readBin(p,"raw",n=file.info(p)$size)))
        }
        if (i == nrow(checkpoints)) stopifnot(identical(z$report,report))
    }
    x <- readRDS(file.path(out,"public-report-export.rds"))
    anchored <- readRDS(file.path(out,"public-report-verification.rds"))
    stopifnot(isTRUE(anchored$verified), identical(anchored$anchor$snapshot_id,report$snapshot_id),
        identical(x$report$rows,report$rows), identical(x$report$snapshot_id,report$snapshot_id))
    for (o in list(list("unit-verification.tsv",verified_units),list("scalar-results.tsv",points),
        list("within-port-joint.tsv",joints),list("paired-results.tsv",pairs),list("verified-witnesses.tsv",ports)))
        tab(do.call(rbind,o[[2L]]),o[[1L]])
    cat("PASS: 180 exact scientific identities; 16,800 primitive numerators; 8,400 observations; 540 estimates.\n",
        "PASS: 162 point metrics and scalar MCSEs; 54 joint blocks; 54 paired points and MCSEs.\n",
        "PASS: all 54 applicability witnesses match retained laws, authorized shared producers and exact reference cohorts.\n",
        "PASS: eight exact checkpoints and final native report/independent anchor custody.\n",sep="")
}
withCallingHandlers(verify(),error=function(e) {
    cat("INDEPENDENT VERIFICATION FAILED:",conditionMessage(e),"\n")
    traceback(2L)
})
