args <- commandArgs(TRUE)
check_args <- length(args)==2L
stopifnot(check_args)
source(file.path(args[[1L]],"qualification/a3-pilot/REFERENCE.R"))
out <- normalizePath(args[[2L]],mustWork=TRUE)
read <- function(name)readRDS(file.path(out,name))
tab <- function(x,name)write.table(x,file.path(out,name),sep="\t",quote=FALSE,row.names=FALSE,na="")
raw <- function(path)readBin(path,"raw",n=file.info(path)$size)
budget <- read.delim(file.path(out,"registered-budget.tsv"))
nfit <- 0L
valid_total <- 0L
on.exit_fit <- function()tab(data.frame(registered_ceiling=64,valid_retained_comparisons=valid_total,
    independent_optimizer_attempts=nfit,native_fits=0,scientific_attempts=0,primitive_transitions=0),
    "independent-fitting-accounting.tsv")
verify <- function(){
    on.exit(on.exit_fit())
    identity <- read("pilot-identities.rds")
    state <- read("final-state.rds")
    view <- read("final-report.rds")
    h <- identity$plan$identity
    ledger <- file.path(out,"continued-ledger")
    check(identical(state$header,identity$header)&&state$sequence==64L&&
        all(state$attempts==1L)&&all(state$status=="Recorded")&&is.null(state$active)&&
        length(state$terminal)==32L&&length(view$rows)==8L&&budget$maximum[budget$category=="independent_fits"]==64)
    filenames <- c("header.rds",sprintf("e-%06d.rds",seq_len(64L)))
    check(setequal(list.files(ledger),filenames)&&identical(readRDS(file.path(ledger,filenames[1L])),state$header))
    events <- lapply(file.path(ledger,filenames[-1L]),readRDS)
    for(i in seq_len(32L)){
        b <- events[[2L*i-1L]]
        e <- events[[2L*i]]
        check(b$record$kind=="begin"&&e$record$kind=="finish"&&b$record$sequence==2L*i-1L&&e$record$sequence==2L*i&&
            b$record$slot==i-1L&&e$record$slot==i-1L&&b$record$attempt==1L&&e$record$attempt==1L&&
            identical(e$record$previous_sha256,b$sha256)&&identical(e$record$detail,state$terminal[[i]])&&
            (i==1L||identical(b$record$previous_sha256,events[[2L*i-2L]]$sha256)))
    }
    for(n in seq.int(4L,32L,by=4L)){
        a <- read(sprintf("anchor-%02d.rds",n))
        packet <- readRDS(file.path(out,"checkpoints",sprintf("%02d",n),paste0(a$label,".rds")))
        f <- filenames[seq_len(2L*n+1L)]
        check(identical(names(packet$events),f)&&
            all(vapply(f,function(name)identical(packet$events[[name]],raw(file.path(ledger,name))),logical(1)))&&
            identical(packet$report$identity$prefix_tip,events[[2L*n]]$sha256)&&
            identical(packet$report$snapshot_id,a$snapshot_id))
    }
    e <- read("scientific-report-export.rds")
    a <- read("report-export-anchor.rds")
    v <- read("report-export-verification.rds")
    check(isTRUE(v$verified)&&identical(v$anchor,a)&&identical(e$report$identity$plan_id,view$identity$plan_id)&&
        identical(e$report$rows,view$rows)&&identical(e$report$identity$snapshot_id,view$snapshot_id)&&identical(e$source,
        readBin(file.path(args[[1L]],"qualification/a3-r1/A3_RegressionAndCountModel.siml"),"raw",n=20000L)))
    available <- vapply(state$terminal,function(u)
        sum(vapply(u$record$methods,function(m)identical(m$admission$point$status,"Admitted"),logical(1))),integer(1))
    valid_total <<- sum(available)
    check(valid_total<=64L)
    output <- vector("list",32L)
    units <- vector("list",32L)
    estimates <- list()
    operations <- list()
    for(i in seq_len(32L)){
        r <- state$terminal[[i]]$record
        b <- h$blocks[[r$unit$scenario]]
        sc <- scenario(b)
        rr <- h$allocation$records[[i]]
        cached <- read(sprintf("observed-%02d.rds",i-1L))
        obs <- r$observation$record
        x <- tx(obs$observed$x)
        y <- tx(obs$observed$y)
        check(identical(x,cached$x)&&identical(y,cached$y)&&
            identical(cached$rows$response,y)&&all(cached$rows$observation_sha256==r$observation$sha256))
        near(cached$rows$reference,y,3e-14)
        check(identical(rr,obs$records$y$sample$start$record)&&r$slot==i-1L&&
            identical(r$unit$scenario,h$scenario_order[[1L+(i-1L)%/%4L]])&&r$unit$replicate==1L+(i-1L)%%4L&&
            identical(obs$unit,r$unit)&&identical(obs$producer,h$generator)&&
            identical(r$plan_id,identity$plan_id)&&identical(obs$observed$y,obs$records$y$result))
        units[[i]] <- data.frame(slot=r$slot,scenario=r$unit$scenario,replicate=r$unit$replicate,family=sc$family,n=sc$n,
            primitive_transitions=obs$records$y$sample$primitive_steps,
            receipt_sha256=state$terminal[[i]]$sha256,observation_sha256=r$observation$sha256)
        unit_results <- list()
        for(m in r$methods){
            method <- method_name(m$invocation)
            full <- method=="Full"
            fit <- m$adapter_fits$fit
            detail <- fit$record$fit
            point <- m$admission$point
            se <- m$admission$se
            axes <- if(full)list("intercept","slope")else list("intercept")
            fixed <- if(full)list()else list("slope")
            point_out <- m$outputs$point
            se_out <- m$outputs$se
            check(identical(fit$record$observation_sha256,r$observation$sha256)&&
                identical(fit$record$unit,r$unit)&&identical(fit$record$invocation,m$invocation)&&
                identical(m$observation_sha256,r$observation$sha256)&&
                identical(point$fit_sha256,fit$sha256)&&identical(se$fit_sha256,fit$sha256)&&
                identical(se$estimate_sha256,point_out$sha256)&&
                identical(point$output_sha256,point_out$sha256)&&identical(se$output_sha256,se_out$sha256)&&
                identical(se$association$operation,"se_association")&&
                identical(point$role$identity,se$role$identity)&&
                identical(point$coefficient_layout$estimated,axes)&&
                identical(point$coefficient_layout$structurally_fixed,fixed)&&
                identical(se$coefficient_layout,point$coefficient_layout))
            ref <- analytic(sc,y,full)
            exists <- !is.null(ref)
            check(identical(exists,detail$host_attempted)&&identical(detail$status,
                if(exists)"Available"else"TerminalScientificFailure"))
            p <- c(NA_real_,NA_real_)
            s <- c(NA_real_,NA_real_)
            if(exists){
                X <- if(full)cbind(1,x)else matrix(1,length(x),1L)
                nfit <<- nfit+1L
                check(nfit<=valid_total)
                cat("A3 INDEPENDENT FIT",nfit,"slot",i-1L,"method",method,"\n")
                if(sc$family=="Normal"){
                    model <- stats::lm.fit(X,y)
                    V <- sum(model$residuals^2)/model$df.residual*solve(crossprod(X))
                }else{
                    model <- stats::glm.fit(X,y,family=stats::poisson(),control=stats::glm.control(epsilon=1e-12))
                    check(isTRUE(model$converged)&&isTRUE(detail$diagnostics$converged))
                    V <- solve(crossprod(X,X*model$fitted.values))
                }
                check(model$rank==ncol(X)&&detail$diagnostics$rank==ncol(X)&&
                    !length(detail$diagnostics$warnings)&&is.null(detail$diagnostics$error))
                p <- tx(point_out$record$result)
                ps <- tx(se_out$record$result)
                near(p,ref$point,2e-8)
                near(ps,ref$se,2e-8)
                near(p,c(unname(model$coefficients),if(!full)0),2e-8)
                near(ps,sqrt(diag(V)),2e-8)
                check(identical(point$status,"Admitted")&&identical(se$status,"Admitted"))
                if(!full)check(identical(detail$coefficient_bits$slope,"0000000000000000")&&
                    identical(p[[2L]],0)&&length(ps)==1L)
                s[seq_along(ps)] <- ps
            }else{
                check(sc$family=="Poisson"&&identical(detail$validity$reason,"poisson_finite_mle_nonexistent")&&
                    identical(detail$reason,"poisson_finite_mle_nonexistent")&&
                    identical(point$status,"TerminalScientificFailure")&&identical(se$status,"Withheld"))
            }
            unit_results[[method]] <- list(point=p,fit=exists,bits=point_out$sha256)
            estimates[[length(estimates)+1L]] <- data.frame(slot=r$slot,scenario=r$unit$scenario,
                replicate=r$unit$replicate,method,family=sc$family,n=sc$n,finite_MLE=exists,
                negative_group_total=sum(y[x<0]),positive_group_total=sum(y[x>0]),
                intercept=p[[1L]],slope=p[[2L]],intercept_SE=s[[1L]],slope_SE=s[[2L]],
                structural_slope_fixed=!full,fit_sha256=fit$sha256,output_sha256=point_out$sha256,
                observation_sha256=r$observation$sha256)
        }
        output[[i]] <- unit_results
        operations[[i]] <- cached$rows
    }
    check(nfit==valid_total)
    tab(do.call(rbind,units),"verified-units.tsv")
    tab(do.call(rbind,estimates),"verified-estimates-and-se.tsv")
    tab(do.call(rbind,operations),"verified-row-observations.tsv")
    nullable <- function(x)if(is.null(x))""else paste(as.double(x),collapse=",")
    rows <- list()
    conditional <- list()
    ref_mcse <- list()
    for(i in seq_along(view$rows)){
        note <- view$rows[[i]]
        cohort <- seq.int(4L*i-3L,4L*i)
        ids <- lapply(state$terminal[cohort],function(u)u$record$unit)
        sc <- scenario(h$blocks[[note$scenario]])
        target <- sc$beta
        normal <- sc$family=="Normal"
        cell <- function(n)note$cells[[n]]
        check(note$declared==4L&&note$attempts==4L&&identical(note$scenario,h$scenario_order[[i]]))
        contributions <- list()
        for(m in c("Full","Restricted")){
            result <- lapply(output[cohort],`[[`,m)
            fit <- vapply(result,`[[`,logical(1),"fit")
            fcell <- cell(paste0(m,"Failure"))
            check(identical(fcell$status,"Available")&&fcell$denominator==4L&&
                fcell$counts[["TerminalScientificFailure"]]==sum(!fit)&&fcell$counts[["Successful"]]==sum(fit)&&
                identical(lapply(fcell$contributions,`[[`,"unit"),ids))
            near(fcell$value,mean(!fit),0)
            errs <- sweep(do.call(rbind,lapply(result,`[[`,"point")),2L,target,"-")
            E <- errs[fit,,drop=FALSE]
            if(nrow(E)){
                conditional[[length(conditional)+1L]] <- data.frame(scenario=note$scenario,method=m,
                    family=sc$family,successes=nrow(E),conditional_bias=nullable(colMeans(E)),
                    conditional_MSE=nullable(t(crossprod(E)/nrow(E))),
                    conditional_quadratic_risk=mean(rowSums(E^2)),
                    scope="conditional retained successful fits, descriptive")
            }
            if(normal)check(all(fit))
            bias <- colMeans(E)
            MSE <- if(nrow(E))crossprod(E)/nrow(E)else NULL
            risk <- mean(rowSums(E^2))
            target_cells <- setNames(list(bias,MSE,sqrt(risk)),c("Bias","MSE","RMSE"))
            for(kind in names(target_cells)){
                a <- cell(paste0(m,kind))
                ref <- a$reference$record
                near(represented(ref$outcome),target,0)
                check(identical(ref$form,"Exact")&&identical(ref$admission,"Admitted")&&
                    identical(ref$target,a$target)&&a$eligible==4L&&a$declared==4L&&a$recorded==4L&&
                    a$valid_port==sum(fit)&&a$terminal_scientific_failure==sum(!fit)&&
                    identical(lapply(a$contributions,`[[`,"unit"),ids)&&
                    identical(lapply(a$contributions,`[[`,"output_sha256"),lapply(result,`[[`,"bits")))
                if(normal){
                    check(a$denominator==4L&&identical(a$status,"Available"))
                    near(a$value,target_cells[[kind]])
                    if(kind=="RMSE")near(a$quadratic_risk,risk)
                }else check(identical(a$status,"Withheld")&&is.null(a$value)&&is.null(a$denominator)&&
                    identical(a$reason,"unconditional_finite_estimator_not_defined"))
                u <- cell(paste0(m,kind,"MCSE"))
                if(!normal)check(u$status=="Withheld"&&is.null(u$value)&&is.null(u$denominator))
            }
            if(normal){
                H <- cbind(errs,errs[,1L]^2,errs[,1L]*errs[,2L],errs[,2L]^2,rowSums(errs^2))
                colnames(H) <- c("vector_bias:1","vector_bias:2","vector_mse:1,1","vector_mse:1,2",
                    "vector_mse:2,2","vector_rmse:quadratic_risk")
                J <- diag(c(rep(1,5),1/(2*sqrt(risk))))
                V <- J%*%stats::cov(H)%*%t(J)/4
                dimnames(V) <- list(colnames(H),colnames(H))
                index <- list(Bias=1:2,MSE=3:5,RMSE=6L)
                for(kind in names(index)){
                    z <- index[[kind]]
                    u <- cell(paste0(m,kind,"MCSE"))
                    check(u$status=="ModelBasedMCSEAvailable"&&u$denominator==4L&&
                        u$procedure$assumptions$population_error_moment_order==if(kind=="Bias")2L else 4L)
                    near(u$value,sqrt(diag(V)[z]))
                    factor <- u$numerical$covariance
                    near(factor$normalized*outer(factor$scale,factor$scale),V[z,z,drop=FALSE])
                    j <- u$joint
                    check(setequal(j$rows,colnames(H)))
                    near(j$normalized*outer(j$scale,j$scale),V[j$rows,j$rows,drop=FALSE])
                    ref_mcse[[length(ref_mcse)+1L]] <- data.frame(scenario=note$scenario,method=m,metric=kind,
                        coordinate=colnames(H)[z],native=as.numeric(u$value),independent=sqrt(diag(V)[z]))
                }
                contributions[[m]] <- errs
            }
        }
        p <- cell("BiasDifference")
        u <- cell("BiasDifferenceMCSE")
        if(normal){
            diff <- contributions$Full-contributions$Restricted
            V <- stats::cov(diff)/4
            check(p$status=="Available"&&p$denominator==4L&&u$status=="ModelBasedMCSEAvailable"&&u$denominator==4L)
            near(p$value,colMeans(diff))
            near(u$value,sqrt(diag(V)))
            near(u$numerical$covariance$normalized*outer(u$numerical$covariance$scale,u$numerical$covariance$scale),V)
            ref_mcse[[length(ref_mcse)+1L]] <- data.frame(scenario=note$scenario,method="Full minus restricted",
                metric="PairedBias",coordinate=c("intercept","slope"),native=as.numeric(u$value),independent=sqrt(diag(V)))
        }else check(p$status=="Withheld"&&u$status=="Withheld"&&is.null(p$value)&&is.null(u$value))
        for(n in names(note$cells)){
            v <- note$cells[[n]]
            rows[[length(rows)+1L]] <- data.frame(scenario=note$scenario,family=sc$family,n=sc$n,
                beta0=target[[1L]],beta1=target[[2L]],request=n,status=v$status,
                denominator=if(is.null(v$denominator))NA_integer_ else v$denominator,
                value=nullable(if(is.matrix(v$value))t(v$value)else v$value),
                quadratic_risk=if(is.null(v$quadratic_risk))NA_real_ else v$quadratic_risk,
                reason=if(is.null(v$reason))""else v$reason)
        }
    }
    tab(do.call(rbind,rows),"scientific-report.tsv")
    tab(do.call(rbind,conditional),"conditional-descriptive.tsv")
    tab(do.call(rbind,ref_mcse),"verified-gaussian-mcse.tsv")
    check(nrow(do.call(rbind,operations))==960L&&nrow(do.call(rbind,units))==32L&&
        sum(vapply(units,function(u)u$primitive_transitions,numeric(1L)))==1440)
    cat("A3 INDEPENDENT PASS: all 32 observations records, 64 method dispositions, fit and report arithmetic, applied MCSE and retained custody.\n")
}
verify()
