# Independent ideal-law and empirical arithmetic. This file requires only base R.
a1_methods <- c("SampleMean", "Shrinkage", "ShiftedMean")
a1_a <- setNames(c(1, 0.8, 1), a1_methods)
a1_b <- setNames(c(0, 0, 0.1), a1_methods)
a1_metrics <- c("bias", "mse", "rmse")
a1_order <- unlist(lapply(a1_methods, function(m) paste(m, a1_metrics, sep = ".")), use.names = FALSE)
a1_pairs <- list(ShrinkMinusMean = c("Shrinkage","SampleMean"),
    ShiftMinusMean = c("ShiftedMean","SampleMean"),
    ShiftMinusShrink = c("ShiftedMean","Shrinkage"))

a1_grid <- function() {
    d <- expand.grid(mu = 0:2, sigma2 = c(1,4), n = c(10L,30L,100L),
        KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
    d <- d[c("n","mu","sigma2")]
    d$scenario <- sprintf("n%03d-mu%d-v%d", d$n, d$mu, d$sigma2)
    d
}

a1_jacobian <- function(mse) {
    J <- matrix(0,9L,6L,dimnames=list(a1_order,
        unlist(lapply(a1_methods,function(m)paste(m,c("e","e2"),sep=".")),use.names=FALSE)))
    for(i in seq_along(a1_methods)) {
        J[3L*i-2L,2L*i-1L] <- 1
        J[3L*i-1L,2L*i] <- 1
        J[3L*i,2L*i] <- if(mse[[i]]>0) 1/(2*sqrt(mse[[i]])) else NA_real_
    }
    J
}

a1_population <- function(n, mu, sigma2, R = 10L) {
    stopifnot(length(R)==1L, R>=2L)
    tau2 <- sigma2/n
    delta <- (a1_a-1)*mu+a1_b
    var_estimate <- a1_a^2*tau2
    mse <- var_estimate+delta^2
    K <- outer(a1_a,a1_a)*tau2
    J <- a1_jacobian(mse)
    C <- matrix(0,6L,6L,dimnames=list(colnames(J),colnames(J)))
    for(j in seq_along(a1_methods)) for(k in seq_along(a1_methods)) {
        je<-2L*j-1L; ke<-2L*k-1L
        C[je,ke] <- K[j,k]
        C[je,ke+1L] <- 2*delta[[k]]*K[j,k]
        C[je+1L,ke] <- 2*delta[[j]]*K[j,k]
        C[je+1L,ke+1L] <- 2*K[j,k]^2+4*delta[[j]]*delta[[k]]*K[j,k]
    }
    V <- J %*% C %*% t(J)/R
    point <- setNames(as.vector(rbind(delta,mse,sqrt(mse))),a1_order)
    list(point=point, variance=var_estimate, moments=C, covariance=V)
}

a1_empirical <- function(estimates, mu) {
    stopifnot(identical(colnames(estimates),a1_methods), all(is.finite(estimates)), nrow(estimates)>=2L)
    errors <- estimates-mu
    H <- do.call(cbind,lapply(seq_along(a1_methods),function(i)cbind(errors[,i],errors[,i]^2)))
    mse <- colMeans(errors^2)
    J <- a1_jacobian(mse)
    colnames(H) <- colnames(J)
    keep <- !is.na(rowSums(J))
    V <- matrix(NA_real_,9L,9L,dimnames=list(a1_order,a1_order))
    V[keep,keep] <- J[keep,,drop=FALSE] %*% cov(H) %*% t(J[keep,,drop=FALSE])/nrow(H)
    list(point=setNames(as.vector(rbind(colMeans(errors),mse,sqrt(mse))),a1_order),
        estimator_variance=apply(estimates,2,var), moments=cov(H), covariance=V, errors=errors)
}

a1_contrast <- function(x, pair, metric) {
    ids <- paste(pair,metric,sep=".")
    variance <- sum(x$covariance[ids,ids,drop=FALSE]*matrix(c(1,-1,-1,1),2L))
    c(left_minus_right=unname(x$point[ids[1L]]-x$point[ids[2L]]),
      mcse=sqrt(max(0,variance)))
}

a1_example_checks <- function() {
    grid <- a1_grid()
    # A three-node standard Normal quadrature is exact through degree five.
    # This independently checks all moments of error and squared error.
    node <- c(-sqrt(3),0,sqrt(3))
    weight <- c(1/6,2/3,1/6)
    for(i in seq_len(nrow(grid))) {
        s <- grid[i,]
        p <- a1_population(s$n,s$mu,s$sigma2)
        z <- s$mu+sqrt(s$sigma2/s$n)*node
        E <- sapply(seq_along(a1_methods),function(j)a1_a[[j]]*z+a1_b[[j]]-s$mu)
        H <- do.call(cbind,lapply(seq_along(a1_methods),function(j)cbind(E[,j],E[,j]^2)))
        h <- colSums(H*weight)
        D <- sweep(H,2L,h)
        C <- crossprod(D,D*weight)
        stopifnot(max(abs(C-p$moments)) < 1e-12,
            max(abs(h[seq(1,6,by=2)]-p$point[grepl("[.]bias$",names(p$point))])) < 1e-12,
            max(abs(h[seq(2,6,by=2)]-p$point[grepl("[.]mse$",names(p$point))])) < 1e-12)
        for(pair in a1_pairs) {
            contrast <- a1_contrast(p,pair,"bias")
            exact <- sum(c(1,-1)*((a1_a[pair]-1)*s$mu+a1_b[pair]))
            exact_se <- abs(diff(a1_a[pair]))*sqrt(s$sigma2/(s$n*10))
            stopifnot(abs(contrast[[1L]]-exact)<1e-12,abs(contrast[[2L]]-exact_se)<1e-12)
        }
    }
    means <- c(0,1,2,3)
    estimates <- sapply(seq_along(a1_methods),function(i)a1_a[[i]]*means+a1_b[[i]])
    colnames(estimates) <- a1_methods
    e <- a1_empirical(estimates,1)
    contrast <- a1_contrast(e,a1_pairs$ShrinkMinusMean,"bias")
    shift <- a1_contrast(e,a1_pairs$ShiftMinusMean,"bias")
    stopifnot(abs(e$point[["SampleMean.bias"]]-0.5)<1e-12,
        abs(e$point[["SampleMean.mse"]]-1.5)<1e-12,
        abs(e$point[["SampleMean.rmse"]]-sqrt(1.5))<1e-12,
        abs(e$covariance[1L,1L]-5/12)<1e-12,
        abs(contrast[[1L]]+0.3)<1e-12,abs(contrast[[2L]]-0.2*sqrt(5/12))<1e-12,
        abs(shift[[1L]]-0.1)<1e-12,shift[[2L]]<1e-8)
    cat("PASS: analytic moments cross-checked by deterministic Gaussian quadrature for all 18 scenarios.\n")
    cat("PASS: 54 paired-bias population contrasts and MCSEs checked against closed forms.\n")
    cat("PASS: fixed-input empirical, joint denominator and paired arithmetic checks.\n")
}

a1_write <- function(out) {
    tab <- function(x,path)write.table(x,file.path(out,path),sep="\t",quote=FALSE,row.names=FALSE)
    grid <- a1_grid()
    details <- joint <- pairs <- list()
    for(i in seq_len(nrow(grid))) {
        s <- grid[i,]
        p <- a1_population(s$n,s$mu,s$sigma2)
        d <- cbind(s[rep.int(1L,3L),],method=a1_methods,a=unname(a1_a),b=unname(a1_b),
            bias=unname(p$point[seq(1,9,by=3)]),variance=unname(p$variance),
            mse=unname(p$point[seq(2,9,by=3)]),rmse=unname(p$point[seq(3,9,by=3)]))
        se <- sqrt(diag(p$covariance))
        d$bias_mcse_exact_R10 <- se[seq(1,9,by=3)]
        d$mse_mcse_exact_R10 <- se[seq(2,9,by=3)]
        d$rmse_mcse_delta_R10 <- se[seq(3,9,by=3)]
        details[[i]] <- d
        cov_rows <- expand.grid(row=a1_order,column=a1_order,stringsAsFactors=FALSE)
        joint[[i]] <- cbind(s[rep.int(1L,81L),],cov_rows,covariance_R10=as.vector(p$covariance))
        paired <- lapply(names(a1_pairs),function(nm) {
            pair <- a1_pairs[[nm]]
            z <- vapply(a1_metrics,function(m)a1_contrast(p,pair,m),numeric(2))
            data.frame(contrast=nm,left=pair[[1]],right=pair[[2]],metric=a1_metrics,
                difference=unname(z[1L,]),mcse_R10=unname(z[2L,]),
                mcse_kind=c("exact","exact","first_order_delta"))
        })
        pairs[[i]] <- cbind(s[rep.int(1L,9L),],do.call(rbind,paired))
    }
    tab(do.call(rbind,details),"POPULATION_REFERENCE_R10.tsv")
    tab(do.call(rbind,joint),"JOINT_MONTE_CARLO_COVARIANCE_R10.tsv")
    tab(do.call(rbind,pairs),"PAIRED_REFERENCE_R10.tsv")
    tab(transform(grid,planned_replicates=10L,planned_observations=10L*n,
        planned_primitive_transitions=20L*n,planned_method_evaluations=30L,
        proposed_replicates=4L,proposed_observations=4L*n,
        proposed_primitive_transitions=8L*n,proposed_method_evaluations=12L),"SCENARIO_BUDGET.tsv")
}

if (sys.nframe()==0L) {
    args <- commandArgs(TRUE)
    stopifnot(length(args)==1L,dir.exists(args[[1L]]))
    a1_example_checks()
    a1_write(args[[1L]])
    cat("Wrote ideal-law tables only. No random numbers, SimLang execution or fitting.\n")
}
