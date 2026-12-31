# Independent theoretical and plug-in references using base R only.
# The quadrature nodes below are deterministic checks, not simulated data.
args <- commandArgs(TRUE)
stopifnot(length(args)==1L)
out <- normalizePath(args[[1L]],mustWork=TRUE)
tab <- function(x,name) write.table(x,file.path(out,name),sep="\t",quote=FALSE,row.names=FALSE)
method_names <- c("SampleMean","Uniform","Coordinate")
pair_index <- list(UniformMinusMean=c(2,1),CoordinateMinusMean=c(3,1),CoordinateMinusUniform=c(3,2))
grid <- expand.grid(n=c(20L,50L),p=c(2L,3L),rho=c(0,0.6),KEEP.OUT.ATTRS=FALSE)
grid$scenario <- sprintf("n%02d-p%d-rho%.1f",grid$n,grid$p,grid$rho)
grid$replications <- 4L
budget <- transform(grid,observations=n*replications,coordinates=n*p*replications,
    full_rank_primitives=2L*n*p*replications,rc2_reservation_primitives=8L*n*replications,
    shared_means=replications,method_evaluations=3L*replications)
alloc <- transform(budget,streams=replications,maximum_terminal_event_count=2L*replications,
   fit_calls=0L,realized_units=0L,realized_observations=0L,realized_primitives=0L)
tab(alloc,"SCENARIO_AND_BUDGET.tsv")
stopifnot(sum(alloc$observations)==1120,sum(alloc$coordinates)==2800,
    sum(alloc$full_rank_primitives)==5600,sum(alloc$rc2_reservation_primitives)==8960,
    sum(alloc$shared_means)==32,sum(alloc$method_evaluations)==96)

coordinates <- function(p) {
    m <- which(upper.tri(matrix(0,p,p),diag=TRUE),arr.ind=TRUE)
    m <- m[order(m[,1],m[,2]),,drop=FALSE]
    l <- data.frame(component=c(rep("error",p),rep("error_product",nrow(m)),"loss"),
        a=c(seq_len(p),m[,1],0L),b=c(rep(0L,p),m[,2],0L))
    l$name <- c(paste0("bias.",seq_len(p)),paste0("MSE.",m[,1],".",m[,2]),"risk")
    l
}
# This function accepts already available, aligned numeric estimator matrices.
# It is included for later read-only use. The pilot does not supply data here.
empirical_a2 <- function(estimates,mu,R,unit_ids) {
    stopifnot(identical(names(estimates),method_names),length(unit_ids)==R,!anyDuplicated(unit_ids),
        R>=2L,all(vapply(estimates,function(x)is.matrix(x)&&identical(dim(x),c(R,length(mu)))&&
            identical(rownames(x),unit_ids)&&all(is.finite(x)),logical(1))))
    axes <- coordinates(length(mu))
    columns <- lapply(estimates,function(x) {
        e <- sweep(x,2L,mu)
        q <- vapply(which(axes$component=="error_product"),
            function(k)e[,axes$a[k]]*e[,axes$b[k]],numeric(R))
        cbind(e,q,rowSums(e*e))
    })
    h <- do.call(cbind,columns)
    k <- nrow(axes)
    idx <- k*seq_along(estimates)
    risk <- colMeans(h)[idx]
    # Mean loss can be zero. Its square root is then a point quantity,
    # while its first-order plug-in covariance is withheld.
    J <- rbind(diag(ncol(h)),matrix(0,3L,ncol(h)))
    for(j in seq_along(idx))J[ncol(h)+j,idx[j]] <- if(risk[j]>0)1/(2*sqrt(risk[j]))else NA_real_
    list(point=c(colMeans(h),sqrt(risk)),contribution=h,sample_covariance=cov(h),
        delta_covariance=J%*%cov(h)%*%t(J)/R,ordered_units=unit_ids)
}

# A fixed-input empirical check exercises the implementation without a cohort.
fixture_ids <- c("one","two","three")
fixture_estimate <- rbind(c(0,1),c(2,1),c(1,1))
rownames(fixture_estimate) <- fixture_ids
fixture <- setNames(rep(list(fixture_estimate),3L),method_names)
emp <- empirical_a2(fixture,c(1,1),3L,fixture_ids)
stopifnot(abs(emp$point[[6L]]-2/3)<1e-14,
    abs(emp$delta_covariance[1L,1L]-1/3)<1e-14)
wrong_order <- fixture
rownames(wrong_order[[3L]]) <- rev(fixture_ids)
stopifnot(inherits(tryCatch(empirical_a2(wrong_order,c(1,1),3L,fixture_ids),error=identity),"error"))

moment <- function(dj,dk,C,row,col) {
    a <- row$a; b <- row$b; c <- col$a; d <- col$b
    r <- row$component; s <- col$component
    ij <- function(i,j) C[i,j]
    if (r=="error" && s=="error") return(ij(a,c))
    if (r=="error" && s=="error_product") return(dk[c]*ij(a,d)+dk[d]*ij(a,c))
    if (r=="error_product" && s=="error") return(dj[a]*ij(b,c)+dj[b]*ij(a,c))
    stopifnot(r=="error_product",s=="error_product")
    ij(a,c)*ij(b,d)+ij(a,d)*ij(b,c)+
        dj[a]*dk[c]*ij(b,d)+dj[a]*dk[d]*ij(b,c)+
        dj[b]*dk[c]*ij(a,d)+dj[b]*dk[d]*ij(a,c)
}
reference <- function(s) {
    n <- s$n; p <- s$p; rho <- s$rho; R <- s$replications
    mu <- rep(1,p); Sigma <- (1-rho)*diag(p)+rho*matrix(1,p,p)
    A <- setNames(list(diag(p),0.8*diag(p),diag(c(0.8,rep(1,p-1)))),method_names)
    b <- rep(0,p)
    d <- lapply(A,function(a)as.vector(a%*%mu+b-mu))
    Ex <- lapply(A,function(a)as.vector(a%*%mu+b))
    Cov <- lapply(A,function(a)lapply(A,function(other)a%*%Sigma%*%t(other)/n))
    M <- lapply(seq_along(A),function(j)Cov[[j]][[j]]+tcrossprod(d[[j]]))
    risk <- vapply(M,function(m)sum(diag(m)),numeric(1))
    loss_var <- vapply(seq_along(A),function(j) {
        V <- Cov[[j]][[j]]; a <- d[[j]]
        as.vector(2*sum(diag(V%*%V))+4*crossprod(a,V%*%a))
    },numeric(1))
    ax <- coordinates(p)
    k <- nrow(ax)
    labels <- as.vector(outer(ax$name,method_names,function(x,y)paste(y,x,sep=".")))
    ids <- split(seq_along(labels),rep(seq_along(A),each=k))
    second <- ax$component=="error_product"
    risk_selector <- which(second&ax$a==ax$b)
    hmean <- unlist(lapply(seq_along(A),function(j)c(d[[j]],
        M[[j]][cbind(ax$a[second],ax$b[second])],risk[j])),use.names=FALSE)
    C <- matrix(0,3L*k,3L*k,dimnames=list(labels,labels))
    for (j in seq_along(A)) for (l in seq_along(A)) {
        z <- matrix(0,k,k)
        for (i in seq_len(k-1L)) for (v in seq_len(k-1L))
            z[i,v] <- moment(d[[j]],d[[l]],Cov[[j]][[l]],ax[i,],ax[v,])
        z[k,] <- colSums(z[risk_selector,,drop=FALSE])
        z[,k] <- rowSums(z[,risk_selector,drop=FALSE])
        C[ids[[j]],ids[[l]]] <- z
    }
    loss_ids <- k*seq_along(A)
    stopifnot(max(abs(diag(C)[loss_ids]-loss_var))<1e-13)
    for(j in seq_along(A)) for(l in seq_along(A)) {
        u <- Cov[[j]][[l]]
        cross_loss <- 2*sum(u*u)+4*as.vector(crossprod(d[[j]],u%*%d[[l]]))
        stopifnot(abs(C[loss_ids[j],loss_ids[l]]-cross_loss)<1e-13)
    }

    # Three-node standard Normal quadrature tensor product is polynomial-exact
    # through degree five in each independent coordinate. H and HH' require at most four.
    nodes <- c(-sqrt(3),0,sqrt(3))
    weights <- c(1/6,2/3,1/6)
    tensor <- as.matrix(expand.grid(rep(list(seq_along(nodes)),p)))
    Z <- matrix(nodes[tensor],nrow(tensor),p)
    w <- apply(matrix(weights[tensor],nrow(tensor),p),1L,prod)
    sample_mean <- sweep(Z%*%chol(Sigma/n),2L,mu,"+")
    H <- do.call(cbind,lapply(A,function(a){
        e <- sweep(sample_mean%*%t(a),2L,mu)
        cbind(e,vapply(which(second),function(i)e[,ax$a[i]]*e[,ax$b[i]],numeric(nrow(Z))),rowSums(e*e))
    }))
    hn <- colSums(H*w)
    Hc <- sweep(H,2L,hn)
    stopifnot(max(abs(hmean-hn))<2e-13,max(abs(C-crossprod(Hc,Hc*w)))<2e-13,
        max(abs(C-t(C)))<2e-13,min(eigen(C,symmetric=TRUE,only.values=TRUE)$values)>-1e-12)
    J <- rbind(diag(3L*k),matrix(0,3L,3L*k))
    for (j in seq_along(A)) J[3L*k+j,loss_ids[j]] <- 1/(2*sqrt(risk[j]))
    results <- c(labels,paste0(method_names,".RMSE"))
    point <- setNames(c(hmean,sqrt(risk)),results)
    Vmc <- J%*%C%*%t(J)/R
    dimnames(Vmc) <- list(results,results)
    estimate_rows <- do.call(rbind,lapply(seq_along(A),function(j)
        data.frame(scenario=s$scenario,method=method_names[j],coord=seq_len(p),
            expected_estimator=Ex[[j]],truth=mu,bias=d[[j]])))
    matrix_rows <- do.call(rbind,lapply(seq_along(A),function(j)do.call(rbind,lapply(seq_along(A),function(l) {
        xy <- expand.grid(row=seq_len(p),column=seq_len(p))
        data.frame(scenario=s$scenario,left=method_names[j],right=method_names[l],xy,
            cross_estimator_covariance=as.vector(Cov[[j]][[l]]),
            method_MSE_matrix=if(j==l)as.vector(M[[j]])else NA_real_)
    }))))
    performance <- data.frame(scenario=s$scenario,method=method_names,risk,multivariate_RMSE=sqrt(risk),
        loss_variance=loss_var,MCSE_risk=sqrt(loss_var/R),MCSE_RMSE_delta=sqrt(loss_var/R)/(2*sqrt(risk)))
    joint <- data.frame(scenario=s$scenario,expand.grid(row=results,column=results),
        covariance_R4=as.vector(Vmc),status="theoretical_exact_linear_or_first_order_RMSE")
    pairs <- do.call(rbind,lapply(names(pair_index),function(name) {
        idx <- pair_index[[name]]
        suffix <- c(ax$name,"RMSE")
        left <- paste(method_names[idx[1L]],suffix,sep=".")
        right <- paste(method_names[idx[2L]],suffix,sep=".")
        rel <- sapply(seq_along(suffix),function(i){
            u <- left[i]; v <- right[i]
            Vmc[u,u]+Vmc[v,v]-2*Vmc[u,v]
        })
        stopifnot(min(rel)>-1e-13)
        data.frame(scenario=s$scenario,pair=name,quantity=suffix,contrast=as.numeric(point[left]-point[right]),
            MCSE=sqrt(pmax(0,rel)),method=ifelse(suffix=="RMSE","first_order_delta","exact_ideal_fixed_iid"))
    }))
    list(estimates=estimate_rows,matrix=matrix_rows,performance=performance,joint=joint,pairs=pairs,
      exact_moment_covariance=C,jacobian=J,axes=ax,point=point,covariance_R4=Vmc)
}
all <- lapply(seq_len(nrow(grid)),function(i)reference(grid[i,]))
tab(do.call(rbind,lapply(all,`[[`,"estimates")),"POPULATION_COORDINATES.tsv")
tab(do.call(rbind,lapply(all,`[[`,"matrix")),"POPULATION_MATRICES.tsv")
tab(do.call(rbind,lapply(all,`[[`,"performance")),"POPULATION_RISK.tsv")
tab(do.call(rbind,lapply(all,`[[`,"joint")),"JOINT_MC_REFERENCE_R4.tsv")
tab(do.call(rbind,lapply(all,`[[`,"pairs")),"PAIRED_MC_REFERENCE_R4.tsv")
saveRDS(all,file.path(out,"THEORETICAL_REFERENCES.rds"))
cat("PASS: closed forms and deterministic Gaussian quadrature agree on all 8 scenarios.\n")
cat("PASS: full joint blocks, paired contrasts, scalar-risk MCSE and RMSE delta references.\n")
cat("Registered math budgets: 32 units, 1120 vectors, 2800 coordinates, 5600 actual transitions at full rank.\n")
cat("The current RC2 per-observation sampler max would reserve 8960 transitions. No RNG was called.\n")
