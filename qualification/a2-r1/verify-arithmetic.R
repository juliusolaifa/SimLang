source(file.path(commandArgs(TRUE)[[1L]],"qualification/a2-r1/helpers.R"))
for(n in c("sl_rc2_unit_local","sl_5b_open","sl_5b_step","sl_rc2_fit_from_state_local"))
    suppressMessages(trace(n,where=ns,print=FALSE,tracer=quote(stop("unapproved dispatch or primitive"))))
for(q in 1:3){
    r <- eval_native(sprintf("identity(%d)",q))
    check(r$status=="Available"&&identical(f("sl_c4_shape")(r$outcome$type),rep(q,2L)))
    check(identical(value(r),as.double(t(diag(q))))&&all(unlist(r$element_exactness)))
    ids <- Filter(function(a)identical(a$event,"invoke"),r$trace)
    check(length(ids)==1L&&identical(ids[[1L]]$details$key$revision,"r1"))
}
t <- f("sl_c_type")("PositiveInteger")
v <- f("sl_b_scalar")("3")
env <- list(p=f("sl_c_binding")(t,authorized=TRUE))
values <- list(p=f("sl_e4_input")(f("sl_a4_realize")(t,list("3"),"literal","p"),t))
dims <- list(p=f("sl_b_dim_binding")("PositiveInteger",v,TRUE))
check(identical(value(eval_native("identity(p)[:, 1]",env,values,dims)),c(1,0,0)))
check(identical(value(eval_native("identity(p) @ (1 + zero(p))",env,values,dims)),rep(1,3)))
check(eval_native("identity(p)",env,values)$status!="Available")
check(eval_native("identity(p)",env,list(),dims)$status!="Available")
env$p$authorized <- FALSE
check(eval_native("identity(p)",env,values,dims)$status!="Available")
for(expr in c("identity(0)","identity(-1)","identity(1.5)","identity(65)","identity(2147483648)",
    "identity(2) @ zero(3)"))check(eval_native(expr)$status!="Available",expr)
check(identical(value(eval_native("transpose(identity(3))[:, 2]")),c(0,1,0)))
manifest <- f("sl_rc1_registry_local")(TRUE)
check(sum(vapply(manifest,function(r)identical(r$signature$id,"identity")&&
    r$common_probability_expression,logical(1)))==1L)

law <- function(A){
    q <- nrow(A)
    deparse_row <- function(x)paste0("[",paste(x,collapse=", "),"]")
    eval_native(paste0("MVNormal(vector(",deparse_row(rep(1,q)),"), matrix([",
        paste(apply(A,1L,deparse_row),collapse=", "),"]))"))
}
factor_check <- function(A,r,rank){
    check(r$status=="Available",diagnostic(r))
    d <- r$outcome$payload$rc2
    check(d$factor$rank==rank&&d$steps==2L*rank)
    F <- matrix(vapply(d$factor$factor_bits,f("sl_a4_unhex"),numeric(1)),nrow=nrow(A),ncol=rank,byrow=TRUE)
    near(tcrossprod(F),A)
    if(rank==nrow(A))near(F,t(chol(A)))
    near(f("sl_a4_unhex")(d$factor$residual_bits),max(abs(tcrossprod(F)-A)))
}
for(q in 2:3)for(rho in c(0,0.5,0.6)){
    A <- matrix(rho,q,q)
    diag(A) <- 1
    r <- law(A)
    factor_check(A,r,q)
    evidence <- r$outcome$payload$rc2$factor$source_certificate
    if(rho==0.6){
        check(identical(as.double(unlist(evidence$source_grid)),1000000*as.double(t(A)))&&
            evidence$strict_pd_margin_numerator>q*evidence$entry_error_numerator)
        check(identical(as.integer(unlist(evidence$shape)),c(q,q)))
    }else check(is.null(evidence))
}
A <- matrix(c(1,0.6,0.2,0.6,1,0.4,0.2,0.4,1),3)
factor_check(A,law(A),3L)
factor_check(matrix(1,2,2),law(matrix(1,2,2)),1L)
factor_check(matrix(0,2,2),law(matrix(0,2,2)),0L)
check(diagnostic(law(matrix(c(1,1.25,1.25,1),2)))=="COVARIANCE_NOT_PSD")
check(diagnostic(law(matrix(c(1,0.5,0.25,1),2)))=="COVARIANCE_NOT_PSD")
check(diagnostic(law(matrix(c(1,0.999999,0.999999,1),2)))=="COVARIANCE_MEMBERSHIP_UNRESOLVED")
check(diagnostic(law(diag(5)))=="COVARIANCE_RESOURCE")
check(f("sl_rc2_covariance_local")(diag(2),FALSE,1e6*matrix(c(1,.6,.6,1),2))$code==
    "COVARIANCE_PROJECTION_UNRESOLVED")
sample <- law(diag(2))$outcome
batch_type <- f("sl_c_type")("Real",lapply(c(2L,2L),f("sl_c_dim")))
stream <- list(type=batch_type,count=2L,law="MVNormal",
    record=list(request=list(budget=7L)))
refuse(f("sl_rc2_sample_local")(sample,batch_type,2L,NULL,stream,"short"),"RC2_SAMPLE_BUDGET")
corrupt <- sample
corrupt$payload$rc2$factor$rank <- 3L
refuse(f("sl_rc2_sample_local")(corrupt,batch_type,2L,NULL,stream,"rank"),"RC2_SAMPLE_SHAPE")
refuse(f("sl_rc2_sample_local")(sample,batch_type,1L,NULL,stream,"count"),"RC2_SAMPLE_SHAPE")

# Supplied deterministic rows are independent references for finite
# arithmetic and never create a scientific model witness or admitted port.
models <- setNames(rep(TRUE,4L),c("fixed_iid_outer","finite_second_moment","population_regular","reference_compatible"))
for(q in 2:4){
    E <- outer(c(-1,0,2,3),seq_len(q),function(x,i)x*i-1)
    E[,q] <- E[,q]+c(0,2,-1,1)
    D <- E/2
    keys <- paste0("unit-",1:4)
    axes <- as.character(seq_len(q))
    idx <- which(upper.tri(diag(q),diag=TRUE),arr.ind=TRUE)
    idx <- idx[order(idx[,1],idx[,2]),,drop=FALSE]
    for(metric in c("vector_bias","vector_mse","vector_rmse")){
        layout <- f("sl_rc3_vector_metric_layout_local")(metric,axes)
        contributions <- lapply(seq_len(4L),function(i)f("sl_rc3_vector_contribution_local")(layout,E[i,]))
        values <- unname(lapply(asplit(do.call(rbind,contributions),2L),as.double))
        expected <- switch(metric,vector_bias=E,vector_mse=E[,idx[,1]]*E[,idx[,2]],vector_rmse=matrix(rowSums(E^2)))
        near(do.call(cbind,values),expected)
        r <- f("sl_c4_regular_delta")(values,keys,keys,layout$columns,layout$columns,4L,layout$transform,models)
        derivative <- if(metric=="vector_rmse")1/(2*sqrt(mean(expected)))else 1
        near(r$mcse,derivative*sqrt(diag(stats::cov(expected))/4))
        near(outer(r$covariance$scale,r$covariance$scale)*r$covariance$normalized,
            derivative^2*stats::cov(expected)/4)
    }
    joint <- cbind(E,E[,idx[,1]]*E[,idx[,2]],rowSums(E^2))
    labs <- paste0("column-",seq_len(ncol(joint)))
    supplied <- unname(lapply(asplit(joint,2L),as.double))
    moments <- f("sl_c4_joint_moments")(supplied,keys,keys,labs,labs,4L)
    check(moments$status=="MomentsAvailable")
    k <- rep(1,ncol(joint))
    k[[length(k)]] <- 1/(2*sqrt(mean(joint[,ncol(joint)])))
    independent <- outer(k,k)*stats::cov(joint)/4
    normalized <- f("sl_c4_delta_covariance")(diag(length(k)),moments$normalized_covariance,4L)
    near(outer(moments$scale*k,moments$scale*k)*normalized,independent)
    refuse(f("sl_c4_joint_moments")(supplied,rev(keys),keys,labs,labs,4L),"CONTRIBUTION_ALIGNMENT")
    refuse(f("sl_c4_joint_moments")(supplied,rep(keys[[1L]],4),keys,labs,labs,4L),"CONTRIBUTION_ALIGNMENT")
    refuse(f("sl_c4_joint_moments")(supplied,keys,keys,rev(labs),labs,4L),"CONTRIBUTION_ALIGNMENT")
    layout <- f("sl_rc3_vector_metric_layout_local")("vector_bias",axes)
    paired <- unname(lapply(asplit(D-E,2L),as.double))
    r <- f("sl_c4_regular_delta")(paired,keys,keys,axes,axes,4L,"identity",models)
    near(r$point,colMeans(D-E))
    near(r$mcse,sqrt(diag(stats::cov(D-E))/4))
    constant <- lapply(paired,function(p)rep(p[[1L]],4))
    r <- f("sl_c4_regular_delta")(constant,keys,keys,axes,axes,4L,"identity",models)
    check(all(r$mcse==0)&&!r$population_zero_variance_established)
    absent <- paired
    absent[[1L]][[1L]] <- NA_real_
    check(f("sl_c4_regular_delta")(absent,keys,keys,axes,axes,4L,"identity",models)$status!="ConditionalNumericalPreviewAvailable")
    check(f("sl_c4_regular_delta")(list(rep(0,4)),keys,keys,"risk","risk",4L,
        "sqrt_expectation",models)$status=="NonregularObservedZeroRisk")
    slim <- models
    slim[["finite_second_moment"]] <- FALSE
    check(f("sl_c4_regular_delta")(paired,keys,keys,axes,axes,4L,"identity",slim)$reason=="model_premises_unestablished")
    square <- f("sl_rc3_vector_metric_layout_local")("vector_mse",axes)
    check(is.null(f("sl_rc3_vector_contribution_local")(square,rep(1e200,q))))
    check(is.null(f("sl_rc3_vector_contribution_local")(square,rep(1e-200,q))))
}
huge <- list(c(-1e300,1e300,-1e300,1e300))
physical <- f("sl_c4_joint_moments")(huge,paste0("u",1:4),paste0("u",1:4),"large","large",4L)
check(physical$status=="MomentsAvailable"&&physical$physical_unrepresentable[1L,1L]&&
    is.finite(physical$normalized_covariance[1L,1L]))
done("Q1 Q2 Q4 Q5 supplied arithmetic")
