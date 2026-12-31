# Base R reference tables. No stochastic observations or fitting calls.
args <- commandArgs(TRUE)
out <- normalizePath(args[[1L]],mustWork=TRUE)
tab <- function(x,name)write.table(x,file.path(out,name),sep="\t",row.names=FALSE,quote=FALSE)
grid <- expand.grid(n=c(20L,40L),beta1=c(0,0.5),model=c("Gaussian","Poisson"),
    KEEP.OUT.ATTRS=FALSE,stringsAsFactors=FALSE)
grid$beta0 <- 0.5
grid$replications <- 4L
grid$rows_per_covariate <- grid$n%/%2L
grid$planned_responses <- grid$n*grid$replications
grid$planned_method_evaluations <- 2L*grid$replications
grid$anticipated_primitive_transitions <- ifelse(grid$model=="Gaussian",2L,1L)*grid$planned_responses
stopifnot(nrow(grid)==8L,sum(grid$replications)==32L,sum(grid$planned_responses)==960L,
    sum(grid$planned_method_evaluations)==64L,sum(grid$anticipated_primitive_transitions)==1440L)
tab(grid,"FROZEN_SCENARIOS_AND_BUDGET.tsv")
gaussian <- list()
poisson <- list()
for(i in seq_len(nrow(grid))){
    g <- grid[i,]
    n <- g$n
    b <- g$beta1
    if(g$model=="Gaussian"){
        D <- diag(c(1,0))
        VF <- diag(2)/n
        VR <- D%*%VF%*%D
        C <- VF%*%D
        delta <- VF+VR-C-t(C)
        check <- (diag(2)-D)%*%VF%*%(diag(2)-D)
        stopifnot(identical(delta,check))
        for(which in c("Full","Restricted")){
            is_full <- which=="Full"
            bias <- c(0,if(is_full)0 else -b)
            V <- if(is_full)VF else VR
            M <- V+tcrossprod(bias)
            vloss <- 2*sum(V*V)+4*as.double(crossprod(bias,V%*%bias))
            z <- expand.grid(row=c("intercept","slope"),column=c("intercept","slope"),
                KEEP.OUT.ATTRS=FALSE,stringsAsFactors=FALSE)
            gaussian[[length(gaussian)+1L]] <- data.frame(n,beta1=b,method=which,z,
                expected_estimator=c(0.5,if(is_full)b else 0)[match(z$row,c("intercept","slope"))],
                bias=bias[match(z$row,c("intercept","slope"))],covariance=as.double(V),mse=as.double(M),
                covariance_full_restricted=as.double(C),covariance_full_minus_restricted=as.double(delta),
                paired_bias=c(0,b)[match(z$row,c("intercept","slope"))],
                expected_quadratic_loss=sum(diag(M)),population_rmse=sqrt(sum(diag(M))),
                variance_quadratic_loss=vloss,rmse_delta_mcse=sqrt(vloss/4)/(2*sqrt(sum(diag(M)))),
                restricted_residual_chisq_noncentrality=n*b*b)
        }
    }else{
        lm <- exp(0.5-b);lp <- exp(0.5+b)
        ml <- (n/2)*lm;mp <- (n/2)*lp
        zero_minus <- exp(-ml);zero_plus <- exp(-mp)
        p_bad <- zero_minus+zero_plus-zero_minus*zero_plus
        restricted <- log((lm+lp)/2)
        stopifnot(abs(restricted-(0.5+log(cosh(b))))<=1e-15,p_bad>0)
        X <- cbind(1,c(-1,1))
        oracle <- solve(crossprod(X,X*c(ml,mp)))
        expect <- matrix(c(1/ml+1/mp,1/mp-1/ml,1/mp-1/ml,1/ml+1/mp),2,2)/4
        stopifnot(max(abs(oracle-expect))<=1e-15)
        poisson[[length(poisson)+1L]] <- data.frame(n,beta1=b,lambda_minus=lm,lambda_plus=lp,
            mean_group_total_minus=ml,mean_group_total_plus=mp,restricted_pseudo_true_intercept=restricted,
            no_finite_full_mle_probability=p_bad,no_finite_restricted_mle_probability=exp(-ml-mp),
            asymptotic_full_variance_intercept=oracle[1,1],asymptotic_full_variance_slope=oracle[2,2],
            asymptotic_full_covariance_intercept_slope=oracle[1,2],
            asymptotic_restricted_intercept_variance=1/(ml+mp))
    }
}
tab(do.call(rbind,gaussian),"GAUSSIAN_EXACT_REFERENCES.tsv")
tab(do.call(rbind,poisson),"POISSON_GENERATING_AND_INFORMATION_REFERENCES.tsv")
cat("A3 analytic references PASS. Eight scenarios, zero observations and zero statistical fits.\n")
