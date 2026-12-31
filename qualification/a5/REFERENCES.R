# Independent base-R arithmetic for the ideal A5 model. No RNG or optimizer.
a5_reference_grid <- function(out) {
    grid <- expand.grid(n=c(5L,10L),beta=c(-2,-1),tau=c(0.5,1),KEEP.OUT.ATTRS=FALSE)
    stirling <- rbind(c(1,0,0,0),c(1,1,0,0),c(1,3,1,0),c(1,7,6,1))
    expectation <- function(p,m)sum(p*m[seq_along(p)])
    product <- function(p,q){
        y <- numeric(length(p)+length(q)-1L)
        for(i in seq_along(p)){
            j <- i+seq_along(q)-1L
            y[j] <- y[j]+p[[i]]*q
        }
        y
    }
    covariance <- function(p,q,m)expectation(product(p,q),m)-expectation(p,m)*expectation(q,m)
    quadrature_checks <- 0L
    moments <- vector("list",nrow(grid))
    tables <- vector("list",nrow(grid))
    joint <- vector("list",nrow(grid))
    for(i in seq_len(nrow(grid))){
        g <- as.list(grid[i,])
        n <- g[["n"]]
        beta <- g[["beta"]]
        tau <- g[["tau"]]
        k <- 1:4
        lambda_m <- exp(k*beta+k^2*tau^2/2)
        m <- c(1,vapply(k,function(j)sum(stirling[j,]*n^(k-j)*lambda_m),numeric(1)))
        mu <- m[[2L]]
        v_lambda <- mu^2*expm1(tau^2)
        vx <- mu/n+v_lambda
        stopifnot(isTRUE(all.equal(m[[3L]]-mu^2,vx,tolerance=2e-13)))
        integrand <- function(z)exp(-n*exp(beta+tau*z)+dnorm(z,log=TRUE))
        integrate_piece <- function(a,b)integrate(integrand,a,b,rel.tol=1e-12,abs.tol=1e-13,subdivisions=400L)
        q <- integrate_piece(-12,12)
        pieces <- lapply(seq(-12,9,3),function(x)integrate_piece(x,x+3))
        split <- sum(vapply(pieces,function(x)x[["value"]],numeric(1)))
        tail <- 2*pnorm(-12)
        p0 <- q[["value"]]
        stopifnot(q[["message"]]=="OK",all(vapply(pieces,function(x)x[["message"]]=="OK",logical(1))),
            p0>0,p0<1,abs(p0-split)<3e-13,tail<4e-33)
        quadrature_checks <- quadrature_checks+1L
        success <- 1-p0
        ms <- c(1,m[-1L]/success)
        em <- c(-mu,1)
        es <- c(-mu,0.8)
        lm <- product(em,em)
        ls <- product(es,es)
        r <- c(expectation(lm,m),expectation(ls,m))
        stopifnot(isTRUE(all.equal(r,c(vx,0.8^2*vx+0.2^2*mu^2),tolerance=2e-13)),
            isTRUE(all.equal(expectation(lm,ms),(vx-mu^2*p0)/success,tolerance=2e-13)))
        moments[[i]] <- data.frame(g,
            marginal_mean=mu,marginal_response_variance=mu+v_lambda,
            within_replication_distinct_response_covariance=v_lambda,mean_variance=vx,
            latent_rate_second_moment=lambda_m[[2L]],latent_rate_third_moment=lambda_m[[3L]],
            latent_rate_fourth_moment=lambda_m[[4L]],mean_second_raw=m[[3L]],mean_third_raw=m[[4L]],
            mean_fourth_raw=m[[5L]],prob_all_zero=p0,prob_success=success,
            prob_four_success=success^4,prob_four_fail=p0^4,quadrature_reported_abs_error=q[["abs.error"]],
            quadrature_split_difference=abs(p0-split),gaussian_tail_upper_bound=tail)
        tables[[i]] <- rbind(
            data.frame(g,cohort="eligible",method=c("Mean","Shrink","LogExp"),
                status=c("Defined","Defined","UndefinedOnPositiveProbabilityEvent"),
                bias=c(expectation(em,m),expectation(es,m),NA_real_),
                mse=c(r,NA_real_),rmse=c(sqrt(r),NA_real_),failure_rate=c(0,0,p0)),
            data.frame(g,cohort="LogExp_success",method=c("Mean","Shrink","LogExp"),
                status="Defined",bias=c(expectation(em,ms),expectation(es,ms),expectation(em,ms)),
                mse=c(expectation(lm,ms),expectation(ls,ms),expectation(lm,ms)),
                rmse=sqrt(c(expectation(lm,ms),expectation(ls,ms),expectation(lm,ms))),failure_rate=NA_real_))
        # The conditioned summary has no separate failure-rate target.
        independent_table <- function(cohort,polynomials,raw,probability){
            result <- expand.grid(left=names(polynomials),right=names(polynomials),
                KEEP.OUT.ATTRS=FALSE,stringsAsFactors=FALSE)
            cov <- vapply(seq_len(nrow(result)),function(j)
                covariance(polynomials[[result[["left"]][[j]]]],polynomials[[result[["right"]][[j]]]],raw),numeric(1))
            data.frame(g,cohort,result,per_record_covariance=cov,
                asymptotic_covariance_with_four_outer_replicates=cov/(4*probability))
        }
        ordinary <- list(mean_error=em,shrink_error=es,mean_squared_error=lm,shrink_squared_error=ls,
            bias_contrast=em-es,loss_contrast=lm-ls,
            mean_rmse_influence=(lm-c(r[[1L]],0,0))/(2*sqrt(r[[1L]])),
            shrink_rmse_influence=(ls-c(r[[2L]],0,0))/(2*sqrt(r[[2L]])))
        conditional <- list(mean_error=em,shrink_error=es,log_exp_error=em,mean_squared_error=lm,
            shrink_squared_error=ls,log_exp_squared_error=lm,log_exp_minus_mean=c(0,0),
            log_exp_minus_shrink=em-es)
        x <- independent_table("eligible",ordinary,m,1)
        # On S=0 each ordinary polynomial is its constant term.
        cross <- vapply(ordinary,function(p)p0*(p[[1L]]-expectation(p,m)),numeric(1))
        y <- data.frame(g,cohort="eligible",left=names(cross),right="log_exp_failure_indicator",
            per_record_covariance=unname(cross),asymptotic_covariance_with_four_outer_replicates=unname(cross)/4)
        z <- data.frame(g,cohort="eligible",left="log_exp_failure_indicator",right="log_exp_failure_indicator",
            per_record_covariance=p0*success,asymptotic_covariance_with_four_outer_replicates=p0*success/4)
        joint[[i]] <- rbind(x,y,z,independent_table("LogExp_success",conditional,ms,success))
        stopifnot(covariance(c(0,0),c(0,0),ms)==0,
            isTRUE(all.equal(covariance(em-es,em-es,m),0.2^2*vx,tolerance=2e-13)))
    }
    write <- function(x,name)write.table(do.call(rbind,x),file.path(out,name),sep="\t",row.names=FALSE,quote=FALSE,na="")
    write(moments,"ideal-moments-and-zero-probability.tsv")
    write(tables,"ideal-performance.tsv")
    write(joint,"ideal-joint-and-paired-moments.tsv")
    cat("Independent ideal-model references complete for",quadrature_checks,"scenarios. Zero sampling or fitting.\n")
}
