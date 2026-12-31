# Book II Ch. 9 and Book III I4: exact domain evidence precedes factorization.
sl_rc2_withheld <- function(code) list(status="Unavailable",code=code)
sl_rc2_invalid <- function(code) list(status="Diagnostic",code=code)
sl_rc2_value <- function(value,algorithm,...) {
    if(any(!is.finite(value)))return(sl_rc2_withheld("NONFINITE_REPRESENTATION"))
    list(status="Available",value=value,algorithm=algorithm,...)
}

sl_rc2_covariance_local <- function(A,exact=TRUE,source=NULL) {
    if(!is.matrix(A)||!is.numeric(A)||nrow(A)!=ncol(A)||any(!is.finite(A)))
        return(sl_rc2_invalid("COVARIANCE_SHAPE"))
    n<-nrow(A)
    if(n<1L||n>4L)return(sl_rc2_withheld("COVARIANCE_RESOURCE"))
    certificate<-if(!is.null(source)&&!isTRUE(exact))sl_rc2_strict_pd_local(source,A)else NULL
    if(!is.null(certificate$status))return(certificate)
    if(is.null(certificate)&&!isTRUE(exact))return(sl_rc2_withheld("COVARIANCE_MEMBERSHIP_UNRESOLVED"))
    if(any(A!=t(A))||any(diag(A)<0))return(sl_rc2_invalid("COVARIANCE_NOT_PSD"))
    grid<-NULL
    if(is.null(certificate))for(s in 0:16){
        Z<-A*2^s
        if(any(abs(Z)>512))break
        if(all(Z==trunc(Z))){grid<-Z;break}
    }
    if(is.null(certificate)&&is.null(grid))return(sl_rc2_withheld("COVARIANCE_MEMBERSHIP_UNRESOLVED"))
    pivots<-integer()
    if(is.null(certificate))for(k in seq_len(n))for(ix in utils::combn(n,k,simplify=FALSE)){
        d<-sl_b_det(grid[ix,ix,drop=FALSE])
        if(d<0)return(sl_rc2_invalid("COVARIANCE_NOT_PSD"))
        if(d>0&&length(pivots)<k)pivots<-ix
    }
    if(!is.null(certificate))pivots<-seq_len(n)
    rank<-length(pivots)
    # The exact proof selects the independent principal block. Factor
    # that block directly, with no threshold-based rank change.
    if(!rank)L<-matrix(numeric(),n,0L)else{
        C<-A[pivots,pivots,drop=FALSE]
        L<-tryCatch({
            condition<-rcond(C,norm="O")
            if(!is.finite(condition)||condition<2^-30)NULL else
                t(forwardsolve(t(chol(C)),A[pivots,,drop=FALSE]))
        },error=function(e)NULL)
        if(is.null(L))return(sl_rc2_withheld("COVARIANCE_FACTOR_UNRESOLVED"))
    }
    residual<-max(abs(tcrossprod(L)-A))
    bound<-256*.Machine$double.eps*max(abs(A))
    if(!is.finite(residual)||residual>bound)return(sl_rc2_withheld("COVARIANCE_FACTOR_RESIDUAL"))
    algorithm<-if(is.null(certificate))"exact-grid-principal-minors-pivot-cholesky-r1"else
        "source-decimal-strict-pd-pivot-cholesky-r1"
    result<-sl_rc2_value(L,algorithm,
        rank=rank,pivots=pivots,grid_exponent=if(is.null(certificate))s else NULL,residual=residual,residual_limit=bound)
    if(!is.null(certificate))result$certificate<-certificate
    result
}

sl_rc2_linear_local <- function(A,operation,b=NULL) {
    if(!is.matrix(A)||!is.numeric(A)||nrow(A)!=ncol(A)||any(!is.finite(A)))
        return(sl_rc2_invalid("MATRIX_SHAPE"))
    if(nrow(A)<1L||nrow(A)>16L||any(abs(A)>1e12))
        return(sl_rc2_withheld("LINEAR_RESOURCE"))
    if(!operation%in%c("det","inverse","solve"))return(sl_rc2_invalid("LINEAR_OPERATION"))
    if(operation=="solve"&&(!is.numeric(b)||!is.null(dim(b))||length(b)!=nrow(A)||any(!is.finite(b))))
        return(sl_rc2_invalid("LINEAR_RHS"))
    if(!is.null(b)&&any(abs(b)>1e12))return(sl_rc2_withheld("LINEAR_RESOURCE"))
    if(operation=="det"){
        v<-tryCatch(det(A),error=function(e)NA_real_)
        if(v==0&&isTRUE(rcond(A)>0))return(sl_rc2_withheld("NONZERO_UNDERFLOW"))
        return(sl_rc2_value(v,"R-LAPACK-LU-determinant-r1"))
    }
    r<-tryCatch(rcond(A,norm="O"),error=function(e)NA_real_)
    if(!is.finite(r)||r<2^-30)return(sl_rc2_withheld("UNRESOLVED_NONSINGULARITY"))
    z<-tryCatch(if(operation=="inverse")solve(A)else solve(A,b),error=function(e)NULL)
    if(is.null(z)||any(!is.finite(z)))return(sl_rc2_withheld("LINEAR_BACKEND"))
    rhs<-if(operation=="inverse")diag(nrow(A))else b
    residual<-max(abs(A%*%z-rhs))
    bound<-256*.Machine$double.eps*(max(abs(rhs))+norm(A,"I")*max(abs(z)))
    if(!is.finite(residual)||!is.finite(bound)||residual>bound)
        return(sl_rc2_withheld("LINEAR_RESIDUAL"))
    sl_rc2_value(z,"R-LAPACK-general-solve-r1",rcond=r,residual=residual,residual_limit=bound)
}

sl_rc2_variance_local <- function(x) {
    if(!is.double(x)||!is.null(attributes(x))||any(!is.finite(x))||length(x)<2L)
        return(sl_rc2_invalid("SAMPLE_VARIANCE_DOMAIN"))
    if(length(x)>4096L)return(sl_rc2_withheld("REDUCTION_RESOURCE"))
    s<-sl_w1c_sd_kernel(x)
    if(!is.null(s$code))return(sl_rc2_withheld(s$code))
    v<-s$value*s$value
    if(v==0&&!s$constant)return(sl_rc2_withheld("NONZERO_UNDERFLOW"))
    sl_rc2_value(v,"scaled-two-pass-sample-variance-r1",exact_constant=s$constant)
}
