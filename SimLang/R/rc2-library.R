# The realization view refers to the existing mathematical law signatures.
sl_rc2_sampler_profiles <- function(rows=FALSE) {
    algorithms<-c(Normal="normal-box-muller-represented-v1",Bernoulli="bernoulli-represented-grid-v1",
        PointMass="scalar-point-mass-represented-v1",StudentT="student-inverse-cdf-v1",
        MVNormal="factor-mvnormal-box-muller-v1",Binomial="binomial-inverse-cdf-v1",
        Poisson="poisson-inverse-cdf-v1",Uniform="affine-uniform-v1",
        Exponential="exponential-log1p-inverse-v1")
    if(rows)algorithms<-c(algorithms,IndependentNormal="ordered-normal-rows-v1",
        IndependentPoisson="ordered-poisson-rows-v1",IndependentRows="ordered-selected-rows-v1")
    bound<-c(2L,1L,0L,1L,8L,1L,1L,1L,1L,2L,1L,2L)
    catalog<-if(rows)sl_rc2_catalog_local()else sl_c_catalog()
    setNames(lapply(seq_along(algorithms),function(i){
        law<-names(algorithms)[[i]]
        sig<-sl_c_lookup(catalog,"call",law)
        list(key=sl_key("operation",sl_i3_path(sig$form,sig$id),sig$revision),
            algorithm=algorithms[[i]],bound_per_sample=bound[[i]],
            scope="RC2 represented law",scientific_admission=FALSE,dispatch_authorized=FALSE)
    }),names(algorithms))
}

sl_rc2_parameter_evidence_local <- function(s,rs,covariance_source=NULL) {
    if(s$id %in% sl_row_law_names)return(sl_row_parameter_local(s,rs))
    p<-lapply(rs,function(r)sl_c4_values(r$outcome))
    ev<-lapply(rs,function(r)list(operands=r$outcome$payload$items,exact=r$element_exactness,
        scope=if(sl_d4_exact(r))"exact_on_represented_inputs"else"approximate_no_general_error_bound"))
    for(n in names(rs)){
        j<-match(n,unlist(s$parameters,use.names=FALSE))
        r<-rs[[n]]
        d<-s$domains[[j]]
        x<-p[[n]]
        exact<-sl_d4_exact(r)
        y<-r$outcome$payload$items[[1L]]
        if(d%in%sl_b_domains && length(x)==1L && !is.null(y$source) &&
            sl_b_scalar_check(d,sl_b_scalar(y$source))$status=="violated")
            return(sl_rc2_invalid("MATHEMATICAL_DOMAIN"))
        if(d%in%c("Natural","Integer","PositiveInteger")&&!exact)return(sl_rc2_withheld("EXACT_PARAMETER_REQUIRED"))
        if(d=="RealVector"&&identical(r$outcome$type$kind,"array"))next
        if(d=="PSDMatrix")next
        if(d=="AdmittedCarrier"){
            t<-r$outcome$type
            vector<-identical(t$kind,"array")&&identical(t$domain,"Real")&&
                length(t$dimensions)==1L&&length(x)%in%1:64&&exact
            if(!sl_c_scalar_numeric(t)&&!vector)return(sl_rc2_withheld("POINT_MASS_CARRIER"))
            next
        }
        if(length(x)!=1L||!sl_a4_native_domain(d,x))return(
            if(!exact)sl_rc2_withheld("PARAMETER_BOUNDARY_UNRESOLVED")else sl_rc2_invalid("MATHEMATICAL_DOMAIN"))
        if(!exact&&d!="Real"){
            if((d=="Probability"&&x%in%c(0,1))||(d=="NonnegativeReal"&&x==0))
                return(sl_rc2_withheld("PARAMETER_BOUNDARY_UNRESOLVED"))
            # A literal domain proof survives rounding in the represented
            # interior. Unknown approximations cannot prove source membership.
            if(is.null(y$source)&&!sl_c_implies(r$outcome$type$domain,d))
                return(sl_rc2_withheld("PARAMETER_DOMAIN_UNRESOLVED"))
            if(!is.null(y$source)&&sl_b_scalar_check(d,sl_b_scalar(y$source))$status!="satisfied")
                return(sl_rc2_invalid("MATHEMATICAL_DOMAIN"))
        }
    }
    profile<-sl_rc2_sampler_profiles()[[s$id]]
    if(is.null(profile))return(sl_rc2_withheld("RC2_LAW_UNQUALIFIED"))
    if(s$id=="PointMass"&&identical(rs$x$outcome$type$kind,"array"))
        profile$algorithm<-"vector-point-mass-exact-v1"
    f<-NULL
    ok<-switch(s$id,
        Normal=abs(p$mean)<=1e6&&p$variance>=2^-30&&p$variance<=1e6,
        Bernoulli=TRUE,PointMass=TRUE,StudentT=p$df>=0.25&&p$df<=1e4,
        Binomial=p$n<=4096,Poisson=p$rate==0||(p$rate>=2^-30&&p$rate<=1024),
        Uniform={
            if(p$a>=p$b)return(if(all(vapply(rs,sl_d4_exact,logical(1))))
                sl_rc2_invalid("ORDERED_ENDPOINTS")else sl_rc2_withheld("ORDER_UNRESOLVED"))
            if(!all(vapply(rs,sl_d4_exact,logical(1)))){
                source<-lapply(rs,function(r)r$outcome$payload$items[[1L]]$source)
                if(any(vapply(source,is.null,logical(1))))return(sl_rc2_withheld("ORDER_UNRESOLVED"))
                a<-sl_b_scalar(source$a)$exact;b<-sl_b_scalar(source$b)$exact
                if(sl_d4_signed_cmp(a,b)>=0)return(sl_rc2_invalid("ORDERED_ENDPOINTS"))
            }
            max(abs(c(p$a,p$b)))<=1e6&&(p$b-p$a)>=2^-30
        },Exponential=p$rate>=2^-30&&p$rate<=1e6,
        MVNormal={
            shape<-sl_c4_shape(rs$covariance$outcome$type)
            if(length(shape)!=2L||shape[1L]!=length(p$mean)||shape[2L]!=length(p$mean))
                return(sl_rc2_invalid("LAW_SHAPE"))
            f<-sl_rc2_covariance_local(sl_c4_matrix(p$covariance,shape),sl_d4_exact(rs$covariance),covariance_source)
            if(f$status!="Available")return(f)
            all(abs(p$mean)<=1e6)
        },FALSE)
    if(!isTRUE(ok))return(sl_rc2_withheld("RC2_LAW_NUMERICAL_SCOPE"))
    steps<-switch(s$id,PointMass=0L,
        Bernoulli=if(p$p%in%c(0,1))0L else 1L,
        Binomial=if(p$n==0||p$p%in%c(0,1))0L else 1L,
        Poisson=if(p$rate==0)0L else 1L,
        MVNormal=2L*f$rank,profile$bound_per_sample)
    bit_list<-function(x)unname(as.list(vapply(x,sl_a4_hex,character(1))))
    certificate<-f$certificate
    if(!is.null(f))f<-list(algorithm=f$algorithm,rank=as.integer(f$rank),
        pivots=as.list(f$pivots),order=as.integer(nrow(f$value)),factor_bits=bit_list(t(f$value)),
        grid_exponent=if(is.null(f$grid_exponent))NULL else as.integer(f$grid_exponent),residual_bits=sl_a4_hex(f$residual),
        residual_limit_bits=sl_a4_hex(f$residual_limit))
    if(!is.null(certificate))f$source_certificate<-certificate
    list(status="Available",parameters=lapply(p,bit_list),evidence=ev,factor=f,
        steps=as.integer(steps),profile=profile)
}

sl_rc2_discrete_quantile_local <- function(law,p,u,guard=FALSE) {
    q<-switch(law,Bernoulli=stats::qbinom(u,1,p$p),Binomial=stats::qbinom(u,p$n,p$p),
        Poisson=stats::qpois(u,p$rate))
    cdf<-function(k)switch(law,Bernoulli=stats::pbinom(k,1,p$p),
        Binomial=stats::pbinom(k,p$n,p$p),Poisson=stats::ppois(k,p$rate))
    if(!is.finite(q))return(NA_real_)
    lo<-cdf(q-1);hi<-cdf(q)
    if(!is.finite(lo)||!is.finite(hi)||lo>=u||u>hi)return(NA_real_)
    if(guard&&((lo>0&&u-lo<=8*.Machine$double.eps)||(hi<1&&hi-u<=8*.Machine$double.eps)))
        return(NA_real_)
    as.double(q)
}

sl_rc2_law_query_local <- function(D,operation,x=NULL,guard=FALSE) {
    if(!identical(D$status,"Available")||is.null(D$payload$rc2))return(sl_rc2_withheld("REPRESENTED_LAW_REQUIRED"))
    l<-D$type$law;p<-sl_rc2_law_values_local(D$payload$rc2)
    discrete<-l%in%c("Bernoulli","Binomial","Poisson","PointMass")
    if(l=="MVNormal"){
        f<-D$payload$rc2$factor
        S<-sl_c4_matrix(p$covariance,c(length(p$mean),length(p$mean)))
        z<-switch(operation,mean=p$mean,covariance=S,density={
            if(f$rank!=length(p$mean))return(sl_rc2_invalid("SINGULAR_LAW_DENSITY"))
            if(!is.numeric(x)||length(x)!=length(p$mean)||any(!is.finite(x)))return(sl_rc2_invalid("QUERY_DOMAIN"))
            L<-chol(S)
            y<-forwardsolve(t(L),x-p$mean)
            exp(-length(y)*log(2*pi)/2-sum(log(diag(L)))-sum(y*y)/2)
        },NULL)
    }else if(operation%in%c("mean","variance","fourth_raw_moment")){
        if(operation=="fourth_raw_moment"){
            if(l!="StudentT")return(sl_rc2_withheld("LAW_OPERATION_SCOPE"))
            if(p$df<=4)return(sl_rc2_invalid("MOMENT_NOT_FINITE"))
            z<-3*p$df^2/((p$df-2)*(p$df-4))
        }else if(operation=="mean"){
            if(l=="StudentT"&&p$df<=1)return(sl_rc2_invalid("MOMENT_NOT_FINITE"))
            z<-switch(l,Normal=p$mean,Bernoulli=p$p,PointMass=p$x,StudentT=0,
                Binomial=p$n*p$p,Poisson=p$rate,Uniform=(p$a+p$b)/2,Exponential=1/p$rate)
        }else{
            if(l=="StudentT"&&p$df<=2)return(sl_rc2_invalid("MOMENT_NOT_FINITE"))
            z<-switch(l,Normal=p$variance,Bernoulli=p$p*(1-p$p),PointMass=0,StudentT=p$df/(p$df-2),
                Binomial=p$n*p$p*(1-p$p),Poisson=p$rate,Uniform=(p$b-p$a)^2/12,Exponential=1/p$rate^2)
        }
    }else{
        if(!is.numeric(x)||length(x)!=1L||!is.finite(x))return(sl_rc2_invalid("QUERY_DOMAIN"))
        if(operation=="quantile"){
            if(x<=0||x>=1)return(sl_rc2_withheld("FINITE_INTERIOR_QUANTILE"))
            z<-switch(l,Normal=stats::qnorm(x,p$mean,sqrt(p$variance)),StudentT=stats::qt(x,p$df),
                PointMass=p$x,Uniform=p$a+(p$b-p$a)*x,Exponential=-log1p(-x)/p$rate,
                sl_rc2_discrete_quantile_local(l,p,x,guard))
        }else if(operation=="cdf")z<-switch(l,Normal=stats::pnorm(x,p$mean,sqrt(p$variance)),
            StudentT=stats::pt(x,p$df),Bernoulli=stats::pbinom(x,1,p$p),Binomial=stats::pbinom(x,p$n,p$p),
            Poisson=stats::ppois(x,p$rate),PointMass=as.double(x>=p$x),
            Uniform=stats::punif(x,p$a,p$b),Exponential=stats::pexp(x,p$rate))
        else if(operation==if(discrete)"mass"else"density")z<-switch(l,
            Normal=stats::dnorm(x,p$mean,sqrt(p$variance)),StudentT=stats::dt(x,p$df),
            Bernoulli=if(x!=trunc(x))0 else stats::dbinom(x,1,p$p),
            Binomial=if(x!=trunc(x))0 else stats::dbinom(x,p$n,p$p),
            Poisson=if(x!=trunc(x))0 else stats::dpois(x,p$rate),PointMass=as.double(x==p$x),
            Uniform=stats::dunif(x,p$a,p$b),Exponential=stats::dexp(x,p$rate))
        else z<-NULL
    }
    if(is.null(z))return(sl_rc2_withheld("LAW_OPERATION_SCOPE"))
    sl_rc2_value(z,"R-represented-law-analysis-r1",operation=operation,exact=FALSE)
}

sl_rc2_transform_local <- function(D,u,numerators=NULL) {
    if(D$type$law %in% sl_row_law_names)return(sl_row_transform_local(D,u,numerators))
    d<-D$payload$rc2
    l<-D$type$law;p<-sl_rc2_law_values_local(d)
    sl_d4_req(is.double(u)&&length(u)==d$steps&&all(is.finite(u)&u>0&u<1),
        "RC2_PRIMITIVES","exact open-grid consumption required")
    z<-switch(l,Normal={
            a<-sl_5c_normal(p$mean,p$variance,u[[1L]],u[[2L]])
            if(!is.null(a$code))return(sl_rc2_withheld(a$code))
            a$value
        },Bernoulli=if(!length(u))p$p else if(is.null(numerators))as.double(u[[1L]]<p$p)else
            as.double(numerators[[1L]]<=sl_5c_cutoff(p$p)),
        PointMass=p$x,
        MVNormal={
            rank<-d$factor$rank
            if(!rank)p$mean else {
                z<-vapply(seq_len(rank),function(i)sl_5c_normal(0,1,u[[2L*i-1L]],u[[2L*i]])$value,numeric(1))
                factor<-matrix(vapply(d$factor$factor_bits,sl_a4_unhex,numeric(1)),
                    nrow=d$factor$order,ncol=rank,byrow=TRUE)
                as.double(p$mean+factor%*%z)
            }
        },
        Binomial=if(!length(u))p$n*p$p else sl_rc2_discrete_quantile_local(l,p,u[[1L]],TRUE),
        Poisson=if(!length(u))0 else sl_rc2_discrete_quantile_local(l,p,u[[1L]],TRUE),
        StudentT=stats::qt(u[[1L]],p$df),Uniform=p$a+(p$b-p$a)*u[[1L]],
        Exponential=-log1p(-u[[1L]])/p$rate)
    sl_rc2_value(as.double(z),d$profile$algorithm)
}

sl_rc2_catalog_local <- function(){
    catalog<-sl_c2_catalog("common_probability")
    attr(catalog,"rc2")<-TRUE
    attr(catalog,"rc2s")<-sl_c2_rc2s_signatures()
    catalog
}

sl_rc2_law_operations_local <- function(law) {
    if(law %in% sl_row_law_names)return(list())
    if(law=="MVNormal")return(list(mean="vector",covariance="matrix",
        density="positive_definite_full_dimensional_reference_only"))
    if(!law%in%names(sl_rc2_sampler_profiles()))return(list())
    law_moments<-if(law=="StudentT")list(mean="df_gt_1",variance="df_gt_2",
        fourth_raw_moment="df_gt_4")else list(mean="finite",variance="finite")
    c(law_moments,list(cdf="ordered_scalar",quantile="finite_interior",likelihood=
        if(law%in%c("Bernoulli","PointMass","Binomial","Poisson"))"mass"else"density"))
}

sl_rc2_law_values_local <- function(descriptor)
    lapply(descriptor$parameters,function(x)vapply(x,sl_a4_unhex,numeric(1),USE.NAMES=FALSE))
