# W3B2: exact dyadic sum / positive integer count for the unique quadratic
# minimizer. Binary64 projection uses integer midpoint comparisons, not a
# tolerance or an optimizer convergence flag. No general argmin realization.
# Base 2^16 limbs, little endian, units 2^-1074. 136 limbs cover even a
# million maximum finite operands and doubled sums. All arithmetic before
# binary64 decoding is integer-valued, below 2^53.
sl_w3b2_normalize <- function(a){
    for(i in seq_len(length(a)-1L)){
        carry<-floor(a[i]/65536);a[i]<-a[i]-65536*carry;a[i+1L]<-a[i+1L]+carry
    }
    sl_w1b_need(all(is.finite(a))&&all(a==floor(a))&&all(a>=0&a<65536),'QUAD_INTEGER_RANGE','exact limb range exceeded')
    a
}
sl_w3b2_magnitude <- function(x){
    a<-numeric(136L);q<-sl_a4_components(abs(x));m<-q$m
    j<-(q$e+1074L)%/%16L+1L;r<-(q$e+1074L)%%16L
    for(k in 0:3){
        z<-floor(m/65536);a[j+k]<-(m-65536*z)*2^r;m<-z
    }
    sl_w3b2_normalize(a)
}
sl_w3b2_cmp <- function(a,b){
    j<-which(a!=b);if(!length(j))return(0L)
    as.integer(sign(a[max(j)]-b[max(j)]))
}
sl_w3b2_sum <- function(x){
    need<-sl_w1b_need
    need(sl_a4_binary64()&&is.double(x)&&is.null(attributes(x))&&length(x)>=1L&&length(x)<=1000000L&&all(is.finite(x)),'QUAD_SAMPLE','bounded nonempty finite plain binary64 vector required')
    p<-m<-numeric(136L)
    for(v in x){
        a<-sl_w3b2_magnitude(v)
        if(v<0)m<-m+a else p<-p+a
    }
    p<-sl_w3b2_normalize(p);m<-sl_w3b2_normalize(m);s<-sl_w3b2_cmp(p,m)
    list(sign=s,limbs=sl_w3b2_normalize(if(s<0L)m-p else p-m),denominator=as.integer(length(x)),binary_exponent=-1074L)
}
# Compare |exact mean| with a finite positive binary64 number, or the
# midpoint of two adjacent finite nonnegative numbers. Multiplication by
# n uses exact bounded integers, not division of a rounded sum.
sl_w3b2_round <- function(q,seed=NULL){
    if(q$sign==0L)return(list(value=0.0,relation='exact'))
    n<-q$denominator;a<-q$limbs
    cmp<-function(x)sl_w3b2_cmp(a,sl_w3b2_normalize(n*sl_w3b2_magnitude(x)))
    mid<-function(lo,hi)sl_w3b2_cmp(sl_w3b2_normalize(2*a),sl_w3b2_normalize(n*(sl_w3b2_magnitude(lo)+sl_w3b2_magnitude(hi))))
    finish<-function(x)list(value=if(x==0)0.0 else if(q$sign<0L)-x else x,relation=if(cmp(x)==0L)'exact'else'correctly_rounded')
    x<-if(is.null(seed)||!is.finite(seed)) .Machine$double.xmax else abs(as.double(seed))
    for(i in seq_len(4L)){
        c0<-cmp(x);if(c0==0L)return(finish(x))
        if(c0>0L){
            y<-sl_a4_neighbor(x,TRUE)
            sl_w1b_need(is.finite(y),'QUAD_MEAN_RANGE','mean cannot exceed maximum finite input')
            j<-mid(x,y)
            if(j<0L||(j==0L&&sl_a4_even(x)))return(finish(x))
            if(j==0L)return(finish(y))
        }else{
            y<-sl_a4_neighbor(x,FALSE);j<-mid(y,x)
            if(j>0L||(j==0L&&sl_a4_even(x)))return(finish(x))
            if(j==0L)return(finish(y))
        }
        x<-y
    }
    # Monotone positive IEEE encoding search independent of the host seed.
    b<-integer(8L)
    for(i in seq_len(8L))for(k in (if(i==1L)6:0 else 7:0)){
        trial<-b;trial[i]<-trial[i]+as.integer(2^k);y<-sl_a4_from_bytes(trial)
        if(is.finite(y)&&cmp(y)>=0L)b<-trial
    }
    x<-sl_a4_from_bytes(b);if(cmp(x)==0L)return(finish(x))
    y<-sl_a4_neighbor(x,TRUE);sl_w1b_need(is.finite(y),'QUAD_MEAN_RANGE','finite rounded mean required')
    j<-mid(x,y);finish(if(j<0L||(j==0L&&sl_a4_even(x)))x else y)
}
# In-call candidate from validated source contracts and caller-supplied
# observations. No generator custody or scientific admission.
sl_w3b2_realize_local <- function(p,scenario,replicate,sample){
    need<-sl_w1b_need
    ix<-which(vapply(p$scenarios,function(s)identical(s$id,scenario),logical(1)))
    need(length(ix)==1L,'QUAD_SCENARIO','registered scenario required')
    sc<-p$scenarios[[ix]];replicate<-sl_5a_int(replicate,1L,p$replication$replicates)
    need(is.double(sample)&&is.null(attributes(sample))&&length(sample)==sc$count&&all(is.finite(sample)),'QUAD_SAMPLE','finite plain binary64 sample of registered extent required')
    ac<-sl_d_access(p$policy,p$method,sl_d_information(p$policy,p$observed_token))
    need(identical(ac$status,'authorized')&&!ac$oracle,'QUAD_ACCESS','observed method input required')
    sl_d_role_check(p$registry,sc$role)
    need(identical(p$minimizer$theorem,sl_c2_algorithm_profile('quadratic')$id),'QUAD_THEOREM','registered exact quadratic theorem required')
    q<-sl_w3b2_sum(sample);z<-sl_w3b2_round(q,mean(sample))
    obs<-list(draw=p$observed,bits=as.list(vapply(sample,sl_a4_hex,character(1),USE.NAMES=FALSE)),custody='caller_supplied_not_generator_verified')
    unit<-list(study=p$study,scenario=scenario,replicate=replicate)
    # Nonzero collapse remains unavailable under the inherited runtime policy.
    # Exact minimizer is represented by a rational descriptor, not by claiming
    # a rounded binary64 value belongs to the mathematical singleton.
    available<-q$sign==0L||z$value!=0
    proof<-list(theorem=p$minimizer$theorem,objective_sha256=sl_w1e4_hash(p$objective),observation_sha256=sl_w1e4_hash(obs),
        domain=p$minimizer$domain,carrier=p$minimizer$carrier,cardinality=1L,exact_element=q,
        projected_bits=sl_a4_hex(z$value),projection_relation=z$relation,rounding='nearest_ties_to_even_binary64',
        represented_element_is_exact_minimizer=z$relation=='exact',status=if(available)'SingletonProjectionAvailable'else'NonzeroUnderflow')
    out<-list(schema='SimLang-W3B2-quadratic-realization-v0.1',source_sha256=p$source_sha256,unit=unit,observation=obs,
        access=ac,minimizer=proof,minimizer_sha256=sl_w1e4_hash(proof),port=sc$role$qualifiers$port,role=sc$role,
        selection=list(operation='select_unique',minimizer_sha256=sl_w1e4_hash(proof),status=if(available)'Available'else'Unavailable',
            reason=if(available)NULL else'NONZERO_UNDERFLOW',bits=if(available)proof$projected_bits else NULL,relation=if(available)z$relation else NULL),
        status=if(available)'Available'else'Unavailable',scientific_admission=FALSE,dispatch_authorized=FALSE)
    list(record=out,sha256=sl_w1e4_hash(out))
}
sl_w3b2_realize <- function(source,profile,namespace,revision,scenario,replicate,sample){
    p<-sl_w3b1_contracts(source,profile,namespace,revision)
    sl_w3b2_realize_local(p,scenario,replicate,sample)
}
sl_w3b2_check <- function(candidate,source,profile,namespace,revision,scenario,replicate,sample){
    sl_w1b_need(identical(candidate,sl_w3b2_realize(source,profile,namespace,revision,scenario,replicate,sample)),
        'QUAD_REALIZATION_REPLAY','quadratic realization differs from source and observation replay')
    invisible(TRUE)
}
