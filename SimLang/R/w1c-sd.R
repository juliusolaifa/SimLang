# W1C2: opt-in top-level SD realization over replayed inherited expressions.
# Numeric results concern represented binary64 inputs; no accuracy certificate.
sl_w1c_sd_kernel <- function(x) {
    sl_a4_require(is.double(x)&&is.null(attributes(x))&&length(x)>=2L&&all(is.finite(x)),
                  'SD_INPUT','finite numeric vector with at least two elements required')
    if (all(x==x[1L])) return(list(value=0,constant=TRUE))
    d <- x-x[1L]
    if (all(is.finite(d))) {
        scale <- max(abs(d)); y <- d/scale
    } else {
        scale <- max(abs(x)); y <- x/scale
    }
    # Bounded intermediate deviations; neither square the original scale nor
    # form the cancellation-prone difference of raw second moments.
    z <- y-mean(y)
    ans <- scale*sqrt(sum(z*z)/(length(x)-1))
    if (!is.finite(ans)) return(list(code='NONFINITE_REPRESENTATION'))
    if (ans==0) return(list(code='NONZERO_UNDERFLOW'))
    list(value=ans,constant=FALSE)
}
sl_w1c_sd <- function(session,text,profile=sl_e4_profile(),id='sample_sd') {
    st <- NULL
    backend <- 'R-scaled-sample-sd-r1'
    result <- sl_a4_guard(function(){
        sl_i3_id(id); sl_i3_text(text)
        s <- sl_e4_replay(session,profile)
        ast <- sl_b_ungroup(sl_parse(charToRaw(enc2utf8(text)),profile,'expression')$tree)
        sl_a4_require(ast$tag=='call'&&identical(sl_b_ungroup(ast$callee)$name,'sd')&&length(ast$arguments)==1L,
                      'SD_PROFILE','top-level sd call required')
        st <<- sl_w1c_infer(ast,s$env)
        t <- st$type
        sig <- sl_c_lookup(sl_w1c_catalog(),'call','sd')
        gate <- Filter(function(o)o$code=='SD_MINIMUM_COUNT',st$obligations)
        sl_a4_require(length(gate)==1L,'SD_CONTRACT','exact sample count obligation required')
        if(gate[[1L]]$status=='violated') sl_a4_fail('MATHEMATICAL_DOMAIN','sample SD needs at least two observations')
        if(gate[[1L]]$status!='satisfied') return(sl_e4_record(sl_a4_unavailable(t,'UNRESOLVED_DIMENSIONS',sl_a4_provenance(id,'sample_sd'),'unknown sample extent'),st,backend=backend))
        a <- sl_e4_core(text,profile,s$env,s$store,id,ast$arguments[[1L]]$expression)
        if(a$status=='Diagnostic') return(sl_e4_record(a$outcome,st,operands=list(a),backend=backend))
        p <- sl_a4_provenance(id,'sample_sd'); p$backend <- backend
        finish <- function(o,exact=FALSE) sl_e4_record(o,st,exact,operands=list(a),proof=list(signature=sig,input_scope='represented_binary64',accuracy='uncertified'),backend=backend)
        if(a$status!='Available') {
            o <- sl_a4_unavailable(t,'SD_OPERAND_UNAVAILABLE',p,'required sample unavailable')
            o$reasons[[1L]]$prior <- a$outcome$reasons
            return(finish(sl_i3_canonical(o)))
        }
        sl_a4_require(a$outcome$type$kind=='array'&&length(a$outcome$type$dimensions)==1L,'SD_SHAPE','vector required')
        x <- sl_c4_values(a$outcome); z <- sl_w1c_sd_kernel(x)
        if(!is.null(z$code)) return(finish(sl_a4_unavailable(t,z$code,p,'SD outside represented finite nonzero range')))
        exact <- isTRUE(z$constant)&&all(unlist(a$element_exactness,use.names=FALSE))
        if(isTRUE(z$constant)&&!exact) return(finish(sl_a4_unavailable(t,'UNRESOLVED_ZERO_SD',p,'rounded operands do not establish a constant mathematical sample')))
        o <- sl_a4_realize(t,list(z$value),'native',id)
        if(o$status=='Available') {
            o$provenance <- p
            o$payload$items[[1L]]$relation <- if(exact)'exact'else'rounded_unbounded'
            o <- sl_i3_canonical(o)
        }
        finish(o,exact)
    })
    if(identical(result$schema,'SimLang-I4A-outcome-v0.1')) sl_e4_record(result,st,backend=backend) else result
}
