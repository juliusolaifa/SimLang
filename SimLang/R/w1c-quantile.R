# Opt-in quantile realization for replayed scalar law descriptors.
sl_w1c_quantile <- function(session,text,profile=sl_e4_profile(),id='distribution_quantile') {
    st <- NULL; backend <- 'R-stats-quantile-r1'
    result <- sl_a4_guard(function(){
        sl_i3_id(id); sl_i3_text(text)
        s <- sl_e4_replay(session,profile)
        ast <- sl_b_ungroup(sl_parse(charToRaw(enc2utf8(text)),profile,'expression')$tree)
        sl_a4_require(ast$tag=='call'&&identical(sl_b_ungroup(ast$callee)$name,'quantile'),'QUANTILE_PROFILE','top-level quantile required')
        st <<- sl_w1c_infer(ast,s$env); t <- st$type
        sig <- sl_c_lookup(sl_w1c_catalog(),'call','quantile')
        args <- sl_d4_args(ast,sig)
        if(any(vapply(st$obligations,function(o)o$status=='violated',logical(1)))) sl_a4_fail('MATHEMATICAL_DOMAIN','violated static domain')
        rs <- lapply(args,function(a)sl_e4_core(text,profile,s$env,s$store,id,a))
        prov <- sl_a4_provenance(id,'distribution_quantile'); prov$backend <- backend
        finish <- function(o,exact=FALSE) sl_e4_record(o,st,exact,operands=rs,proof=list(signature=sig,input_scope='represented_binary64',accuracy='uncertified'),backend=backend)
        unavailable <- function(code,detail) finish(sl_a4_unavailable(t,code,prov,detail))
        for(r in rs) if(r$status=='Diagnostic') return(finish(r$outcome))
        for(r in rs) if(r$status!='Available') {
            o <- sl_a4_unavailable(t,'QUANTILE_OPERAND_UNAVAILABLE',prov,'required operand unavailable')
            o$reasons[[1L]]$prior <- r$outcome$reasons
            return(finish(sl_i3_canonical(o)))
        }
        law <- rs$D$outcome; d <- law$payload; pr <- rs$p
        sl_a4_require(law$type$kind=='distribution'&&law$type$law %in% c('Normal','StudentT')&&identical(d$kind,'law_descriptor')&&sl_d4_exact(rs$D)&&identical(d$sampling_authorized,FALSE),'QUANTILE_LAW','replayed exact-on-inputs law descriptor required')
        lsig <- sl_c_lookup(sl_c_catalog(),'call',law$type$law)
        sl_a4_require(identical(d$signature,sl_i3_canonical(lsig))&&identical(d$key,sl_i3_canonical(sl_key('operation',sl_i3_path('call',law$type$law),lsig$revision))),'QUANTILE_LAW','registered law identity required')
        sl_a4_require(pr$outcome$type$kind=='scalar','QUANTILE_PROBABILITY','scalar probability required')
        prob <- sl_c4_items(pr$outcome)[[1L]]
        if(!is.finite(prob)||prob<=0||prob>=1) {
            if(sl_d4_exact(pr)) sl_a4_fail('MATHEMATICAL_DOMAIN','finite-real quantile requires interior probability')
            return(unavailable('UNRESOLVED_INTERIOR_PROBABILITY','rounded probability outside represented open interval'))
        }
        par <- function(n)sl_c4_items(d$parameters[[n]])[[1L]]
        warnings <- character()
        z <- withCallingHandlers(if(law$type$law=='Normal') stats::qnorm(prob,mean=par('mean'),sd=sqrt(par('variance'))) else stats::qt(prob,df=par('df')),warning=function(w){warnings <<- c(warnings,conditionMessage(w));invokeRestart('muffleWarning')})
        if(length(warnings)) return(unavailable('QUANTILE_BACKEND_WARNING',paste(warnings,collapse='; ')))
        if(!is.finite(z)) return(unavailable('NONFINITE_REPRESENTATION','quantile outside finite represented range'))
        exact <- sl_d4_exact(pr)&&prob==0.5
        if(exact) z <- if(law$type$law=='Normal')par('mean')else 0
        if(z==0&&!exact) return(unavailable('UNRESOLVED_ZERO_QUANTILE','rounded computation does not establish exact zero'))
        o <- sl_a4_realize(t,list(z),'native',id)
        if(o$status=='Available') {
            o$provenance <- prov
            o$payload$items[[1L]]$relation <- if(exact)'exact'else'rounded_unbounded'
            o <- sl_i3_canonical(o)
        }
        finish(o,exact)
    })
    if(identical(result$schema,'SimLang-I4A-outcome-v0.1')) sl_e4_record(result,st,backend=backend) else result
}
