# Scoped W1C composition: replay source, never import computed values as inputs.
# New SD/quantile calls consume inherited base-session expressions only.
# Arithmetic over their immutable local scalar results uses I4E exactness flags.
# Interval previews describe represented endpoints, not certified exact bounds.
sl_w1c4_core <- function(base,state,text,profile,id,profile_kind='estimation') {
    st <- NULL; backend <- 'R-W1C-composition-r1'
    ans <- sl_a4_guard(function(){
        sl_i3_id(id); sl_i3_text(text)
        ast <- sl_b_ungroup(sl_parse(charToRaw(enc2utf8(text)),profile,'expression')$tree)
        st <<- sl_w1c_infer(ast,state$env)
        op <- if(ast$tag=='call')sl_b_ungroup(ast$callee)$name else ''
        if(op %in% c('sd','quantile')) {
            # Deliberately bounded: new calls must type-check in the base scope.
            b <- sl_e4_replay(base,profile)
            sl_w1c_infer(ast,b$env)
            return(if(op=='sd')sl_w1c_sd(base,text,profile,id)else sl_w1c_quantile(base,text,profile,id))
        }
        if(op=='interval') {
            t <- st$type; sig <- sl_c2_stat_signature('interval')
            a <- sl_d4_args(ast,sig)
            if(any(vapply(st$obligations,function(o)o$status=='violated'&&!length(o$guards),logical(1))))sl_a4_fail('MATHEMATICAL_DOMAIN','violated interval expression obligation')
            rs <- lapply(a,function(x)sl_e4_core(text,profile,state$env,state$store,id,x))
            prov <- sl_a4_provenance(id,'represented_interval'); prov$backend <- backend
            finish <- function(o,exact=list(),proof=NULL)sl_e4_record(o,st,exact,operands=rs,proof=proof,backend=backend)
            for(r in rs)if(r$status=='Diagnostic')return(finish(r$outcome))
            for(r in rs)if(r$status!='Available'){
                return(finish(sl_c2_stat_prior(t,'INTERVAL_OPERAND_UNAVAILABLE',prov,'required endpoint unavailable',r)))
            }
            for(r in rs)sl_a4_require(sl_c_scalar_numeric(r$outcome$type)&&length(r$element_exactness)==1L,'INTERVAL_TYPE','typed scalar endpoints required')
            lo <- sl_c4_items(rs$a$outcome)[[1L]]; hi <- sl_c4_items(rs$b$outcome)[[1L]]
            ex <- vapply(rs,function(r)isTRUE(r$element_exactness[[1L]]),logical(1))
            sl_a4_require(is.finite(lo)&&is.finite(hi),'INTERVAL_TYPE','finite represented endpoints required')
            if(lo>hi){
                if(all(ex))sl_a4_fail('MATHEMATICAL_DOMAIN','reversed exact interval endpoints')
                return(finish(sl_a4_unavailable(t,'UNRESOLVED_INTERVAL_ORDER',prov,'represented endpoints reversed; no exact ordering proof')))
            }
            # Dedicated preview schema: never masquerades as a native I4A input
            # or a scientific set. Exactness flags concern endpoints individually.
            o <- sl_i3_canonical(list(schema='SimLang-W1C4-interval-preview-v0.1',status='Available',type=t,
                payload=list(kind='closed_interval',lower_bits=sl_a4_hex(lo),upper_bits=sl_a4_hex(hi),
                endpoint_exactness=as.list(ex),order_scope=if(all(ex))'exact_on_inputs'else'represented_binary64_only'),provenance=prov))
            return(finish(o,unname(ex),sl_c2_stat_proof(sig,TRUE)))
        }
        # The old core rejects nested W1C calls; it consumes only reconstructed
        # internal scalar bindings. Retain approximate relations explicitly.
        r <- if(identical(profile_kind,'hypothesis'))sl_w2b2_numeric_local(base,state,text,profile,id,ast,st)else
            sl_e4_core(text,profile,state$env,state$store,id,ast)
        if(r$status=='Available'&&r$outcome$type$kind %in% c('scalar','array')) {
            for(j in seq_along(r$element_exactness))if(!isTRUE(r$element_exactness[[j]])) {
                r$outcome$payload$items[[j]]$relation <- 'rounded_unbounded'
                r$outcome$provenance$origin <- 'w1c_computed'
            }
        }
        sl_i3_canonical(r)
    })
    if(identical(ans$schema,'SimLang-I4A-outcome-v0.1'))sl_e4_record(ans,st,backend=backend)else ans
}
sl_w1c4_start <- function(base,profile=sl_e4_profile())sl_a4_guard(function(){
    sl_e4_replay(base,profile)
    sl_i3_canonical(list(schema='SimLang-W1C4-session-v0.1',base=base,steps=list()))
})
sl_w1c4_add <- function(state,name,result,arrays=FALSE) {
    t <- result$outcome$type
    supported <- sl_c_scalar_numeric(t) || (arrays && identical(t$kind,'array') &&
        sl_c_numeric(t) && all(vapply(t$dimensions,function(d)d$status=='satisfied',logical(1))))
    sl_a4_require(result$status %in% c('Available','Unavailable')&&supported,
        'W1C_BINDING','local has no available typed mathematical binding in this profile')
    state$env[[name]] <- sl_c_binding(result$outcome$type,authorized=TRUE)
    state$store[[name]] <- result
    state
}
sl_w1c4_replay <- function(session,profile,profile_kind='estimation') {
    sl_i3_fields(session,c('schema','base','steps'))
    sl_a4_require(identical(session,sl_i3_canonical(session))&&identical(session$schema,'SimLang-W1C4-session-v0.1')&&sl_a4_seq(session$steps)&&length(session$steps)<=128L,'SESSION_INTEGRITY','canonical scoped W1C session required')
    state <- sl_e4_replay(session$base,profile)
    for(step in session$steps){
        sl_i3_fields(step,c('name','source','result')); n <- sl_e4_name(step$name,profile)
        sl_a4_require(!n %in% names(state$env),'BINDING_EXISTS','immutable binding')
        r <- sl_w1c4_core(session$base,state,step$source,profile,paste0('binding:',n),profile_kind)
        sl_a4_require(identical(r,step$result),'REPLAY_MISMATCH','W1C source/result mismatch')
        state <- sl_w1c4_add(state,n,r)
    }
    state
}
sl_w1c4_bind <- function(session,name,source,profile=sl_e4_profile(),profile_kind='estimation')sl_a4_guard(function(){
    state <- sl_w1c4_replay(session,profile,profile_kind); n <- sl_e4_name(name,profile)
    sl_a4_require(!n %in% names(state$env),'BINDING_EXISTS','immutable binding')
    sl_a4_require(length(session$steps)<128L,'RESOURCE_SCOPE','at most 128 local steps')
    r <- sl_w1c4_core(session$base,state,source,profile,paste0('binding:',n),profile_kind)
    if(r$status=='Diagnostic')return(r$outcome)
    sl_w1c4_add(state,n,r)
    session$steps[[length(session$steps)+1L]] <- sl_i3_canonical(list(name=n,source=source,result=r))
    sl_i3_canonical(list(schema='SimLang-W1C4-assignment-v0.1',status='Committed',session=session,result=r,scientific_admission='not_established',dispatch_authorized=FALSE))
})
sl_w1c4_evaluate <- function(session,text,profile=sl_e4_profile(),id='expression',profile_kind='estimation') {
    r <- sl_a4_guard(function(){state<-sl_w1c4_replay(session,profile,profile_kind);sl_w1c4_core(session$base,state,text,profile,id,profile_kind)})
    if(identical(r$schema,'SimLang-I4A-outcome-v0.1'))sl_e4_record(r)else r
}
