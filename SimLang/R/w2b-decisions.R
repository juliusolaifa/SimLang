# W2B2: explicit represented decision, not a relaxation of mathematical
# comparison exactness. All source and inputs reconstructed locally.
# Nested SD calls in pure arithmetic are lowered into private ephemeral
# interpreter bindings, retaining their replayed records and rounded evidence.
sl_w2b2_numeric_local <- function(base,state,text,profile,id,ast,static) {
    # This lowering supports pure arithmetic trees only; no eager evaluation
    # under Boolean short circuit, binders, or other unsupported scopes.
    need <- sl_a4_require
    records <- list(); diagnostic <- NULL
    walk <- function(x) {
        x <- sl_b_ungroup(x)
        if(sl_f_call(x,'sd',1L)) {
            n <- paste0('simlang_internal_sd_',length(records)+1L)
            while(n %in% names(state$env))n <- paste0(n,'_')
            src <- sl_5d_text(text,x)
            r <- sl_w1c_sd(base,src,profile,paste0(id,':',n))
            records[[length(records)+1L]] <<- list(name=n,syntax=sl_ast_payload(x),source=src,result=r)
            if(r$status=='Diagnostic'){diagnostic <<- r;return(x)}
            need(r$status %in% c('Available','Unavailable')&&sl_c_scalar_numeric(r$outcome$type),
                 'TEST_NESTED_SD','typed SD result required')
            state$env[[n]] <<- sl_c_binding(r$outcome$type,authorized=TRUE)
            state$store[[n]] <<- r
            return(list(tag='name',name=n,span=x$span))
        }
        if(x$tag=='binary'&&x$operator %in% c('+','-','*','/','^')) {
            x$left <- walk(x$left);x$right <- walk(x$right)
        } else if(x$tag=='unary'&&x$operator %in% c('+','-'))x$operand <- walk(x$operand)
        else if(x$tag=='call'&&x$callee$tag=='name'&&x$callee$name %in% c('sqrt','abs','mean')&&length(x$arguments)==1L)
            x$arguments[[1L]]$expression <- walk(x$arguments[[1L]]$expression)
        x
    }
    lowered <- walk(ast)
    if(!length(records))return(sl_e4_core(text,profile,state$env,state$store,id,ast))
    if(!is.null(diagnostic))r <- sl_e4_record(diagnostic$outcome,static)
    else {
        r <- sl_e4_core(text,profile,state$env,state$store,id,lowered)
        if(r$status!='Diagnostic')need(identical(r$outcome$type,static$type),'TEST_LOWERING_TYPE','lowered type differs from original static type')
    }
    r$static <- static
    r$proof <- list(rule='pure_arithmetic_nested_sd_lowering_r1',lowered_syntax=sl_ast_payload(lowered),
                    inherited_proof=r$proof,accuracy='uncertified')
    r$operands <- c(r$operands,records)
    sl_i3_canonical(r)
}
# Comparison only of the retained finite binary64 operands. No tolerance,
# no exact ideal-statistic sign inference and no blanket change to I4B/I4C.
sl_w2b2_compare_bits <- function(statistic_bits,critical_bits) {
    decode <- function(h) {
        x <- sl_a4_unhex(h)
        sl_w1b_need(is.finite(x)&&identical(sl_a4_hex(x),h),'TEST_COMPARE_BITS','finite canonical represented operand required')
        x
    }
    a <- decode(statistic_bits);b <- decode(critical_bits)
    sl_w1b_need(a>=0&&b>0,'TEST_COMPARE_DOMAIN','absolute statistic and positive critical value required')
    list(decision=a>b,equality=a==b,rule='abs_stat_gt_quantile',
         boundary='retain_on_equality',scope='represented_binary64_operands_only',
         ideal_comparison_certified=FALSE)
}
sl_w2b2_decide_local <- function(session,text,profile,id) {
    need <- sl_w1b_need
    state <- sl_w1c4_replay(session,profile,'hypothesis')
    ast <- sl_b_ungroup(sl_parse(charToRaw(enc2utf8(text)),profile,'expression')$tree)
    static <- sl_w1c_infer(ast,state$env)
    need(identical(static$type,sl_c_type('Boolean'))&&identical(ast$tag,'binary')&&
         identical(ast$operator,'>')&&sl_f_call(ast$left,'abs',1L)&&sl_f_call(ast$right,'quantile',2L),
         'TEST_DECISION_FORM','source-bound strict two-sided comparison required')
    left <- sl_w1c4_core(session$base,state,sl_5d_text(text,ast$left),profile,paste0(id,':statistic'),'hypothesis')
    right <- sl_w1c4_core(session$base,state,sl_5d_text(text,ast$right),profile,paste0(id,':critical'),'hypothesis')
    status <- if(any(c(left$status,right$status)=='Diagnostic'))'Diagnostic'else
        if(any(c(left$status,right$status)!='Available'))'Unavailable'else'Available'
    stat <- NULL;crit <- NULL;cmp <- NULL;decision <- NULL
    if(status=='Available') {
        bits <- function(r) {
            need(sl_c_scalar_numeric(r$outcome$type)&&length(r$outcome$payload$items)==1L&&
                 identical(r$outcome$payload$items[[1L]]$kind,'binary64'),
                 'TEST_DECISION_OPERAND','finite represented scalar required')
            r$outcome$payload$items[[1L]]$bits
        }
        stat <- bits(left);crit <- bits(right)
        # A nonpositive represented critical value is not an admitted decision.
        if(sl_a4_unhex(crit)<=0)status <- 'Unavailable' else {
            cmp <- sl_w2b2_compare_bits(stat,crit);decision <- cmp$decision
        }
    }
    sl_i3_canonical(list(schema='SimLang-W2B2-decision-preview-v0.1',status=status,
         decision=decision,statistic_bits=stat,critical_bits=crit,comparison=cmp,
         static=static,operands=list(statistic=left,critical=right),
         scope='represented_observation_procedure_preview',
         ideal_comparison_certified=FALSE,calibration='not_established',
         scientific_admission='not_established',dispatch_authorized=FALSE))
}
sl_w2b2_realize <- function(source,profile,namespace,revision,metadata,scenario,replicate,sample) {
    p <- sl_w2b1_contracts(source,profile,namespace,revision,metadata)
    sl_w1d2_realize_validated(p,source,profile,scenario,replicate,sample)
}
sl_w2b2_check <- function(candidate,source,profile,namespace,revision,metadata,scenario,replicate,sample) {
    sl_w1b_need(identical(candidate,sl_w2b2_realize(source,profile,namespace,revision,metadata,scenario,replicate,sample)),
                'TEST_METHOD_REPLAY','decision preview differs from independent source and observation replay')
    invisible(TRUE)
}
