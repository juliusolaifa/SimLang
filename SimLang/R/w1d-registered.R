# W1D4: bounded registered roster, deterministic generator custody and
# represented-observation admission. No study aggregation or scheduling.
sl_w1d4_plan <- function(source,profile,namespace,revision,metadata,selectors,profile_kind='estimation') {
    need <- sl_w1b_need
    need(profile_kind %in% c('estimation','hypothesis'),'ROSTER_PROFILE','explicit profile required')
    testing <- identical(profile_kind,'hypothesis')
    p <- if(testing)sl_w2b1_contracts(source,profile,namespace,revision,metadata)else
        sl_w1d1_contracts(source,profile,namespace,revision,metadata)
    sem <- p$static$semantic
    need(is.list(selectors)&&is.null(attributes(selectors))&&length(selectors)>0L&&length(selectors)<=24L,'ROSTER_SCOPE','one to 24 registered qualification units required')
    selectors <- lapply(selectors,sl_5e_selector_check)
    ids <- vapply(sem$scenarios,function(s)s$id,character(1))
    ix <- vapply(selectors,function(s)match(s$scenario,ids),integer(1))
    reps <- vapply(selectors,function(s)sl_5a_int(s$replicate,1L,sem$replication$replicates),integer(1))
    need(!anyNA(ix)&&!anyDuplicated(data.frame(ix,reps)),'ROSTER_IDENTITY','unique registered scientific units required')
    selectors <- selectors[order(ix,reps)]; ix <- sort(unique(ix))
    d <- sem$structure$ast$tree$declarations[[1L]]
    draw <- Filter(function(b)b$tag=='generate',d$body)[[1L]]$body[[1L]]
    text <- rawToChar(source); Encoding(text)<-'UTF-8'
    laws <- list()
    if(testing) {
        # Only Normal(private hypothesis factor, 1) and direct count factor.
        # Rounded source mean is bridged below, not arbitrary parameters.
        a <- sl_b_ungroup(draw$law)
        target <- names(sem$target_contract$context_schema)
        need(sl_f_call(a,'Normal',2L)&&length(target)==1L,'TEST_LAW','single Normal hypothesis factor required')
        m <- sl_b_ungroup(a$arguments[[1L]]$expression)
        need(identical(m$tag,'name')&&identical(m$name,target)&&
             identical(sl_f_literal(a$arguments[[2L]]$expression)$exact,sl_b_scalar('1')$exact),
             'TEST_LAW','Normal(private factor,1) required')
    }
    for(i in ix) {
        sc <- sem$scenarios[[i]]; env <- list(); inputs <- list(); conversions <- list()
        for(n in names(sem$factors)) {
            t <- sem$factors[[n]]$type
            o <- sl_a4_realize(t,list(sc$design[[n]]$literal),'literal',paste0('factor:',n))
            need(o$status=='Available','GENERATOR_FACTOR','available represented factor required')
            if(!identical(o$payload$items[[1L]]$relation,'exact')) {
                need(testing&&identical(n,target)&&!n %in% unlist(sem$structure$public,use.names=FALSE)&&
                     identical(o$payload$items[[1L]]$relation,'rounded_unbounded'),
                     'GENERATOR_FACTOR','only private Normal mean decimal bridge permitted')
                v <- sl_a4_unhex(o$payload$items[[1L]]$bits)
                need(is.finite(v)&&!(v==0&&sc$design[[n]]$exact$sign!=0L),
                     'GENERATOR_FACTOR','nonzero source mean cannot become represented zero')
                conversions[[n]] <- list(source_literal=sc$design[[n]]$literal,
                     exact_decimal=sc$design[[n]]$exact,literal_outcome=o,
                     represented_bits=sl_a4_hex(v),scope='rounded_source_mean_to_represented_sampling_law',
                     source_exactness=FALSE)
                # Native input describes the represented number only. The source
                # decimal and its nonexact conversion remain attached to the law.
                o <- sl_a4_realize(t,list(v),'native',paste0('represented-factor:',n))
                need(o$status=='Available','GENERATOR_FACTOR','represented bridge unavailable')
            }
            env[[n]] <- sl_c_binding(t,authorized=TRUE); inputs[[n]] <- o
        }
        session <- sl_e4_start(env,inputs,profile)
        need(identical(session$schema,'SimLang-I4E-session-v0.1'),'GENERATOR_SESSION','valid generator session required')
        count <- sl_e4_evaluate(session,sl_5d_text(text,draw$count),profile,id='draw-count')
        need(count$status=='Available'&&all(unlist(count$element_exactness,use.names=FALSE))&&identical(count$outcome$type,sl_c_type('PositiveInteger')),'GENERATOR_COUNT','exact positive draw count required')
        n <- sl_c4_items(count$outcome)[[1L]]
        need(n==sc$draw$count&&n<=50000,'GENERATOR_COUNT','draw count outside registered sampling profile')
        law <- sl_5c_plan(session,sl_5d_text(text,draw$law),profile)
        need(identical(law$law$outcome$type$law,'Normal')&&identical(law$steps_per_sample,2L),'GENERATOR_LAW','Normal profile required')
        laws[[sc$id]] <- list(count=as.integer(n),law=law)
        if(testing)laws[[sc$id]]$source_mean_conversions <- conversions
    }
    tasks <- lapply(selectors,function(s){
        l <- laws[[s$scenario]]
        a <- sl_5a_address(namespace,s$scenario,s$replicate,'data',sl_i3_path(if(testing)'W2B3'else'W1D4',d$name,revision,draw$name))
        list(selector=s,request=sl_5a_request(a,l$law$contract,as.integer(l$count*l$law$steps_per_sample)))
    })
    reg <- sl_5a_start(sl_5a_config(namespace,sem$replication$seed,as.integer(length(tasks))))
    reg <- sl_5a_register(reg,lapply(tasks,function(t)t$request))$registry
    list(schema=if(testing)'SimLang-W2B3-roster-v0.1'else'SimLang-W1D4-roster-v0.1',source_sha256=p$source_sha256,study=p$study,selectors=selectors,laws=laws,tasks=tasks,registry=reg,scope='bounded_registered_qualification_roster',aggregation_authorized=FALSE)
}
sl_w1d4_plan_check <- function(plan,source,profile,namespace,revision,metadata,selectors) {
    sl_w1b_need(identical(plan,sl_w1d4_plan(source,profile,namespace,revision,metadata,selectors)),'ROSTER_REPLAY','registered roster differs from reconstruction')
    invisible(TRUE)
}
# Internal core only: callers must pass the separately reconstructed roster.
sl_w1d4_core <- function(plan,source,profile,namespace,revision,metadata,selector) {
    p <- sl_w1d1_contracts(source,profile,namespace,revision,metadata)
    sl_w1d4_core_validated(plan,p,source,profile,selector)
}
# Internal only: plan and p belong to the same locally validated source context.
sl_w1d4_core_validated <- function(plan,p,source,profile,selector) {
    need <- sl_w1b_need
    need(identical(p$source_sha256,plan$source_sha256)&&identical(p$study,plan$study),
         'GENERATOR_CONTEXT','procedure contracts and roster must share source and study')
    selector <- sl_5e_selector_check(selector)
    i <- which(vapply(plan$tasks,function(t)identical(t$selector,selector),logical(1)))
    need(length(i)==1L,'UNREGISTERED_UNIT','selector not in qualification roster')
    task <- plan$tasks[[i]]; l <- plan$laws[[selector$scenario]]; reg <- plan$registry
    rec <- sl_5a_lookup(reg,task$request$address)
    need(identical(rec$request,task$request),'GENERATOR_ALLOCATION','allocation mismatch')
    cursor <- sl_5b_open(reg,task$request$address,l$law$contract)
    sample <- sl_5c_sample(reg,cursor,l$law,l$count,profile)
    sl_w1d4_finish_validated(p,source,profile,selector,task,l,sample)
}
# Internal only: locally reconstructed law, task and sample share custody.
sl_w1d4_finish_validated <- function(p,source,profile,selector,task,l,sample) {
    need <- sl_w1b_need
    unit <- list(study=p$study,scenario=selector$scenario,replicate=selector$replicate)
    out <- list(schema='SimLang-W1D4-receipt-v0.1',unit=unit,source_sha256=p$source_sha256,task=task,sample=sample,methods=NULL,fixture=NULL,rows=NULL,status='GeneratorUnavailable',scope='registered_represented_observations',aggregation_authorized=FALSE,dispatch_authorized=FALSE)
    if(sample$status!='Available')return(out)
    need(identical(sample$payload$shape,list(l$count))&&length(sample$payload$items)==l$count,'GENERATOR_SAMPLE','sample extent mismatch')
    x <- vapply(sample$payload$items,function(a){
        z<-sl_a4_unhex(a$bits)
        need(identical(a$kind,'binary64')&&is.finite(z)&&identical(sl_a4_hex(z),a$bits),'GENERATOR_SAMPLE','invalid represented observation');z
    },numeric(1),USE.NAMES=FALSE)
    # W1D2 treats supplied binary64 inputs as exact *represented operands*.
    # Do not promote the stochastic transform to exact ideal-law evidence.
    # Preserve the original sampler receipt and explicit represented-only scope.
    methods <- sl_w1d2_realize_validated(p,source,profile,selector$scenario,selector$replicate,x)
    # This freshly constructed local candidate has not crossed an evidence boundary.
    # External receipts still undergo full deterministic reconstruction.
    fixture <- sl_w1d3_admit_validated(methods,p,selector$scenario)
    need(identical(unit,methods$unit)&&identical(unit,fixture$unit)&&identical(methods$observation$bits,as.list(vapply(sample$payload$items,function(a)a$bits,character(1),USE.NAMES=FALSE))),'GENERATOR_CUSTODY','observation or scientific unit mismatch')
    rows <- lapply(fixture$rows,function(m)lapply(m,function(r){
        list(unit=r$unit,port=r$port,role=r$role,status=sl_c3_admission_disposition(if(r$role$role=='Estimate')'registered_fixture_error'else'registered_fixture_membership',r$status,TRUE,identical(fixture$reference$status,'FixtureExactReference')),membership=r$membership,representation=r$representation,scope='represented_observation_procedure',custody='source_roster_sampler_reconstructed',ideal_law_exactness=FALSE)
    }))
    out$methods <- methods; out$fixture <- fixture; out$rows <- rows
    out$status <- if(all(vapply(rows,function(m)all(vapply(m,function(r)r$status=='RegisteredAdmitted',logical(1))),logical(1))))'RegisteredAdmitted'else'PartiallyWithheld'
    out
}
sl_w1d4_execute <- function(plan,source,profile,namespace,revision,metadata,selectors,selector) {
    sl_w1d4_plan_check(plan,source,profile,namespace,revision,metadata,selectors)
    sl_w1d4_core(plan,source,profile,namespace,revision,metadata,selector)
}
sl_w1d4_check <- function(receipt,plan,source,profile,namespace,revision,metadata,selectors,selector) {
    sl_w1b_need(identical(receipt,sl_w1d4_execute(plan,source,profile,namespace,revision,metadata,selectors,selector)),'REGISTERED_REPLAY','receipt differs from separately registered unit replay')
    invisible(TRUE)
}
