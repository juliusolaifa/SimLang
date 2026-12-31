# Book II Ch. 10: registered qualified calls through the existing trusted fit.
sl_rc2_adapter_registry_local <- function() {
    version<-as.character(utils::packageVersion("stats"))
    fingerprint<-function(f)sl_w1e4_hash(list(formals=paste(deparse(formals(f)),collapse="\n"),
        body=paste(deparse(body(f)),collapse="\n")))
    pkg<-digest::digest(file=system.file("DESCRIPTION",package="stats"),algo="sha256",serialize=FALSE)
    implementation<-list(glm=fingerprint(stats::glm),glm_fit=fingerprint(stats::glm.fit),
        make_link=fingerprint(stats::make.link))
    glm<-function(family,link,construct){
        list(id="stats::glm",revision="r1",key=sl_i3_path("stats::glm",family,link,"r1"),
            package="stats",version=version,package_fingerprint=pkg,
            implementation=c(implementation,list(family=fingerprint(construct))),
            formula="y ~ x",columns=list("x","y"),coefficient="x",
            family=family,link=link,options=list(maxit=50L,epsilon="1e-10",na_action="na.fail"),
            response=if(family=="binomial")"exact_binary"else"exact_nonnegative_count",
            target="conditional_link_slope",runtime_scope="finite_full_rank_intercept_and_slope",
            custody="ordinary_authorized_observed_only",scientific_admission=FALSE)
    }
    entries<-list(binomial=glm("binomial","logit",stats::binomial),
        poisson=glm("poisson","log",stats::poisson))
    if(requireNamespace("MASS",quietly=TRUE)){
        historic<-sl_w3d3_registry()$identity$entries
        entries$lm<-historic[[1L]]
        entries$rlm<-historic[[2L]]
    }
    # Installed, fingerprinted package data may register another built-in
    # link for the same fitting boundary. Source cannot supply registrations.
    path<-sl_installed_resource("adapters","binomial-links.tsv")
    registered<-grep("  inst/adapters/binomial-links[.]tsv$",readLines(sl_installed_manifest()),value=TRUE)
    sl_w1b_need(length(registered)==1L&&identical(substr(registered,1L,64L),
        digest::digest(file=path,algo="sha256",serialize=FALSE)),
        "RC2_ADAPTER_REGISTRY","installed adapter registration bytes differ from the package manifest")
    links<-utils::read.delim(path,
        colClasses="character",quote="",comment.char="")
    sl_w1b_need(identical(names(links),c("registration","link"))&&nrow(links)<=4L&&
        all(grepl("^binomial_[a-z]+$",links$registration))&&
        all(links$link%in%c("probit","cloglog","cauchit"))&&
        !anyDuplicated(links$registration)&&!anyDuplicated(links$link),
        "RC2_ADAPTER_REGISTRY","bounded installed binomial link registrations required")
    for(i in seq_len(nrow(links)))
        entries[[links$registration[[i]]]]<-glm("binomial",links$link[[i]],stats::binomial)
    entries
}

sl_rc2_glm_registration_local <- function(registry,family,link) {
    keys<-names(Filter(function(a)identical(a$id,"stats::glm")&&
        identical(a$family,family)&&identical(a$link,link),registry))
    sl_w1b_need(length(keys)==1L,"RC2_ADAPTER_CONFIGURATION","exact installed family and link registration required")
    keys[[1L]]
}

sl_rc2_adapter_call_local <- function(x,registry) {
    a<-sl_b_ungroup(x)
    if(a$tag!="call"||a$callee$tag!="qualified")return(NULL)
    need<-sl_c12a_need
    id<-paste0(a$callee$namespace,"::",a$callee$name)
    args<-a$arguments
    expected<-if(id=="stats::glm")c("data","family","link")else "data"
    need(id%in%c("stats::glm","stats::lm","MASS::rlm")&&length(args)==length(expected)+1L&&
        is.null(args[[1L]]$name)&&identical(vapply(args[-1L],function(b)if(is.null(b$name))""else b$name,character(1)),expected),
        "RC2_ADAPTER_CONTRACT","registered exact formula and named adapter configuration required")
    formula<-sl_b_ungroup(args[[1L]]$expression)
    data<-sl_b_ungroup(args[[2L]]$expression)
    need(sl_f_call(formula,"RFormula",1L)&&is.null(formula$arguments[[1L]]$name)&&
        identical(sl_b_ungroup(formula$arguments[[1L]]$expression)$value,"y ~ x")&&
        sl_f_call(data,"data",2L)&&all(vapply(data$arguments,function(b)is.null(b$name),logical(1))),
        "RC2_ADAPTER_CONTRACT","literal controlled formula and exact x/y columns required")
    columns<-lapply(data$arguments,function(b)sl_b_ungroup(b$expression))
    need(identical(lapply(columns,function(b)b$tag),list("name","name"))&&
        identical(lapply(columns,function(b)b$name),list("x","y")),
        "RC2_ADAPTER_CONTRACT","the registered formula requires explicitly bound x and y")
    key<-if(id=="stats::glm"){
        family<-sl_b_ungroup(args[[3L]]$expression)
        link<-sl_b_ungroup(args[[4L]]$expression)
        need(identical(family$tag,"string")&&identical(link$tag,"string"),
            "RC2_ADAPTER_CONFIGURATION","literal family and link required")
        sl_rc2_glm_registration_local(registry,family$value,link$value)
    }else a$callee$name
    entry<-registry[[key]]
    need(!is.null(entry)&&identical(entry$id,id),"RC2_ADAPTER_REGISTRY","exact trusted adapter registration required")
    list(key=key,entry_sha256=sl_w1e4_hash(entry),columns=columns)
}

sl_rc2_coefficient_local <- function(a,fits) {
    a<-sl_b_ungroup(a)
    if(a$tag!="index"||!sl_f_call(sl_b_ungroup(a$object),"coef",1L))return(NULL)
    need<-sl_c12a_need
    call<-sl_b_ungroup(a$object)
    f<-sl_b_ungroup(call$arguments[[1L]]$expression)
    need(is.null(call$arguments[[1L]]$name)&&f$tag=="name"&&f$name%in%names(fits)&&length(a$selectors)==1L,
        "RC2_COEFFICIENT_SOURCE","exact previously bound fit required")
    select<-sl_b_ungroup(a$selectors[[1L]])
    need(select$tag=="string"&&identical(select$value,"x"),"RC2_COEFFICIENT_PORT","registered slope coefficient required")
    f
}

sl_rc2_static_adapter_expression_local <- function(a,types,refs,type=sl_c_type("Real")) {
    rr<-lapply(types,function(b)sl_e_refs(b,refs))
    sl_c12a_need(!any(lengths(lapply(rr,`[[`,"issues"))>0L),"RC2_ADAPTER_ACCESS",
        "each registered operand must name a declared binding")
    list(contract=sl_i3_canonical(list(schema="SimLang-I3C-expression-v0.1",syntax=sl_ast_payload(a),
        type=type,operations=list(),capabilities=list("trusted_regression_adapter"),
        binders=list(),obligations=list(),runnable=FALSE,status="static_contract_candidate")),
        references=list(references=unlist(lapply(rr,`[[`,"references"),recursive=FALSE,use.names=FALSE),issues=list()))
}

sl_rc2_glm_call_local <- function(entry,formula,data) {
    family<-if(entry$family=="binomial")stats::binomial(link=entry$link)else stats::poisson(link=entry$link)
    stats::glm(formula,data=data,family=family,na.action=stats::na.fail,
        control=stats::glm.control(maxit=50L,epsilon=1e-10),singular.ok=FALSE)
}

sl_rc2_adapter_access_local <- function(verified,key,name) {
    node<-sl_i3_path(sl_key_token(key),"local",name)
    ac<-verified$access[[node]]
    policy<-verified$policy
    sources<-setNames(policy$sources,vapply(policy$sources,function(s)s$id,character(1)))
    # The graph distinguishes value access from dependent typing. An exact
    # public extent may establish a shape without becoming fit data.
    edges<-Filter(function(e)identical(e$relation,"value"),verified$computational$graph$edges)
    parents<-split(vapply(edges,function(e)e$producer,character(1)),
        vapply(edges,function(e)e$consumer,character(1)))
    read<-function(n){
        if(n%in%names(sources))return(n)
        unique(as.character(unlist(lapply(parents[[n]],read),use.names=FALSE)))
    }
    operands<-read(node)
    sl_w1b_need(identical(ac$status,"authorized")&&!ac$access$oracle&&length(operands)>0L&&
        all(vapply(sources[operands],function(s)identical(s$class,"observed"),logical(1))),
        "RC2_ADAPTER_ACCESS","trusted adapter requires observed-only effective value operands")
    ac
}

sl_rc2_fit_operands_local <- function(entry,state) {
    lapply(c("x","y"),function(n){
        b<-state$env[[n]];r<-sl_e4_lookup(n,b$type,state$store)
        if(r$status!="Available"||(n=="y"&&!is.null(entry$family)&&entry$family!="gaussian"&&!sl_d4_exact(r)))return(NULL)
        sl_c4_values(r$outcome)
    })
}

sl_rc2_fit_from_state_local <- function(context,task,key,name,spec,state,observation_sha256) {
    ac<-sl_rc2_adapter_access_local(context$verified,key,name)
    entry<-context$plan$identity$trusted_adapters[[spec$key]]
    sl_w1b_need(!is.null(entry)&&identical(sl_w1e4_hash(entry),spec$entry_sha256),
        "RC2_ADAPTER_REGISTRY","exact planned dependency fingerprint required")
    if(isTRUE(spec$regression)){
        sl_m1_access_local(context,key,"input",spec$selector)
        b<-state$env[[spec$selector]]
        v<-sl_e4_lookup(spec$selector,b$type,state$store)
        sl_w1b_need(sl_d4_exact(v)&&identical(sl_row_family(sl_c4_values(v$outcome)),
            if(entry$family=="gaussian")"Normal"else"Poisson"),
            "REGRESSION_FAMILY","exact authorized selected model configuration required")
    }
    operands<-sl_rc2_fit_operands_local(entry,state)
    fit<-if(any(vapply(operands,is.null,logical(1))))list(status="Unresolved",reason="observed_operand_unavailable")else
        if(entry$revision%in%c("regression-r2","regression-inference-r1"))sl_regression_fit_local(entry,operands[[1L]],operands[[2L]])else
            sl_w3d3_fit_local(entry,operands[[1L]],operands[[2L]])
    if(isTRUE(spec$regression)&&!isTRUE(fit$regression))
        fit<-c(fit,list(regression=TRUE,estimated=entry$estimated,host_attempted=FALSE))
    id<-list(plan_id=task$plan_id,unit=task$unit,observation_sha256=observation_sha256,
        invocation=key,name=name,entry_sha256=spec$entry_sha256,information=ac$information,fit=fit)
    if(isTRUE(spec$regression))id$operands_sha256<-sl_w1e4_hash(operands)
    list(record=id,sha256=sl_w1e4_hash(id))
}

sl_rc2_coefficient_outcome_local <- function(fit,id) {
    v<-fit$record$fit;t<-sl_c_type("Real")
    if(v$status!="Available")return(sl_e4_record(sl_a4_unavailable(t,v$reason,
        sl_a4_provenance(id,"trusted_coefficient"),"trusted regression fit unavailable")))
    o<-sl_a4_realize(t,list(sl_a4_unhex(v$estimate_bits)),"native",id)
    o$provenance$origin<-"trusted_coefficient"
    sl_e4_record(o,exact=FALSE,proof=list(fit_sha256=fit$sha256),backend="R-trusted-regression-r1")
}
