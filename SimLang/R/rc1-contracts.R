# Book II L1–L4: exact mathematical identities and scoped realization records.
sl_rc1_registry_local <- function(rc2=FALSE) {
    legacy <- sl_c2_catalog()
    catalog <- if(rc2)sl_c2_catalog("common_probability")else legacy
    backend <- sl_d4_catalog(catalog)
    realized <- sl_c4_catalog(catalog)
    sampler_profiles <- sl_c2_sampler_registry()
    probability_profiles <- if(rc2)sl_rc2_sampler_profiles(rows=TRUE)else list()
    rows <- lapply(names(catalog),function(k){
        spec <- catalog[[k]]
        implementation <- backend[[k]]$backend
        if(spec$form=="call" && spec$id %in% c("sd","quantile","interval"))
            implementation <- "R-W1C-composition-r1"
        key <- sl_key("operation",k,spec$revision)
        sampling <- Filter(function(x)identical(x$key,key),sampler_profiles)
        row<-list(key=key,signature=spec,
            mathematically_recognized=TRUE,numerical_realization=implementation,
            registered_sampling=sampling,common_method_expression=k %in% names(realized)&&k %in% names(legacy),
            represented_preview=identical(spec$id,"interval"),
            scientific_admission="requires_separate_typed_procedure_contract",
            dispatch_authorized=FALSE)
        if(rc2){
            sampler<-probability_profiles[[spec$id]]
            if(!is.null(sampler)&&identical(sampler$key,key)){
                if(spec$id %in% sl_row_law_names)row$registered_sampling$ordered_rows<-sampler
                else{
                    row$registered_sampling$rc2_represented<-sampler
                    row$deterministic_law_operations<-sl_rc2_law_operations_local(spec$id)
                }
            }
            row$common_probability_expression<-k %in% names(realized) ||
                (spec$form=="call"&&spec$id %in% c("sd","quantile","indices",names(probability_profiles)))||
                (spec$form=="binder"&&spec$id %in% c("sum","product","expectation","probability"))
        }
        row
    })
    rows<-setNames(rows,names(catalog))
    if(!rc2)return(rows)
    signatures<-sl_c2_rc2s_signatures()
    scoped<-lapply(names(signatures),function(k){
        list(key=sl_key('operation',k,signatures[[k]]$revision),signature=signatures[[k]],
            mathematically_recognized=TRUE,numerical_realization='R-rc2s-native-r1',
            registered_sampling=list(),common_method_expression=FALSE,
            common_probability_expression=TRUE,represented_preview=FALSE,
            scientific_admission='requires_separate_typed_procedure_contract',dispatch_authorized=FALSE)
    })
    c(rows,setNames(scoped,names(signatures)))
}

sl_rc1_expression_contract_local <- function(contract,registry=sl_rc1_registry_local(rc2),rc2=FALSE) {
    lapply(contract$operations,function(o){
        r <- registry[[sl_i3_path(o$form,o$id)]]
        sl_c12a_need(!is.null(r) && identical(r$key$revision,o$revision) &&
            (if(rc2)r$common_probability_expression else r$common_method_expression),"RC1_REALIZATION",
            paste("operation has no compatible RC1 expression realization:",o$form,o$id,o$revision))
        r
    })
}

sl_rc1_scalar_target_local <- function(x,type,types) {
    # The target is a scenario function. Its context can be evaluation-only.
    env <- lapply(types,sl_c_binding,authorized=TRUE)
    refs <- lapply(names(types),function(n)sl_e_binding(list(n),n))
    expr <- sl_b_ungroup(x$expression)
    read <- sl_e_refs(expr,refs,catalog=sl_c_catalog())
    sl_c12a_need(!length(read$issues),"RC1_TARGET_SOURCE","explicit scenario factor references required")
    context <- types[unique(vapply(read$references,function(r)r$path[[1L]],character(1)))]
    contract <- sl_c_infer(expr,env)
    sl_rc1_expression_contract_local(contract)
    sl_c12a_need(sl_d_numeric_scalar(contract$type),"RC1_TARGET_TYPE","numeric scalar target required")
    target <- sl_d_target_contract("estimand",type,sl_ast_payload(x$expression),context,"scenario","original","scalar")
    target$rc1_expression <- contract
    sl_i3_canonical(target)
}

sl_rc1_operations_local <- function(reg,keys,observed,design,row=list(),inventory=FALSE,rc2=FALSE) {
    need <- sl_c12a_need
    # Scope follows the existing W2D operation syntax. Only observed and
    # explicitly public names are provisioned as operands.
    for(n in intersect(names(observed),unlist(design$public_requested,use.names=FALSE)))
        need(!length(keys),"RC1_SHARED_NAME","ambiguous observed and public names")
    public <- as.character(unlist(design$public_requested,use.names=FALSE))
    obs <- lapply(names(observed),function(n)list(form="observed",name=n,type=observed[[n]]$type))
    ctx <- lapply(public,function(n)list(form="context",name=n,type=design$types[[n]]))
    inputs <- c(setNames(obs,names(observed)),setNames(ctx,public))
    env <- lapply(inputs,function(a)sl_c_binding(a$type,authorized=TRUE))
    dimensions <- if(rc2)setNames(lapply(ctx,function(a)sl_b_dim_binding(a$type$domain,row[[a$name]],TRUE)),public)else list()
    refs <- lapply(names(inputs),function(n)sl_e_binding(list(n),n))
    ops <- lapply(unname(keys),function(key){
        definition <- sl_reg_get(reg,key,"operation")$payload
        body <- definition$body
        need(length(body)>0L && length(body)<=8L &&
            all(vapply(body,function(s)identical(s$tag,"output"),logical(1))),
            "RC1_SHARED_SCOPE","one to eight declared mathematical outputs per operation")
        names(body) <- vapply(body,function(s)s$name,character(1))
        need(!anyDuplicated(names(body)),"RC1_SHARED_PORT","distinct declared mathematical outputs required")
        ports <- lapply(body,function(s){
            type <- sl_b_type(s$type,dimensions,inventory=rc2&&inventory)
            structured <- rc2&&type$kind=="array"&&type$domain=="Real"&&length(type$dimensions)%in%1:2
            need(sl_d_numeric_scalar(type)||structured,"RC1_SHARED_CARRIER","ordinary numeric shared output required")
            if(structured&&all(vapply(type$dimensions,function(d)d$status=="satisfied",logical(1))))
                type <- sl_d_fixed_array_type(sl_c_type("Real",lapply(sl_c4_shape(type),sl_c_dim)))
            read <- sl_e_refs(s$expression,refs,catalog=if(rc2)sl_rc2_catalog_local()else sl_c_catalog())
            need(!length(read$issues),"RC1_SHARED_ACCESS","only observed or declared public inputs are available")
            inferred <- sl_c_infer(s$expression,env,
                catalog=if(rc2)sl_rc2_catalog_local()else sl_c_catalog(),dimensions=dimensions)
            sl_rc1_expression_contract_local(inferred,rc2=rc2)
            compatible <- identical(type,inferred$type) || (structured&&sl_b_type_same(type,inferred$type)$status=="satisfied") || (structured&&inventory&&
                inferred$type$kind=="array"&&length(inferred$type$dimensions)==length(type$dimensions))
            need(compatible,"RC1_SHARED_CARRIER","declared and inferred shared port types must agree")
            used <- unique(vapply(read$references,function(r)r$path[[1L]],character(1)))
            if(structured)used <- union(used,sl_b_dim_names(s$type))
            list(port=list(producer=key,output=s$name),type=type,inputs=inputs[used],
                contract=inferred,syntax=s)
        })
        list(owner=key,ports=ports)
    })
    setNames(ops,vapply(unname(keys),sl_key_token,character(1)))
}

sl_rc1_estimate_contract_local <- function(source,inv,method) {
    active <- if(is.null(method$inference))length(method$ports)else
        sum(vapply(method$ports,function(p)!identical(p$active,FALSE),logical(1)))
    sl_c12a_need(active>0L && active<=8L,
        "RC1_ESTIMATE_PORTS","one to eight estimate ports required")
    list(schema="SimLang-RC1-estimate-contract-v1",source_sha256=sl_m1_source_hash(source),
        invocation=inv$owner,definition=inv$definition,
        ports=lapply(method$ports,function(p)list(port=p$port,target=p$target,
            expression_sha256=sl_w1e4_hash(p$syntax))),
        basis="typed_source_authored_estimator",calibration="not_established")
}

sl_rc1_static_local <- function(source,profile,namespace,revision,study) {
    ds <- sl_parse(source,profile,"module")$tree$declarations
    selected <- Filter(function(d)identical(d$tag,"study_declaration") &&
        (is.null(study)||identical(d$name,study)),ds)
    sl_c12a_need(length(selected)==1L,"RC1_STUDY","one selected native study required")
    selected <- selected[[1L]]
    generate <- Filter(function(d)identical(d$tag,"generate"),selected$body)
    sl_c12a_need(length(generate)==1L && length(generate[[1L]]$body)==2L &&
        identical(generate[[1L]]$body[[1L]]$tag,"draw"),
        "RC1_GENERATOR","one inline draw followed by its observation declaration required")
    draw <- generate[[1L]]$body[[1L]]
    law <- sl_b_ungroup(draw$law)
    m2 <- sl_f_call(law,"MVNormal",2L)
    sl_c12a_need(m2 || sl_f_call(law,"Normal",2L),"RC1_LAW","registered scalar or bivariate Normal law required")
    if(m2)sl_m2_generation_witness_local(profile,draw)
    sl_c16a_elaborate(source,profile,namespace,revision,selected$name,m1=TRUE,m2=m2,rc1=TRUE)
}
