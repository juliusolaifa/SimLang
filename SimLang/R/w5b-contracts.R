# W5B1: source-derived scientific compatibility candidates, not reuse admission.
# Existing W1 declaration registry, roles and evaluation contracts remain authoritative.
sl_w5b1_contracts <- function(source,profile,namespace,revision){
    need<-sl_w1b_need
    need(is.raw(source),'EXT_SOURCE','raw source required')
    namespace<-sl_i3_id(namespace);revision<-sl_i3_id(revision)
    st<-sl_w1b_structure(source,profile,namespace,revision)
    d<-st$ast$tree$declarations[[1L]];bs<-d$body;tags<-vapply(bs,function(a)a$tag,character(1))
    block<-function(t)bs[[match(t,tags)]]$body
    front<-sl_fixed_normal_design_local(block,'EXT')
    factors<-front$factors;fn<-front$factor_names;x<-front$draw;n<-front$count;tt<-front$target
    ms<-bs[tags=='inline_method'];mn<-vapply(ms,function(m)m$name,character(1))
    need(length(ms)>=1L&&length(ms)<=2L&&!anyDuplicated(mn),'EXT_METHODS','one or two distinct ordinary interval methods required')
    norm<-function(a){
        walk<-function(v){if(!is.list(v))return(if(is.character(v)&&identical(v,'\u00d7'))'*'else v);lapply(v,walk)}
        walk(sl_ast_payload(a))
    }
    expr<-function(s)sl_parse(charToRaw(enc2utf8(s)),profile,'expression')$tree
    same<-function(a,s)identical(norm(a),norm(expr(s)))
    specs<-lapply(ms,function(m){
        b<-m$body
        need(length(b)==5L&&all(vapply(b[1:3],function(a)a$tag=='binding'&&is.null(a$type),logical(1)))&&
            all(vapply(b[4:5],function(a)a$tag=='output',logical(1))),
            'EXT_METHOD','three locals, estimate and confidence output required')
        nn<-vapply(b,function(a)a$name,character(1))
        need(!anyDuplicated(c(nn,fn,x$name,tt$name,mn)),'EXT_METHOD_NAMES','distinct method interface required')
        q<-sl_b_ungroup(b[[3L]]$expression)
        need(sl_f_call(q,'quantile',2L),'EXT_CRITICAL','ordinary quantile required')
        fam<-sl_b_ungroup(q$arguments[[1L]]$expression)$callee$name
        if(identical(fam,'StudentT')){
            spec<-sl_fixed_student_specs_local(list(m),profile,fn,x,n,tt,mn)[[1L]]
            need(is.null(spec$guard)&&!is.null(spec$estimate),'EXT_STUDENT','unguarded Student estimate/interval required')
        }else{
            need(identical(fam,'Normal')&&same(b[[1L]]$expression,paste0('mean(',x$name,')'))&&
                same(b[[2L]]$expression,paste0('sd(',x$name,')'))&&same(q,'quantile(Normal(0, 1), 0.975)')&&
                same(b[[4L]]$expression,nn[1L])&&
                same(b[[5L]]$expression,paste0('interval(',nn[1],'-',nn[3],'*',nn[2],'/sqrt(',n,'),',nn[1],'+',nn[3],'*',nn[2],'/sqrt(',n,'))')),
                'EXT_NORMAL','registered ordinary Normal-quantile interval required')
            spec<-list(name=m$name,mean=nn[1L],spread=nn[2L],quantile=nn[3L],output=nn[5L],estimate=nn[4L],guard=NULL,
                locals=setNames(lapply(b[1:3],function(a)sl_ast_payload(a$expression)),nn[1:3]),
                interval=sl_ast_payload(b[[5L]]$expression),syntax=sl_ast_payload(m))
        }
        ports<-st$methods[[m$name]]$outputs
        need(length(ports)==2L&&identical(ports[[spec$estimate]]$role,'Estimate')&&
            identical(ports[[spec$output]]$role,'ConfidenceSet'),'EXT_PORT','aligned estimate and confidence roles required')
        spec$critical_family<-fam;spec
    });names(specs)<-mn
    need(!anyDuplicated(vapply(specs,function(a)a$critical_family,character(1))),
        'EXT_PROCEDURES','distinct critical families required')
    sha<-digest::digest(source,algo='sha256',serialize=FALSE)
    meta<-list(schema='SimLang-W1D1-metadata-v0.1',source_sha256=sha,study=st$study,
        entries=unname(lapply(specs,function(a)list(port=st$methods[[a$name]]$outputs[[a$output]]$port,
            target=st$target,level='0.95',representation='closed_interval',basis='source_symmetric_quantile_0.975'))))
    p<-sl_w1d1_contracts(source,profile,namespace,revision,meta)
    sem<-p$static$semantic;reg<-p$static$ir$rho;B<-sem$replication$replicates
    need(length(sem$scenarios)<=24L&&length(sem$scenarios)*as.double(B)<=12000&&
        all(vapply(sem$evaluations,function(a)a$operation %in% c('rmse','coverage'),logical(1))),
        'EXT_SCOPE','bounded fixed roster and marginal evaluations required')
    software<-digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE)
    # Scientific signatures deliberately exclude study revision, roster size,
    # and operational labels. Only this fully resolved restricted grammar is
    # compared; this is not a generic AST equivalence algorithm.
    rows<-lapply(seq_along(sem$scenarios),function(i){
        sc<-sem$scenarios[[i]];roles<-p$scenarios[[i]]
        need(sc$draw$count>=2L&&sc$draw$count<=100L,'EXT_COUNT','bounded sample extent')
        ids<-sort(names(factors),method='radix')
        design<-setNames(lapply(ids,function(k)list(type=factors[[k]]$type,exact=sc$design[[k]]$exact)),ids)
        data<-list(schema='SimLang-W5B1-data-semantics-v0.1',software_manifest_sha256=software,
            design=design,observed=x$name,public=n,generator=lapply(block('generate'),sl_ast_payload),
            count=sc$draw$count,carrier=sc$draw$type)
        target<-list(definition=sl_ast_payload(tt),context=design[front$mean],scale='original',coordinates='scalar')
        ms0<-lapply(specs,function(a){
            m<-list(schema='SimLang-W5B1-method-semantics-v0.1',data=data,target=target,procedure=a$syntax,
                information=list(observed=x$name,public=n,private_denied=sort(c(front$mean,front$sd),method='radix')),
                critical_family=a$critical_family,nominal_level='0.95')
            list(signature=m,sha256=sl_w1e4_hash(m),roles=roles$roles[[a$name]])
        })
        cohort<-list(study=p$study,source_sha256=sha,scenario=sc$id,population='eligible',
            eligibility='all_declared_outer_units_in_scenario',declared=B)
        ev<-sl_w1e1_evaluations_local(p,roles,cohort)
        list(scenario=sc$id,design=design,count=sc$draw$count,data_signature=data,data_sha256=sl_w1e4_hash(data),
            target=target,methods=ms0,evaluations=ev)
    });names(rows)<-vapply(rows,function(a)a$scenario,character(1))
    id<-list(schema='SimLang-W5B1-contract-v0.1',study=p$study,source_sha256=sha,namespace=namespace,revision=revision,
        software_manifest_sha256=software,replication=sem$replication,scenario_order=names(rows),
        rows_sha256=sl_w1e4_hash(rows),metadata_sha256=sl_w1e4_hash(meta))
    list(identity=id,contract_id=sl_w1e4_hash(id),rows=rows,metadata=meta,procedures=p,specs=specs,
        scientific_admission=FALSE,reuse_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w5b1_compare <- function(old,new,old_source,new_source,profile,namespace,old_revision,new_revision){
    need<-sl_w1b_need
    need(identical(old,sl_w5b1_contracts(old_source,profile,namespace,old_revision))&&
        identical(new,sl_w5b1_contracts(new_source,profile,namespace,new_revision)),
        'EXT_CONTRACT_REPLAY','both source-bound contracts required')
    a<-old$identity;b<-new$identity
    rows<-lapply(new$rows,function(y){
        ix<-which(vapply(old$rows,function(x)identical(x$data_signature,y$data_signature),logical(1)))
        need(length(ix)<=1L,'EXT_AMBIGUOUS','unique data semantics required')
        x<-if(length(ix))old$rows[[ix]]else NULL
        methods<-lapply(y$methods,function(m){
            mi<-sl_c5_method_signature_match(if(is.null(x))list()else x$methods,m,'EXT_AMBIGUOUS')
            list(status=if(length(mi))'ScientificCandidate'else'NewMethodRequired',
                origin_method=if(length(mi))names(x$methods)[mi]else NULL,method_sha256=m$sha256)
        })
        list(destination=y$scenario,origin=if(is.null(x))NULL else x$scenario,
            data_status=if(is.null(x))'NewDataRequired'else'ScientificCandidate',data_sha256=y$data_sha256,
            overlap=if(is.null(x))0L else min(a$replication$replicates,b$replication$replicates),
            methods=methods)
    })
    seed_match<-identical(a$replication$seed,b$replication$seed)
    data_candidates<-as.integer(sum(vapply(rows,function(r)r$overlap,integer(1))))
    method_candidates<-as.integer(sum(vapply(rows,function(r)as.integer(r$overlap*sum(vapply(r$methods,function(m)m$status=='ScientificCandidate',logical(1)))),integer(1))))
    id<-list(schema='SimLang-W5B1-compatibility-v0.1',origin_contract=old$contract_id,destination_contract=new$contract_id,
        seed_match=seed_match,rows=rows,data_candidates=data_candidates,method_candidates=method_candidates,
        status='ScientificCompatibilityCandidatesOnly',allocation_status='NotCompared',receipt_status='NotVerified')
    list(identity=id,comparison_id=sl_w1e4_hash(id),scientific_admission=FALSE,reuse_authorized=FALSE,dispatch_authorized=FALSE)
}

# C03: exact restricted scientific signature matching. No generic
# semantic equivalence, receipt verification or role transplantation.
sl_c5_method_signature_match <- function(origin_methods,destination_method,code='EXT_AMBIGUOUS'){
    ix<-which(vapply(origin_methods,function(x)identical(x$signature,destination_method$signature),logical(1)))
    sl_w1b_need(length(ix)<=1L,code,'unique compatible method semantics required')
    ix
}
