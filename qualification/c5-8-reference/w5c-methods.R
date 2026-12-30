# W5C2: same-build deterministic verification of retained method results.
# Replaying the method is qualification, not an efficiency claim. Destination
# roles are separately elaborated; no transplant, evaluation or admission.
sl_w5c2_values_local <- function(p,source,profile,scenario,replicate,observation,selected_methods=NULL){
    need<-sl_w1b_need
    need(identical(observation$identity$status,'Available')&&
        identical(observation$identity$data_signature_sha256,p$rows[[scenario]]$data_sha256),
        'EXT_METHOD_OBSERVATION','available compatible represented observation required')
    bits<-vapply(observation$sample$payload$items,function(x)x$bits,character(1),USE.NAMES=FALSE)
    x<-vapply(bits,sl_a4_unhex,numeric(1),USE.NAMES=FALSE)
    need(length(x)==p$rows[[scenario]]$count&&all(is.finite(x))&&
        identical(vapply(x,sl_a4_hex,character(1),USE.NAMES=FALSE),bits),
        'EXT_METHOD_BITS','canonical finite observation required')
    z<-sl_w1d2_realize_validated(p$procedures,source,profile,scenario,replicate,x,selected_methods)
    need(identical(z$observation$bits,as.list(bits)),'EXT_METHOD_CUSTODY','method observation mismatch')
    z
}
sl_w5c2_projection_local <- function(p,scenario,method,candidate){
    need<-sl_w1b_need
    m<-candidate$methods[[method]];spec<-p$rows[[scenario]]$methods[[method]]
    need(!is.null(m)&&!is.null(spec)&&identical(names(m$outputs),names(spec$roles)),
        'EXT_METHOD_OUTPUT','source-bound output inventory required')
    out<-lapply(names(m$outputs),function(n){
        a<-m$outputs[[n]];role<-spec$roles[[n]]
        sl_d_role_check(p$procedures$static$ir$rho,role)
        need(identical(a$role,role)&&identical(a$port,role$qualifiers$port)&&identical(a$unit,candidate$unit),
            'EXT_METHOD_ROLE','revision-specific role and port required')
        if(a$status!='Available')return(list(status=a$status,role=role$role,value=NULL))
        v<-a$result$outcome
        need(identical(sl_i3_canonical(v$type),role$carrier)||identical(v$type,role$carrier),
            'EXT_METHOD_CARRIER','aligned represented carrier required')
        if(role$role=='Estimate'){
            need(length(v$payload$items)==1L&&identical(v$payload$items[[1L]]$kind,'binary64'),
                'EXT_METHOD_ESTIMATE','scalar represented estimate required')
            value<-list(bits=v$payload$items[[1L]]$bits)
        }else{
            need(identical(role$role,'ConfidenceSet')&&identical(v$payload$kind,'closed_interval'),
                'EXT_METHOD_INTERVAL','represented closed interval required')
            value<-list(lower_bits=v$payload$lower_bits,upper_bits=v$payload$upper_bits)
        }
        list(status='Available',role=role$role,value=value)
    })
    setNames(out,names(m$outputs))
}
sl_w5c2_origin_local <- function(ctx,source,profile,slot,method){
    p<-ctx$origin;obs<-sl_w5c1_origin_local(ctx,slot);u<-obs$identity$unit
    need<-sl_w1b_need
    need(method %in% names(p$rows[[u$scenario]]$methods),'EXT_METHOD_NAME','origin method required')
    candidate<-sl_w5c2_values_local(p,source,profile,u$scenario,u$replicate,obs)
    projection<-sl_w5c2_projection_local(p,u$scenario,method,candidate)
    id<-list(schema='SimLang-W5C2-method-receipt-v0.1',owner_contract=p$contract_id,
        unit=u,method=method,method_signature_sha256=p$rows[[u$scenario]]$methods[[method]]$sha256,
        observation_receipt_id=obs$receipt_id,observation_sha256=sl_w1e4_hash(obs$sample$payload),
        candidate_sha256=sl_w1e4_hash(candidate),projection_sha256=sl_w1e4_hash(projection))
    list(identity=id,receipt_id=sl_w1e4_hash(id),observation=obs,candidate=candidate,projection=projection,
        scientific_admission=FALSE,dispatch_authorized=FALSE)
}
sl_w5c2_link_local <- function(ctx,old_source,new_source,profile,scenario,replicate,method,receipt){
    need<-sl_w1b_need;p<-ctx$destination
    obs<-sl_w5c1_link_local(ctx,scenario,replicate,receipt$observation)
    need(obs$observation_link_verified,'EXT_METHOD_OBSERVATION','verified available origin observation required')
    u<-obs$identity$origin_unit;slot<-obs$identity$allocation_record$slot
    dest<-p$rows[[scenario]]$methods[[method]]
    need(!is.null(dest),'EXT_METHOD_NAME','destination method required')
    candidates<-ctx$origin$rows[[u$scenario]]$methods
    ix<-which(vapply(candidates,function(x)identical(x$signature,dest$signature),logical(1)))
    need(length(ix)==1L,'EXT_METHOD_SIGNATURE','unique exact compatible origin procedure required')
    old_method<-names(candidates)[[ix]]
    expected<-sl_w5c2_origin_local(ctx,old_source,profile,slot,old_method)
    need(identical(receipt,expected),'EXT_METHOD_REPLAY','retained method receipt differs from exact origin replay')
    dest_candidate<-sl_w5c2_values_local(p,new_source,profile,scenario,replicate,receipt$observation)
    dest_projection<-sl_w5c2_projection_local(p,scenario,method,dest_candidate)
    available<-all(vapply(receipt$projection,function(x)x$status=='Available',logical(1)))&&
        all(vapply(dest_projection,function(x)x$status=='Available',logical(1)))
    same<-identical(receipt$projection,dest_projection)
    need(!available||same,'EXT_METHOD_VALUE','available represented outputs differ across revisions')
    id<-list(schema='SimLang-W5C2-method-link-v0.1',plan_id=ctx$plan$plan_id,
        observation_link_id=obs$link_id,origin_receipt_id=receipt$receipt_id,origin_unit=u,
        destination_contract=p$contract_id,destination_unit=dest_candidate$unit,destination_method=method,
        method_signature_sha256=dest$sha256,destination_roles=dest$roles,
        projection_sha256=sl_w1e4_hash(dest_projection),
        status=if(available&&same)'VerifiedMethodLink'else'MethodLinkWithheld')
    list(identity=id,link_id=sl_w1e4_hash(id),receipt=receipt,observation_link=obs,
        destination_candidate=dest_candidate,destination_projection=dest_projection,
        method_link_verified=available&&same,scientific_admission=FALSE,
        aggregation_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w5c2_verify <- function(plan,old_source,new_source,profile,namespace,old_revision,new_revision,scenario,replicate,method,receipt){
    ctx<-sl_w5c1_context(plan,old_source,new_source,profile,namespace,old_revision,new_revision)
    sl_w5c2_link_local(ctx,old_source,new_source,profile,scenario,replicate,method,receipt)
}
