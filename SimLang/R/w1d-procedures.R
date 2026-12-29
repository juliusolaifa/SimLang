# W1D1: explicit source-bound nominal metadata, not calibration or admission.
sl_w1d1_contracts <- function(source, profile, namespace, revision, metadata) {
    need <- sl_w1b_need
    need(is.raw(source), 'PROCEDURE_SOURCE', 'raw source required')
    z <- sl_w1b_ir(source,profile,namespace,revision)
    r <- z$ir$rho; s <- z$semantic$structure
    sl_c3_procedure_metadata(source,z$ir$s,metadata,'confidence')
    expected <- list()
    token <- sl_c3_procedure_port_token
    for(m in s$methods) for(o in m$outputs) if(o$role=='ConfidenceSet') {
        k <- token(o$port); expected[[k]] <- o
    }
    supplied <- list()
    for(e in metadata$entries) {
        sl_i3_fields(e,c('port','target','level','representation','basis'))
        sl_i3_fields(e$port,c('producer','output'))
        port <- sl_d_port(r,e$port$producer,e$port$output); k <- token(port)
        need(k %in% names(expected) && !k %in% names(supplied),'PROCEDURE_PORT','unexpected or duplicate confidence port')
        need(identical(sl_key_check(e$target),expected[[k]]$target),'PROCEDURE_TARGET','target mismatch')
        need(is.character(e$level)&&length(e$level)==1L&&!is.na(e$level),'PROCEDURE_LEVEL','exact decimal text required')
        level <- sl_d_level(e$level)
        need(identical(e$representation,'closed_interval'),'PROCEDURE_REPRESENTATION','only closed intervals in initial profile')
        basis <- sl_i3_id(e$basis)
        supplied[[k]] <- list(port=port,target=expected[[k]]$target,procedure=port$producer,level=level,representation=e$representation,basis=basis)
    }
    need(length(supplied)==length(expected)&&all(names(expected) %in% names(supplied)),'PROCEDURE_MISSING','every confidence port requires explicit metadata')
    # Canonical order is the source order, not the metadata submission order.
    supplied <- setNames(lapply(names(expected),function(k)supplied[[k]]),names(expected))
    scenarios <- lapply(z$scenarios,function(sc){
        roles <- lapply(sc$ports,function(m)lapply(m,function(o){
            p <- sl_d_instance_check(r,o$target_instance)
            q <- list(port=o$port,scale=p$scale,coordinates=p$coordinates)
            if(o$role=='ConfidenceSet') {
                c <- supplied[[token(o$port)]]
                q <- c(q,list(procedure=c$procedure,level=sl_d_level_literal(c$level),representation=c$representation))
                carrier <- sl_d_set_type(p$carrier)
            } else {
                need(o$role=='Estimate','PROCEDURE_ROLE','unsupported role')
                # W1B profile requires scalar estimate. Require known type here.
                sm <- z$semantic$scenarios[[match(sc$id,vapply(z$semantic$scenarios,function(x)x$id,character(1)))]]
                method <- names(s$methods)[vapply(s$methods,function(x)identical(x$key,o$port$producer),logical(1))]
                need(length(method)==1L,'PROCEDURE_PORT','method identity mismatch')
                carrier <- sm$methods[[method]]$outputs[[o$port$output]]$expression$type
                need(!is.null(carrier)&&sl_d_numeric_scalar(carrier),'PROCEDURE_ROLE','known scalar estimate type required')
            }
            role <- sl_d_role(r,o$role,o$target_instance,carrier,q)
            sl_d_role_check(r,role); role
        }))
        list(id=sc$id,roles=roles)
    })
    list(schema='SimLang-W1D1-procedures-v0.1',status='declared_procedure_candidate',source_sha256=metadata$source_sha256,study=z$ir$s,metadata=supplied,scenarios=scenarios,static=z,calibration='not_established',admission='not_established',runnable=FALSE,dispatch_authorized=FALSE)
}
sl_w1d1_check <- function(candidate,source,profile,namespace,revision,metadata) {
    sl_w1b_need(identical(candidate,sl_w1d1_contracts(source,profile,namespace,revision,metadata)),'PROCEDURE_REPLAY','procedure candidate differs from reconstruction')
    invisible(TRUE)
}

# C3.2: shared source-bound nominal procedure metadata. Preserve legacy error
# codes and checks; this is not a calibration, input realization or admission.
sl_c3_procedure_profiles <- function(){
  list(confidence=list(schema='SimLang-W1D1-metadata-v0.1',role='ConfidenceSet',
       source_code='PROCEDURE_SOURCE',sequence_code='PROCEDURE_METADATA',
       source_message='metadata must bind exact source and study revision',
       sequence_message='entry sequence required',calibration=FALSE,admission=FALSE),
       hypothesis=list(schema='SimLang-W2B1-metadata-v0.1',role='TestDecision',
       source_code='TEST_METADATA',sequence_code='TEST_METADATA',
       source_message='exact source-bound nominal test metadata required',
       sequence_message='exact source-bound nominal test metadata required',calibration=FALSE,admission=FALSE))
}
sl_c3_procedure_metadata <- function(source,study,metadata,kind){
  profiles<-sl_c3_procedure_profiles()
  sl_w1b_need(is.character(kind)&&length(kind)==1L&&!is.na(kind)&&kind %in% names(profiles),
       'PROCEDURE_PROFILE','exact registered nominal procedure profile required')
  p<-profiles[[kind]]
  sl_i3_fields(metadata,c('schema','source_sha256','study','entries'))
  sl_w1b_need(identical(metadata$schema,p$schema)&&
       identical(metadata$source_sha256,digest::digest(source,algo='sha256',serialize=FALSE))&&
       identical(sl_key_check(metadata$study),study),p$source_code,p$source_message)
  sl_w1b_need(is.list(metadata$entries)&&is.null(names(metadata$entries)),p$sequence_code,p$sequence_message)
  invisible(TRUE)
}
sl_c3_procedure_port_token <- function(port)sl_i3_path(sl_key_token(port$producer),port$output)
# Discover existing roles without a second role/target/producer authority.
# The existing role checker verifies carrier, scope, and nominal qualifiers.
sl_c3_procedure_role <- function(reg,role){
  sl_d_role_check(reg,role)
  sl_w1b_need(role$role %in% c('Estimate','ConfidenceSet','TestDecision'),
      'PROCEDURE_ROLE','registered scoped procedure role required')
  q<-role$qualifiers
  list(role=role,port=q$port,producer=q$port$producer,target=role$identity,
       procedure=if(role$role=='ConfidenceSet')q$procedure else if(role$role=='TestDecision')q$test else q$port$producer,
       level=q$level,nominal_only=!is.null(q$level),calibration_established=FALSE,
       scientific_admission=FALSE,dispatch_authorized=FALSE)
}
