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
        supplied[[k]] <- sl_c7_confidence_metadata_entry_local(e,port,expected[[k]]$target)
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
  sl_w1b_need(role$role %in% c('Estimate','ConfidenceSet','TestDecision','StandardError'),
      'PROCEDURE_ROLE','registered scoped procedure role required')
  q<-role$qualifiers
  list(role=role,port=q$port,producer=q$port$producer,target=role$identity,
       procedure=if(role$role=='ConfidenceSet')q$procedure else if(role$role=='TestDecision')q$test else q$port$producer,
       level=q$level,nominal_only=!is.null(q$level),calibration_established=FALSE,
       scientific_admission=FALSE,dispatch_authorized=FALSE)
}

# E5B: share the nominal metadata validation with the original W1D
# route. A declared level is not a calibration or admission statement.
sl_c7_confidence_metadata_entry_local <- function(e,port,target){
    need<-sl_w1b_need
    sl_i3_fields(e,c('port','target','level','representation','basis'))
    need(identical(sl_key_check(e$target),sl_key_check(target)),'PROCEDURE_TARGET','target mismatch')
    need(is.character(e$level)&&length(e$level)==1L&&!is.na(e$level),'PROCEDURE_LEVEL','exact decimal text required')
    level<-sl_d_level(e$level)
    need(identical(e$representation,'closed_interval'),'PROCEDURE_REPRESENTATION','only closed intervals in initial profile')
    list(port=port,target=target,procedure=port$producer,level=level,representation=e$representation,basis=sl_i3_id(e$basis))
}
# E5A: one source-bound estimator procedure per invocation, with explicit
# named output specification. Compose the existing C1 target/input/port
# and E2 information capabilities, not a second estimator engine.
sl_c7_estimator_contracts_local <- function(source,profile,namespace,revision,study,metadata,
        oracle_grants=list(),known_grants=list(),max_rows=256L,confidence_metadata=NULL){
    need<-sl_c12a_need
    z<-sl_c7_information_policy_local(source,profile,namespace,revision,study,oracle_grants,known_grants,max_rows,confidence_metadata)
    q<-z$ordinary$dependency$elaboration$ports;reg<-q$registry;sk<-q$inputs$structural$study
    sha<-digest::digest(source,algo='sha256',serialize=FALSE)
    sl_i3_fields(metadata,c('schema','source_sha256','study','entries'))
    need(identical(metadata$schema,'SimLang-C7-estimator-metadata-v0.1')&&
        identical(metadata$source_sha256,sha)&&identical(sl_key_check(metadata$study),sl_key_check(sk))&&
        is.list(metadata$entries)&&is.null(names(metadata$entries)),
        'ESTIMATOR_METADATA','exact source/study-bound estimator declarations required')
    token<-sl_c3_procedure_port_token
    expected<-list();owners<-list()
    for(m in q$inventory)for(o in m$ports){
        k<-token(o$port);expected[[k]]<-o;owners[[k]]<-m
    }
    need(length(expected)>0L,'ESTIMATOR_PROFILE','at least one registered estimate port required')
    records<-list()
    for(e in metadata$entries){
        sl_i3_fields(e,c('port','target','definition','basis'))
        sl_i3_fields(e$port,c('producer','output'))
        port<-sl_d_port(reg,e$port$producer,e$port$output);k<-token(port)
        need(k %in% names(expected)&&!k %in% names(records),'ESTIMATOR_PORT','unexpected or duplicate estimate port')
        o<-expected[[k]];m<-owners[[k]]
        need(identical(sl_key_check(e$target),sl_key_check(o$target)),'ESTIMATOR_TARGET','exact declared target required')
        need(identical(sl_key_check(e$definition),sl_key_check(m$definition)),'ESTIMATOR_DEFINITION','exact procedure definition required')
        records[[k]]<-list(port=port,target=o$target,definition=m$definition,basis=sl_i3_id(e$basis))
        if(!is.null(o$confidence))records[[k]]$confidence<-o$confidence
        if(!is.null(o$standard_error))records[[k]]$standard_error<-o$standard_error
    }
    need(setequal(names(records),names(expected)),'ESTIMATOR_MISSING','complete named estimate port inventory required')
    records<-records[names(expected)]
    graph<-z$ordinary$dependency$analysis$graph
    method_contract<-function(m,scenario=NULL){
        mk<-sl_key_token(m$owner)
        nodes<-names(Filter(function(n)!is.null(n$consumer)&&identical(sl_key_token(n$consumer),mk),graph$nodes))
        access<-z$access[nodes];need(length(access)==length(nodes),'ESTIMATOR_ACCESS','complete consumer access records required')
        permitted<-all(vapply(access,function(a)a$status %in% c('authorized','no_external_information'),logical(1)))
        regime<-z$identity$regimes[[mk]]
        outs<-lapply(m$ports,function(o){
            k<-token(o$port);n<-sl_i3_path(mk,'port',o$port$output)
            need(n %in% nodes&&!is.null(z$access[[n]]),'ESTIMATOR_ACCESS','exact output dependency node required')
            a<-z$access[[n]]
            proc<-if(is.null(o$role))NULL else sl_c3_procedure_role(reg,o$role)
            if(!is.null(proc)){
                need(identical(proc$port,sl_i3_canonical(o$port))&&identical(sl_key_check(proc$producer),sl_key_check(m$owner))&&
                    identical(sl_key_check(proc$target$key),sl_key_check(o$target)),
                    'ESTIMATOR_ALIGNMENT','registered output identity differs')
            }
            list(specification=records[[k]],carrier=o$expression$contract$type,syntax=o$syntax,
                role=o$role,procedure=proc,information_origins=z$information_origins[[n]],access=a$status,
                validation='exact_role_carrier_port_and_target_required',realized_value=NULL,admitted=FALSE)
        })
        ident<-list(schema='SimLang-C7-estimator-procedure-v0.1',study=sk,source_sha256=sha,
            invocation=m$owner,definition=m$definition,
            input_declarations=lapply(m$inputs,function(x)list(formal=x$formal,source=x$actual$source)),
            output_specifications=lapply(outs,function(o)o$specification),
            information_regime=if(is.null(regime))NULL else regime$regime_id)
        # No applicability or numerical success assertion inferred from
        # interface authorization. Configuration uses only declared actuals.
        list(identity=ident,procedure_id=sl_w1e4_hash(ident),scenario=scenario,
            inputs=m$inputs,configuration=lapply(m$inputs,function(x)x$actual$source),
            applicability='Unresolved',information_status=if(permitted)'ConditionalInterfaceAuthorized'else'BlockedInformationAccess',
            information_access=access,outputs=outs,scientific_admission=FALSE,runnable=FALSE)
    }
    inventory<-lapply(q$inventory,method_contract)
    scenarios<-lapply(names(q$scenarios),function(id){
        out<-lapply(q$scenarios[[id]]$methods,method_contract,scenario=id)
        for(k in names(out))need(identical(out[[k]]$procedure_id,inventory[[k]]$procedure_id),
            'ESTIMATOR_IDENTITY','scenario must preserve registered procedure identity')
        out
    })
    names(scenarios)<-names(q$scenarios)
    identity<-list(schema='SimLang-C7-estimator-contracts-v0.1',study=sk,source_sha256=sha,
        software_sha256=digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE),
        information_capability=z$capability_id,metadata=records,
        procedures=lapply(inventory,function(m)m$procedure_id))
    list(identity=identity,contract_id=sl_w1e4_hash(identity),registry=reg,information=z,
        inventory=inventory,scenarios=scenarios,scientific_admission=FALSE,authorization_granted=FALSE,
        runnable=FALSE,dispatch_authorized=FALSE)
}
sl_c7_estimator_contracts_check_local <- function(candidate,source,profile,namespace,revision,study,metadata,
        oracle_grants=list(),known_grants=list(),max_rows=256L,confidence_metadata=NULL){
    sl_c12a_need(identical(candidate,sl_c7_estimator_contracts_local(source,profile,namespace,revision,study,
        metadata,oracle_grants,known_grants,max_rows,confidence_metadata)),'ESTIMATOR_REPLAY','exact estimator contract reconstruction required')
    invisible(TRUE)
}
