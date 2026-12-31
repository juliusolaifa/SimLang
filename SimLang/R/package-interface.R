# Package boundary only. No initialization or randomization at namespace load.
sl_installed_resource <- function(...) {
    root <- getNamespaceInfo(asNamespace("SimLang"), "path")
    path <- file.path(root, ...)
    if (!file.exists(path)) stop("SimLang required installed resource unavailable: ", path, call. = FALSE)
    path
}
sl_installed_profile <- function() {
    expected <- c(
        "compose.tsv" = "7d885aad2ee9fc9dfe199de563204700e17cb6928c037a3aacdf3c25d97f1495",
        "nfd.tsv" = "39e836fae7a7938c9d754aadd2aed405003be62c440f4cb3c4bd969f8be94c74",
        "nfkd.tsv" = "ab3cf45db92fa422a46240004816fd4be1985728188ccf51f88c40e2f59e1032",
        "properties.tsv" = "b3b43634dde9a25eabe11761d823cbe5ed4c032e2473f8e205a903cea47738a8")
    directory <- sl_installed_resource("unicode")
    for (name in names(expected)) {
        path <- sl_installed_resource("unicode", name)
        actual <- digest::digest(file = path, algo = "sha256", serialize = FALSE)
        if (!identical(actual, unname(expected[[name]]))) stop("SimLang Unicode resource integrity failure: ", name, call. = FALSE)
    }
    sl_profile(directory)
}
sl_installed_manifest <- function() {
    path <- sl_installed_resource("provenance", "integrated-source.sha256")
    expected <- readLines(sl_installed_resource("provenance", "manifest.sha256"), warn = FALSE)
    actual <- digest::digest(file = path, algo = "sha256", serialize = FALSE)
    if (!identical(actual, expected)) stop("SimLang software manifest integrity failure", call. = FALSE)
    path
}
# Native source interface; raw bytes are never evaluated as R code.
sl_read <- function(path) {
    if (!is.character(path) || length(path) != 1L || is.na(path) || !file.exists(path) || dir.exists(path)) stop("SimLang source file required", call. = FALSE)
    n <- file.info(path)$size
    if (is.na(n) || n > .Machine$integer.max) stop("SimLang source size unavailable or unsupported", call. = FALSE)
    readBin(path, "raw", n = n)
}
sl_parse_source <- function(source, mode = c("module", "expression"), max_depth = 100L) {
    if (!is.raw(source)) stop("SimLang raw source required; use sl_read()", call. = FALSE)
    sl_parse(source, sl_installed_profile(), match.arg(mode), max_depth)
}
sl_compile <- function(source, namespace, revision, study = NULL, capability = NULL) {
    if (!is.raw(source)) stop("SimLang raw source required; use sl_read()", call. = FALSE)
    if(!is.null(capability)){
        sl_w1b_need(sl_rc1_public_route_local(capability),"PUBLIC_CAPABILITY","unknown explicit compile capability")
        compile<-if(identical(capability,"common_probability"))sl_rc2_static_local else sl_rc1_static_local
        return(compile(source,sl_installed_profile(),namespace,revision,study))
    }
    if (is.null(study)) return(sl_f_elaborate(source, sl_installed_profile(), namespace, revision))
    # Explicit opt-in; never fall back after a common elaboration refusal.
    sl_c16a_elaborate(source, sl_installed_profile(), namespace, revision, study)
}

# C6.1 U01: scoped routes to existing scientific contract constructors.
# Registry entries describe the reference implementation, not new scientific
# operations or authorization. No wave name or study name selects a route.
sl_c6_validation_registry <- function(){
    caps<-c('static','normal_estimation','hypothesis','prediction','composition','custom_metric',
        'terminal_refusal','quadratic','support_recovery','regression_comparison','nested_bootstrap','sequential_precision','retained_origin')
    family<-c('static','normal',rep('fixed_common',5L),rep('structured_fixed',3L),rep('nested_adaptive',2L),'retained_origin')
    metadata<-c('none','confidence','hypothesis',rep('none',10L))
    evidence<-c('C1.6C scoped freeze','C5.1/C5.4; W1H','C5.1/C5.4; W2H',
        'C5.1/C5.4; W2H','C5.2; W2H','C5.2/C5.3; W2H','C5.4; W2H',
        'C5.1/C5.4; W3E','C5.1/C5.4; W3E','C5.1/C5.4; W3E','C5.3/C5.9','C5.6 actual first look','C7.6C2 registered origin lifecycle')
    candidates<-setNames(lapply(seq_along(caps),function(i)list(capability=caps[[i]],route=family[[i]],
        nominal_metadata=metadata[[i]],validation_scope=if(i==1L)'static_contract_only'else'prospective_plan_only',
        internal_evidence=evidence[[i]],public_execution=i!=1L,public_reporting=i!=1L,
        execution_scope=if(i==1L)'none'else if(caps[[i]]=='sequential_precision')'explicit_ordered_batches_or_one_registered_next_look'else if(caps[[i]]=='retained_origin')'ordered_periodic_full_result_retention'else'bounded_explicit_serial_batches',
        scientific_admission=FALSE)),caps)
    c(candidates,list(common_scientific=list(capability="common_scientific",route="common_scientific",
        nominal_metadata="none",validation_scope="prospective_plan_only",internal_evidence="RC1 Q1-Q10",
        public_execution=TRUE,public_reporting=TRUE,execution_scope="bounded_explicit_serial_batches",
        scientific_admission=FALSE),
        common_probability=list(capability="common_probability",route="common_scientific",
        nominal_metadata="none",validation_scope="prospective_plan_only",internal_evidence="RC2 Q1-Q12; RC4 Q1-Q10",
        public_execution=TRUE,public_reporting=TRUE,execution_scope="bounded_explicit_serial_probability_graph",
        scientific_admission=FALSE)))
}

sl_rc1_public_route_local <- function(capability){
    is.character(capability)&&length(capability)==1L&&!is.na(capability)&&
        identical(sl_c6_validation_registry()[[capability]]$route,"common_scientific")
}
# Public capability inventory; no claim of complete Book II conformance.
# Software identity is verified, not guessed from an environment or path.
sl_capabilities <- function(){
    r<-sl_c6_validation_registry()
    list(schema='SimLang-C6-capabilities-v0.1',
        software_manifest_sha256=digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE),
        validation=lapply(r,function(x)x[setdiff(names(x),'route')]),
        operation_realizations=sl_rc1_registry_local(rc2=TRUE),
        qualified_profiles=list(
            m1=list(execute="sl_m1_execute",report="sl_m1_report",scope="registered_scalar_Normal_procedures"),
            m2=list(execute="sl_m2_execute",report="sl_m2_report",scope="registered_bivariate_Normal_coordinates"),
            finite_graph=list(entry="sl_finite_graph",scope="bounded_conditional_releases_and_exact_oracle"),
            finite_weighted=list(entry="sl_finite_weighted_report",scope="bounded_tagged_design"),
            finite_reference=list(entry="sl_finite_bounded_reference",scope="bounded_joint_reference_completion"),
            finite_paired=list(entry="sl_finite_paired_normal",scope="registered_paired_Normal_MCSE"),
            finite_cost=list(entry="sl_finite_cost",scope="registered_operational_observations"),
            finite_loss=list(entry="sl_execute",capability="terminal_refusal",scope="registered_failure_and_explicit_loss")),
        extension=list(entry='sl_extend',scope='bounded_explicit_serial_source_pair_same_build',
            retained_origin='independently_anchored_current_periodic_boundary',
            common_probability='same_revision_composed_single_scenario_explicit_append_or_evaluation',parallel=FALSE,
            composed_seal='same_build_authenticated_successive_fixed_cohorts'),
        retained_snapshot=list(entry='sl_snapshot',capabilities=c('nested_bootstrap','sequential_precision',
            'common_scientific','common_probability'),scope='trusted_local_independently_anchored'),
        report_custody=list(inspect='sl_inspect_report',export='sl_export_report',scope='same_build_current_or_anchored_W4_projection',portable=FALSE),
        legacy_execution='sl_6d/6e bounded fixed Normal mean only',
        unavailable=c('general_public_execution','general_native_execute_report_dispatch','single_source_extension',
            'parallel','foreign_evidence_admission','portable_interchange'),
        scope='registered_reference_host_capabilities_not_general_language_support',
        dispatch_authorized=FALSE)
}
# Diagnostic projection only: typed source/contract conditions are retained
# as refusal evidence. Unexpected host failures (including resource and
# integrity errors without typed contract status) propagate unchanged.
sl_c6_diagnostic_local <- function(e,stage){
    cls<-class(e)
    if(!any(startsWith(cls,'simlang_'))||!inherits(e,'error'))stop(e)
    list(stage=stage,condition_class=cls[[1L]],code=e$code,message=conditionMessage(e),
        details=as.list(e)[setdiff(names(e),c('message','call','code'))],
        scientific_failure=FALSE)
}
sl_c6_plan_local <- function(source,profile,namespace,revision,entry,metadata,study,resources=NULL,evaluation_profile=NULL){
    need<-sl_w1b_need
    sl_sr_profile_local(evaluation_profile,entry$capability)
    if(!is.null(resources)||!is.null(evaluation_profile)){
        sl_rc2_resources_local(resources,entry$capability)
        need(is.null(metadata),'PUBLIC_NOMINAL_METADATA','common probability requires source-derived metadata')
        return(sl_rc2_lifecycle_local(source,namespace,revision,study,resources=resources,evaluation_profile=evaluation_profile)$context$plan)
    }
    need(if(entry$nominal_metadata=='none')is.null(metadata)else !is.null(metadata),
        'PUBLIC_NOMINAL_METADATA','explicit matching nominal metadata contract required; no inferred level or unused metadata')
    if(entry$route=='common_scientific'){
        lifecycle<-if(identical(entry$capability,"common_probability"))sl_rc2_lifecycle_local else sl_rc1_lifecycle_local
        return(lifecycle(source,namespace,revision,study)$context$plan)
    }
    if(entry$route=='static'){
        need(!is.null(study),'PUBLIC_STUDY','explicit study name required for static validation')
        return(sl_c16a_elaborate(source,profile,namespace,revision,study))
    }
    # First check the selected existing capability discriminator. Do not
    # compile another route after a refusal or use name-based dispatch.
    if(entry$route=='retained_origin')return(sl_c7_origin_plan_local(source,profile,namespace,revision)$plan)
    if(entry$route=='normal')return(sl_w1g1_plan(source,profile,namespace,revision,metadata))
    if(entry$route=='fixed_common'){
        actual<-sl_w2g1_capability(source,profile)$capability
        need(identical(actual,entry$capability),'PUBLIC_CAPABILITY_MISMATCH','source differs from explicitly selected capability')
        return(sl_w2g1_compile(source,profile,namespace,revision,metadata))
    }
    if(entry$route=='structured_fixed'){
        actual<-sl_w3e1_capability(source,profile)$capability
        need(identical(actual,entry$capability),'PUBLIC_CAPABILITY_MISMATCH','source differs from explicitly selected capability')
        return(sl_w3e1_compile(source,profile,namespace,revision))
    }
    need(entry$route=='nested_adaptive','PUBLIC_CAPABILITY','registered route required')
    actual<-sl_w4d1_capability(source,profile)$capability
    need(identical(actual,entry$capability),'PUBLIC_CAPABILITY_MISMATCH','source differs from explicitly selected capability')
    sl_w4d1_compile(source,profile,namespace,revision)
}
# Public validation is purpose-limited, not an executor. No new grammar,
# sampling, evidence admission, scientific failure classification or
# readiness promotion from a static/plan object. Future public run must
# reconstruct its source/contract; this result is not a bearer credential.
sl_validate <- function(source,namespace,revision,capability,metadata=NULL,study=NULL,resources=NULL,evaluation_profile=NULL){
    need<-sl_w1b_need
    need(is.raw(source)&&is.null(attributes(source)),'PUBLIC_SOURCE','raw native source required; use sl_read()')
    need(is.character(capability)&&is.null(attributes(capability))&&length(capability)==1L&&!is.na(capability)&&nzchar(capability),
        'PUBLIC_CAPABILITY','one explicit capability identifier required')
    profile<-sl_installed_profile()
    software<-digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE)
    stage<-'identity'
    result<-list(schema='SimLang-C6-validation-v0.1',
        source_sha256=digest::digest(source,algo='sha256',serialize=FALSE),software_manifest_sha256=software,
        namespace=namespace,revision=revision,requested_capability=capability,study=study,
        status='NotValidated',parsed=FALSE,contract=NULL,diagnostics=list(),readiness='NotEstablished',
        scientific_admission=FALSE,dispatch_authorized=FALSE)
    tryCatch({
        namespace<-sl_i3_id(namespace);revision<-sl_i3_id(revision)
        if(!is.null(study))study<-sl_i3_id(study)
        stage<-'parse'
        ast<-sl_parse(source,profile,'module')
        result$parsed<-TRUE
        stage<-'capability'
        entry<-sl_c6_validation_registry()[[capability]]
        if(is.null(entry)){
            result$status<-'UnsupportedCapability'
            result$diagnostics<-list(list(stage=stage,code='PUBLIC_CAPABILITY',message='No registered single-source validation route for requested capability',scientific_failure=FALSE))
            return(result)
        }
        ds<-Filter(function(x)identical(x$tag,'study_declaration'),ast$tree$declarations)
        need(length(ds)==1L,'PUBLIC_STUDY','one source study required in scoped validation')
        if(!is.null(study))need(identical(ds[[1L]]$name,study),'PUBLIC_STUDY','selected study differs from source')
        result$study<-ds[[1L]]$name
        stage<-'contract'
        q<-sl_c6_plan_local(source,profile,namespace,revision,entry,metadata,study,resources,evaluation_profile)
        if(entry$route=='static'){
            result$status<-'StaticContractValidated'
            result$readiness<-'BlockedStatic'
            result$diagnostics<-list(preflight=q$validation$preflight,report_policy=q$validation$full_gate)
        }else{
            need(identical(q$identity$source_sha256,result$source_sha256)&&
                identical(q$identity$software_manifest_sha256,software)&&
                identical(q$identity$namespace,namespace)&&identical(q$identity$revision,revision)&&
                identical(q$plan_id,sl_w1e4_hash(q$identity))&&
                isFALSE(q$registered_state_realized)&&isFALSE(q$scientific_admission)&&isFALSE(q$dispatch_authorized),
                'PUBLIC_PLAN_IDENTITY','exact prospective source and software-bound plan required')
            result$status<-'ProspectivePlanValidated'
            result$readiness<-if(isTRUE(entry$public_execution))'RegisteredPublicLifecycleNotAuthorized'else'PublicExecutionNotQualified'
        }
        result$contract<-q
        result
    },error=function(e){
        d<-sl_c6_diagnostic_local(e,stage)
        result$status<-if(stage=='parse')'SyntaxRefused'else'ContractRefused'
        result$diagnostics<-list(d)
        result
    })
}

# C6.2 public request binding is a source-derived prospective receipt, not
# a run token. Logical labels do not determine physical paths; later runtime
# entry points must reconstruct the source and validate explicit host custody.
sl_bind_requests <- function(source,execute_source,report_source,namespace,revision,capability,
                             store,snapshot_label,metadata=NULL,resources=NULL,evaluation_profile=NULL){
    need<-sl_w1b_need
    embedded<-sl_rc1_public_route_local(capability)&&is.null(execute_source)&&is.null(report_source)
    need(embedded||is.raw(execute_source)&&is.null(attributes(execute_source))&&
        is.raw(report_source)&&is.null(attributes(report_source)),
        'PUBLIC_REQUEST_SOURCE','raw native execute and report source required')
    v<-sl_validate(source,namespace,revision,capability,metadata,resources=resources,evaluation_profile=evaluation_profile)
    out<-list(schema='SimLang-C6-request-binding-v0.1',status='SourceRefused',
        validation=v,request=NULL,request_id=NULL,diagnostics=v$diagnostics,
        filesystem_action=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
    if(v$status!='ProspectivePlanValidated')return(out)
    if(embedded){
        return(tryCatch({
            l<-sl_rc1_public_lifecycle_local(source,NULL,NULL,namespace,revision,store,snapshot_label,
                metadata,NULL,capability,resources,evaluation_profile)
            need(identical(l$context$plan,v$contract),'PUBLIC_PLAN_IDENTITY','exact prospective plan required')
            q<-c(l$header$request,list(capability=capability,plan_id=l$context$plan$plan_id,
                source_sha256=v$source_sha256,software_manifest_sha256=v$software_manifest_sha256,
                dispatch_authorized=FALSE))
            out$status<-'RequestsBound';out$request<-q;out$request_id<-sl_w1e4_hash(q)
            out
        },error=function(e){
            out$status<-'RequestRefused';out$diagnostics<-list(sl_c6_diagnostic_local(e,'request_binding'));out
        }))
    }
    if(sl_rc1_public_route_local(capability)){
        out$status<-'RequestRefused'
        out$diagnostics<-list(list(stage='request_binding',code='RC1_PUBLIC_REQUEST',
            message='Common scientific requests must be embedded in the authenticated module',
            scientific_failure=FALSE))
        return(out)
    }
    profile<-sl_installed_profile()
    tryCatch({
        summary<-switch(capability,sequential_precision='precision',terminal_refusal='failures',NULL)
        if(identical(capability,'retained_origin')){
            b<-sl_c7_origin_request_local(source,execute_source,report_source,profile,namespace,revision,store,snapshot_label)
            need(identical(b$plan,v$contract),'PUBLIC_ORIGIN_PLAN','exact prospective validation required')
            q<-b$identity$request
            q$origin_binding_id<-b$binding_id
        }else q<-sl_c6_request_local(execute_source,report_source,source,profile,v$contract,store,snapshot_label,
            summary=summary,allow_metric=identical(capability,'custom_metric'))
        q$schema<-'SimLang-C6-native-request-v0.1'
        q['summary']<-list(summary)
        q$capability<-capability
        q$source_sha256<-v$source_sha256
        q$software_manifest_sha256<-v$software_manifest_sha256
        q$dispatch_authorized<-FALSE
        out$status<-'RequestsBound'
        out$request<-q
        out$request_id<-sl_w1e4_hash(q)
        out$diagnostics<-list()
        out
    },error=function(e){
        out$status<-'RequestRefused'
        out$diagnostics<-list(sl_c6_diagnostic_local(e,'request_binding'))
        out
    })
}

# C6.3 U01/R03: explicit host custody of a validated request. No caller
# supplied plan, result or state is an authority. Exact same-build source
# reconstruction precedes all actions. The common event ledger owns science.
sl_c6_execution_context_local <- function(source,execute_source,report_source,namespace,revision,capability,
                                          store,snapshot_label,metadata){
    entry<-if(is.character(capability)&&length(capability)==1L&&!is.na(capability))sl_c6_validation_registry()[[capability]]else NULL
    sl_w1b_need(!is.null(entry)&&isTRUE(entry$public_execution),'PUBLIC_EXECUTION_SCOPE',
        'explicit registered public serial capability required; no fallback')
    b<-sl_bind_requests(source,execute_source,report_source,namespace,revision,capability,store,snapshot_label,metadata)
    if(!identical(b$status,'RequestsBound'))
        stop(structure(list(message='native source or request binding refused',call=NULL,code='PUBLIC_EXECUTION_BINDING',
            diagnostics=b$diagnostics,validation=b$validation$status),class=c('simlang_public_error','error','condition')))
    id<-list(schema='SimLang-C6-execution-binding-v0.1',request_id=b$request_id,request=b$request,
        plan_id=b$validation$contract$plan_id,namespace=namespace,revision=revision,
        custody='trusted_local_single_writer_same_build',dispatch_authorized=FALSE)
    list(binding=list(identity=id,binding_id=sl_w1e4_hash(id)),plan=b$validation$contract,
        profile=sl_installed_profile(),route=entry$route)
}
sl_c6_execution_paths_local <- function(path){
    sl_w1b_need(is.character(path)&&is.null(attributes(path))&&length(path)==1L&&!is.na(path)&&nzchar(path),
        'PUBLIC_STORE_PATH','explicit trusted host directory required')
    list(root=path,binding=file.path(path,'binding.rds'),ledger=file.path(path,'ledger'))
}
sl_c6_execution_store_check_local <- function(paths,ctx){
    sl_w1b_need(dir.exists(paths$root)&&
        identical(sort(list.files(paths$root,all.files=TRUE,no..=TRUE)),c('binding.rds','ledger'))&&
        dir.exists(paths$ledger)&&identical(sl_w1g3_read(paths$binding),ctx$binding),
        'PUBLIC_STORE_BINDING','exact trusted local store and source-bound request required')
    invisible(TRUE)
}
sl_c6_execution_view_local <- function(s,ctx,action,audited=NULL){
    counts<-setNames(vapply(c('Pending','Running','Interrupted','Recorded'),function(k)as.integer(sum(s$status==k)),integer(1)),
        c('Pending','Running','Interrupted','Recorded'))
    list(schema='SimLang-C6-execution-view-v0.1',binding_id=ctx$binding$binding_id,
        plan_id=ctx$plan$plan_id,action=action,
        status=if(counts[['Running']]>0L)'ActiveAttempt'else if(counts[['Interrupted']]>0L)'Interrupted'else
            if(counts[['Pending']]>0L)'Incomplete'else'CompleteRecorded',
        declared=s$header$declared_units,recorded=counts[['Recorded']],counts=counts,
        attempts=sum(s$attempts),sequence=s$sequence,tip=s$tip,active=s$active,
        state=s,audited_slots=audited,scope='trusted_local_structural_receipts_not_general_scientific_admission',
        scientific_admission=FALSE,dispatch_authorized=FALSE)
}
# C6.5: dispatch only on the source-validated capability route. Named
# arguments adapt existing signatures, not scientific algorithms. No user
# function names, fallback, or separate public engines.
sl_c6_runtime_local <- function(ctx,paths,source,namespace,revision,metadata){
    route<-ctx$route
    entries<-switch(route,
        normal=list(start=sl_w1g3_start,run=sl_w1g3_run,restore=sl_w1g3_restore,recover=sl_w1g3_recover,audit=sl_w1g3_audit),
        fixed_common=list(start=sl_w2g3_start,run=sl_w2g3_run,restore=sl_w2g3_restore,recover=sl_w2g3_recover,audit=sl_w2g3_audit),
        structured_fixed=list(start=sl_w3e3_start,run=sl_w3e3_run,restore=sl_w3e3_restore,recover=sl_w3e3_recover,audit=sl_w3e3_audit),
        nested_adaptive=list(start=sl_w4d3_start,run=sl_w4d3_run,restore=sl_w4d3_restore,recover=sl_w4d3_recover,audit=sl_w4d3_audit))
    sl_w1b_need(!is.null(entries),'PUBLIC_EXECUTION_SCOPE','registered runtime adapter required')
    args<-list(path=paths$ledger,plan=ctx$plan,source=source,profile=ctx$profile,namespace=namespace,revision=revision)
    if(route %in% c('normal','fixed_common'))args['metadata']<-list(metadata)
    function(action,extra=list())do.call(entries[[action]],c(args,extra))
}

# Public registered serial lifecycle. All selections are explicit. This is a
# host function over the native request, not an R scientific declaration DSL.
sl_execute <- function(source,execute_source,report_source,namespace,revision,capability,
                       store,snapshot_label,path,action,metadata=NULL,slots=NULL,retry=FALSE,reason=NULL,checkpoint_anchor=NULL,
                       resources=NULL,evaluation_profile=NULL){
    sl_sr_profile_local(evaluation_profile,capability)
    need<-sl_w1b_need
    if(!is.null(resources))sl_rc2_resources_local(resources,capability)
    need(is.character(action)&&length(action)==1L&&!is.na(action)&&
        action %in% c('start','run','run_look','restore','recover','audit'),
        'PUBLIC_EXECUTION_ACTION','explicit registered lifecycle action required')
    need(is.logical(retry)&&length(retry)==1L&&!is.na(retry)&&is.null(attributes(retry)),
        'PUBLIC_EXECUTION_RETRY','explicit Boolean retry required')
    if(action %in% c('run','audit','run_look'))sl_c5_roster_batch(slots,'PUBLIC_EXECUTION_SLOTS','one to 24 distinct integer slots required')
    else need(is.null(slots),'PUBLIC_EXECUTION_SLOTS','slots only for run, run_look or audit')
    if(action=='run_look')need(identical(capability,'sequential_precision')&&length(slots)==1L,
        'PUBLIC_NEXT_LOOK','one exact next-look endpoint slot for sequential precision only')
    need(action=='run'||!retry,'PUBLIC_EXECUTION_RETRY','retry only for run')
    if(action=='recover')sl_i3_id(reason)else need(is.null(reason),'PUBLIC_EXECUTION_REASON','reason only for explicit recovery')
    if(sl_rc1_public_route_local(capability)){
        l<-sl_rc1_public_lifecycle_local(source,execute_source,report_source,namespace,revision,
            store,snapshot_label,metadata,checkpoint_anchor,capability=capability,resources=resources,evaluation_profile=evaluation_profile)
        s<-sl_m1_execute_local(source,namespace,revision,NULL,path,action,slots,retry,reason,
            l$context$m2,lifecycle=l)
        ctx<-list(binding=list(binding_id=sl_w1e4_hash(l$header)),plan=l$context$plan)
        return(sl_c6_execution_view_local(s,ctx,action,if(action=="audit")slots else NULL))
    }
    if(identical(capability,'retained_origin')){
        need(is.null(metadata),'PUBLIC_NOMINAL_METADATA','origin metadata derived from registered source contract')
        z<-sl_c7_origin_lifecycle_local(source,execute_source,report_source,namespace,revision,store,snapshot_label,
            path,action,slots,retry,checkpoint_anchor,reason)
        view<-sl_c6_execution_view_local(z$state,list(binding=list(binding_id=z$binding_id),plan=list(plan_id=z$plan_id)),
            action,if(action=='audit')slots else NULL)
        view['checkpoint']<-list(z$checkpoint)
        return(view)
    }
    need(is.null(checkpoint_anchor),'PUBLIC_ORIGIN_ANCHOR','checkpoint anchor only for retained origin')
    ctx<-sl_c6_execution_context_local(source,execute_source,report_source,namespace,revision,capability,
        store,snapshot_label,metadata)
    q<-ctx$plan;paths<-sl_c6_execution_paths_local(path)
    invoke<-sl_c6_runtime_local(ctx,paths,source,namespace,revision,metadata)
    # The W4 ledger guard, not a public first-look ceiling, owns the
    # original ordered per-scenario schedule and terminal disposition.
    if(action=='start'){
        need(dir.exists(dirname(path))&&!file.exists(path)&&isTRUE(dir.create(path)),
            'PUBLIC_STORE_PATH','new trusted host directory required')
        sl_c5_publish_new_local(paths$binding,ctx$binding,'.simlang-binding-',sl_w1g3_read,need,
            'PUBLIC_STORE_EXISTS','PUBLIC_STORE_ROUNDTRIP','PUBLIC_STORE_PUBLISH')
        s<-invoke('start')
    }else{
        sl_c6_execution_store_check_local(paths,ctx)
        # Explicitly retain existing event records and refuse implicit replay.
        s<-switch(action,
            run=invoke('run',list(slots=slots,retry=retry)),
            run_look=sl_w4d3_next_look_run(paths$ledger,q,source,ctx$profile,namespace,revision,slots[[1L]]),
            restore=invoke('restore'),
            recover=invoke('recover',list(reason=reason)),
            audit={
                invoke('audit',list(slots=slots))
                invoke('restore')
            })
    }
    sl_c6_execution_view_local(s,ctx,action,if(action=='audit')slots else NULL)
}

# C6.6: explicit source-pair extension; native requests are checked before
# any scientific realization. The original parallel request is not downgraded.
sl_c6_extension_request_local <- function(old_source,new_source,execute_source,report_source,
                                          profile,old_store,store,snapshot_label){
    need<-sl_w1b_need
    raw_ok<-function(x)is.raw(x)&&is.null(attributes(x))
    label_ok<-function(x)is.character(x)&&is.null(attributes(x))&&length(x)==1L&&!is.na(x)&&nzchar(x)
    need(all(vapply(list(old_source,new_source,execute_source,report_source),raw_ok,logical(1)))&&
        all(vapply(list(old_store,store,snapshot_label),label_ok,logical(1)))&&!identical(old_store,store),
        'PUBLIC_EXTENSION_SOURCE','raw source pair and distinct explicit logical stores required')
    one<-function(s,tag){
        d<-sl_parse(s,profile,'module')$tree$declarations
        need(length(d)==1L&&identical(d[[1L]]$tag,tag),'PUBLIC_EXTENSION_REQUEST','exact native declaration required')
        d[[1L]]
    }
    a<-one(old_source,'study_declaration');b<-one(new_source,'study_declaration')
    ex<-one(execute_source,'execute_declaration');rp<-one(report_source,'report_declaration')
    need(identical(ex$name,b$name)&&identical(rp$name,b$name),
        'PUBLIC_EXTENSION_REQUEST','destination request study mismatch')
    bind<-function(x,n,tag,v){
        y<-sl_b_ungroup(x$expression)
        need(identical(x$tag,'binding')&&identical(x$name,n)&&is.null(x$type)&&identical(y$tag,tag)&&
            identical(if(tag=='name')y$name else y$value,v),'PUBLIC_EXTENSION_REQUEST','exact native request binding required')
    }
    # Require explicit serial backend and no worker request. No implicit
    # alteration of source, default fallback, or execution of source paths.
    need(length(ex$body)==3L&&
        identical(vapply(ex$body,function(x)x$name,character(1)),c('store','backend','reuse_from')),
        'PUBLIC_EXTENSION_BACKEND','only explicit serial extension without workers is qualified')
    backend<-sl_b_ungroup(ex$body[[2L]]$expression)
    need(identical(backend$tag,'name')&&identical(backend$name,'serial'),
        'PUBLIC_EXTENSION_BACKEND','parallel or other backend is not qualified')
    bind(ex$body[[1L]],'store','string',store);bind(ex$body[[2L]],'backend','name','serial')
    bind(ex$body[[3L]],'reuse_from','string',old_store)
    need(length(rp$body)==3L,'PUBLIC_EXTENSION_REQUEST','one registered table and exact labels required')
    bind(rp$body[[1L]],'store','string',store);bind(rp$body[[2L]],'snapshot','string',snapshot_label)
    ev<-Filter(function(x)identical(x$tag,'evaluate'),b$body)
    need(length(ev)==1L,'PUBLIC_EXTENSION_REQUEST','one destination evaluate block required')
    cols<-vapply(ev[[1L]]$body,function(x)x$name,character(1))
    t<-rp$body[[3L]];v<-sl_b_ungroup(t$expression)
    need(identical(t$tag,'report_expression')&&sl_f_call(v,'table',length(cols)),
        'PUBLIC_EXTENSION_REQUEST','exact destination evaluation table required')
    actual<-vapply(v$arguments,function(x){
        y<-sl_b_ungroup(x$expression)
        need(is.null(x$name)&&identical(y$tag,'name'),'PUBLIC_EXTENSION_REQUEST','plain evaluation identifier required')
        y$name
    },character(1),USE.NAMES=FALSE)
    need(identical(actual,cols),'PUBLIC_EXTENSION_REQUEST','destination evaluation order differs')
    sha<-function(x)digest::digest(x,algo='sha256',serialize=FALSE)
    list(schema='SimLang-C6-extension-request-v0.1',origin_study=a$name,destination_study=b$name,
        origin_sha256=sha(old_source),destination_sha256=sha(new_source),
        execute_sha256=sha(execute_source),report_sha256=sha(report_source),
        origin_store=old_store,store=store,snapshot_label=snapshot_label,columns=cols,
        backend='serial',dispatch_authorized=FALSE)
}
sl_extend <- function(old_source,new_source,execute_source,report_source,namespace,
                      old_revision,new_revision,old_store,store,snapshot_label,action,
                      origin_slots=integer(),destination_slots=integer(),checkpoint=NULL,expected_sha256=NULL,
                      origin_execute_source=NULL,origin_report_source=NULL,origin_snapshot_label=NULL,
                      origin_path=NULL,origin_checkpoint_anchor=NULL,capability=NULL,path=NULL,
                      origin_resources=NULL,resources=NULL,extension_seal_store=NULL){
    need<-sl_w1b_need
    if(!is.null(origin_resources))sl_rc2_resources_local(origin_resources,capability)
    if(!is.null(resources))sl_rc2_resources_local(resources,capability)
    if(!is.null(capability)){
        seal<-identical(action,"extend_and_seal")
        need(identical(capability,"common_probability")&&(seal||identical(action,"extend_retained"))&&
            (if(seal)!is.null(extension_seal_store)&&!is.null(path)else is.null(extension_seal_store))&&
            all(vapply(list(execute_source,report_source,checkpoint,expected_sha256,
                origin_execute_source,origin_report_source),is.null,logical(1)))&&
            identical(origin_slots,integer()),"RC4_EXTENSION_REQUEST",
            "embedded source requests and an anchored common probability snapshot required")
        return(sl_rc4_extend_local(old_source,new_source,namespace,old_revision,new_revision,
            old_store,store,snapshot_label,origin_snapshot_label,origin_path,origin_checkpoint_anchor,
            path,destination_slots,origin_resources,resources,extension_seal_store))
    }
    need(is.null(extension_seal_store),'PUBLIC_EXTENSION_REQUEST','composed seals require common probability custody')
    need(is.null(path),'PUBLIC_EXTENSION_REQUEST','destination path requires an explicit common probability extension')
    need(is.character(action)&&length(action)==1L&&!is.na(action)&&
        action %in% c('publish_origin','evaluate_fresh','extend_retained','extend_origin'),
        'PUBLIC_EXTENSION_ACTION','explicit origin publication, fresh evaluation or retained extension required')
    profile<-sl_installed_profile()
    request<-sl_c6_extension_request_local(old_source,new_source,execute_source,report_source,
        profile,old_store,store,snapshot_label)
    origin_args<-list(origin_execute_source,origin_report_source,origin_snapshot_label,origin_path,origin_checkpoint_anchor)
    need(if(action=='extend_origin')all(!vapply(origin_args,is.null,logical(1)))&&
            is.null(checkpoint)&&is.null(expected_sha256)&&identical(origin_slots,integer())
        else all(vapply(origin_args,is.null,logical(1))),
        'PUBLIC_EXTENSION_CUSTODY','exact standalone origin request, store and independent anchor only for extend_origin')
    need(if(action=='extend_origin')TRUE
        else if(action=='publish_origin')!is.null(checkpoint)&&is.null(expected_sha256)&&identical(destination_slots,integer())
        else if(action=='evaluate_fresh')is.null(checkpoint)&&is.null(expected_sha256)
        else !is.null(checkpoint)&&!is.null(expected_sha256)&&identical(origin_slots,integer()),
        'PUBLIC_EXTENSION_CUSTODY','action-specific explicit checkpoint custody required')
    value<-if(action=='extend_origin')
        sl_c7_extension_from_origin_local(old_source,new_source,origin_execute_source,origin_report_source,
            profile,namespace,old_revision,new_revision,old_store,origin_snapshot_label,
            origin_path,origin_checkpoint_anchor,destination_slots)
    else if(action=='publish_origin')
        sl_w5d2_publish(checkpoint,old_source,new_source,profile,namespace,old_revision,new_revision,origin_slots)
    else sl_c5_extension_evaluate(old_source,new_source,profile,namespace,old_revision,new_revision,
        origin_slots,destination_slots,checkpoint,expected_sha256)
    id<-list(schema='SimLang-C6-extension-view-v0.1',request=request,namespace=namespace,
        old_revision=old_revision,new_revision=new_revision,action=action,
        software_manifest_sha256=digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE),
        value_sha256=sl_w5d1_hash(value))
    list(identity=id,receipt_id=sl_w5d1_hash(id),value=value,
        scope='bounded_source_pair_trusted_local_serial_not_ordinary_resume',
        scientific_admission=FALSE,dispatch_authorized=FALSE)
}

# Retained W4 snapshots reuse the exact C5 seal implementation. Historical
# restoration needs no live directory; the independent producer anchor is
# mandatory. The ordinary sl_report remains an unsealed current view.
sl_snapshot <- function(source,execute_source,report_source,namespace,revision,capability,
                        store,snapshot_label,seal_store,action,path=NULL,anchor=NULL,slots=NULL,resources=NULL,evaluation_profile=NULL){
    sl_sr_profile_local(evaluation_profile,capability)
    need<-sl_w1b_need
    if(!is.null(resources))sl_rc2_resources_local(resources,capability)
    if(sl_rc1_public_route_local(capability)){
        l<-sl_rc1_public_lifecycle_local(source,execute_source,report_source,namespace,revision,
            store,snapshot_label,NULL,NULL,capability,resources,evaluation_profile)
        if(identical(action,"restore_extension")){
            need(identical(capability,"common_probability")&&is.null(evaluation_profile)&&
                is.null(path)&&is.null(slots),"RC4_EXTENSION_REQUEST","composed snapshot restore uses its own anchored seal")
            return(sl_rc4_extension_read_local(l,seal_store,anchor))
        }
        return(sl_rc4_snapshot_local(l,seal_store,action,path,anchor,slots))
    }
    need(is.character(action)&&length(action)==1L&&!is.na(action)&&action %in% c('seal','restore','audit'),
        'PUBLIC_SNAPSHOT_ACTION','explicit seal, restore or selected audit required')
    need(is.character(capability)&&length(capability)==1L&&!is.na(capability)&&
        capability %in% c('nested_bootstrap','sequential_precision'),
        'PUBLIC_SNAPSHOT_SCOPE','only registered W4 retained snapshot profiles supported')
    ctx<-sl_c6_execution_context_local(source,execute_source,report_source,namespace,revision,capability,
        store,snapshot_label,NULL)
    q<-ctx$plan;p<-ctx$profile
    if(action=='seal'){
        need(!is.null(path)&&is.null(anchor)&&is.null(slots),'PUBLIC_SNAPSHOT_CUSTODY','live bound store required only for seal')
        paths<-sl_c6_execution_paths_local(path);sl_c6_execution_store_check_local(paths,ctx)
        sl_c5_seal_path_local(seal_store,snapshot_label)
        live<-normalizePath(path,mustWork=TRUE);target<-normalizePath(seal_store,mustWork=TRUE)
        need(!identical(live,target)&&!startsWith(target,paste0(live,.Platform$file.sep)),
            'PUBLIC_SNAPSHOT_CUSTODY','separate trusted snapshot directory required')
        return(sl_c5_w4_seal(paths$ledger,seal_store,snapshot_label,q,source,p,namespace,revision))
    }
    need(is.null(path)&&is.list(anchor)&&identical(anchor$label,snapshot_label)&&
        (if(action=='restore')is.null(slots)else !is.null(slots)),
        'PUBLIC_SNAPSHOT_CUSTODY','exact independently retained label anchor; slots only for audit')
    if(action=='restore')return(sl_c5_w4_seal_restore(seal_store,anchor,q,source,p,namespace,revision))
    sl_c5_w4_seal_audit(seal_store,anchor,q,source,p,namespace,revision,slots)
}
