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
sl_compile <- function(source, namespace, revision, study = NULL) {
    if (!is.raw(source)) stop("SimLang raw source required; use sl_read()", call. = FALSE)
    if (is.null(study)) return(sl_f_elaborate(source, sl_installed_profile(), namespace, revision))
    # Explicit opt-in; never fall back after a common elaboration refusal.
    sl_c16a_elaborate(source, sl_installed_profile(), namespace, revision, study)
}

# C6.1 U01: scoped routes to existing scientific contract constructors.
# Registry entries describe the reference implementation, not new scientific
# operations or authorization. No wave name or study name selects a route.
sl_c6_validation_registry <- function(){
    caps<-c('static','normal_estimation','hypothesis','prediction','composition','custom_metric',
        'terminal_refusal','quadratic','support_recovery','regression_comparison','nested_bootstrap','sequential_precision')
    family<-c('static','normal',rep('fixed_common',5L),rep('structured_fixed',3L),rep('nested_adaptive',2L))
    metadata<-c('none','confidence','hypothesis',rep('none',9L))
    evidence<-c('C1.6C scoped freeze','C5.1/C5.4; W1H','C5.1/C5.4; W2H',
        'C5.1/C5.4; W2H','C5.2; W2H','C5.2/C5.3; W2H','C5.4; W2H',
        'C5.1/C5.4; W3E','C5.1/C5.4; W3E','C5.1/C5.4; W3E','C5.3/C5.9','C5.6 actual first look')
    setNames(lapply(seq_along(caps),function(i)list(capability=caps[[i]],route=family[[i]],
        nominal_metadata=metadata[[i]],validation_scope=if(i==1L)'static_contract_only'else'prospective_plan_only',
        internal_evidence=evidence[[i]],public_execution=i!=1L,public_reporting=i!=1L,
        execution_scope=if(i==1L)'none'else if(caps[[i]]=='sequential_precision')'explicit_ordered_batches_through_first_look_only'else'bounded_explicit_serial_batches',
        scientific_admission=FALSE)),caps)
}
# Public capability inventory; no claim of complete Book II conformance.
# Software identity is verified, not guessed from an environment or path.
sl_capabilities <- function(){
    r<-sl_c6_validation_registry()
    list(schema='SimLang-C6-capabilities-v0.1',
        software_manifest_sha256=digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE),
        validation=lapply(r,function(x)x[setdiff(names(x),'route')]),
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
sl_c6_plan_local <- function(source,profile,namespace,revision,entry,metadata,study){
    need<-sl_w1b_need
    need(if(entry$nominal_metadata=='none')is.null(metadata)else !is.null(metadata),
        'PUBLIC_NOMINAL_METADATA','explicit matching nominal metadata contract required; no inferred level or unused metadata')
    if(entry$route=='static'){
        need(!is.null(study),'PUBLIC_STUDY','explicit study name required for static validation')
        return(sl_c16a_elaborate(source,profile,namespace,revision,study))
    }
    # First check the selected existing capability discriminator. Do not
    # compile another route after a refusal or use name-based dispatch.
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
sl_validate <- function(source,namespace,revision,capability,metadata=NULL,study=NULL){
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
        q<-sl_c6_plan_local(source,profile,namespace,revision,entry,metadata,study)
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
                             store,snapshot_label,metadata=NULL){
    need<-sl_w1b_need
    need(is.raw(execute_source)&&is.null(attributes(execute_source))&&
        is.raw(report_source)&&is.null(attributes(report_source)),
        'PUBLIC_REQUEST_SOURCE','raw native execute and report source required')
    v<-sl_validate(source,namespace,revision,capability,metadata)
    out<-list(schema='SimLang-C6-request-binding-v0.1',status='SourceRefused',
        validation=v,request=NULL,request_id=NULL,diagnostics=v$diagnostics,
        filesystem_action=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
    if(v$status!='ProspectivePlanValidated')return(out)
    profile<-sl_installed_profile()
    tryCatch({
        summary<-switch(capability,sequential_precision='precision',terminal_refusal='failures',NULL)
        q<-sl_c6_request_local(execute_source,report_source,source,profile,v$contract,store,snapshot_label,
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
                       store,snapshot_label,path,action,metadata=NULL,slots=NULL,retry=FALSE,reason=NULL){
    need<-sl_w1b_need
    need(is.character(action)&&length(action)==1L&&!is.na(action)&&
        action %in% c('start','run','restore','recover','audit'),
        'PUBLIC_EXECUTION_ACTION','explicit registered lifecycle action required')
    need(is.logical(retry)&&length(retry)==1L&&!is.na(retry)&&is.null(attributes(retry)),
        'PUBLIC_EXECUTION_RETRY','explicit Boolean retry required')
    if(action %in% c('run','audit'))sl_c5_roster_batch(slots,'PUBLIC_EXECUTION_SLOTS','one to 24 distinct integer slots required')
    else need(is.null(slots),'PUBLIC_EXECUTION_SLOTS','slots only for run or audit')
    need(action=='run'||!retry,'PUBLIC_EXECUTION_RETRY','retry only for run')
    if(action=='recover')sl_i3_id(reason)else need(is.null(reason),'PUBLIC_EXECUTION_REASON','reason only for explicit recovery')
    ctx<-sl_c6_execution_context_local(source,execute_source,report_source,namespace,revision,capability,
        store,snapshot_label,metadata)
    q<-ctx$plan;paths<-sl_c6_execution_paths_local(path)
    invoke<-sl_c6_runtime_local(ctx,paths,source,namespace,revision,metadata)
    if(action=='run'&&identical(capability,'sequential_precision')){
        loc<-sl_c5_roster_location(q,slots)
        need(all(loc$replication<=q$identity$replication$minimum),'PUBLIC_FIRST_LOOK',
            'public sequential execution restricted to the registered first look')
    }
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
            restore=invoke('restore'),
            recover=invoke('recover',list(reason=reason)),
            audit={
                invoke('audit',list(slots=slots))
                invoke('restore')
            })
    }
    sl_c6_execution_view_local(s,ctx,action,if(action=='audit')slots else NULL)
}
