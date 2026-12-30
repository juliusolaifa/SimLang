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
        internal_evidence=evidence[[i]],public_execution=FALSE,scientific_admission=FALSE)),caps)
}
# Public capability inventory; no claim of complete Book II conformance.
# Software identity is verified, not guessed from an environment or path.
sl_capabilities <- function(){
    r<-sl_c6_validation_registry()
    list(schema='SimLang-C6-capabilities-v0.1',
        software_manifest_sha256=digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE),
        validation=lapply(r,function(x)x[setdiff(names(x),'route')]),
        legacy_execution='sl_6d/6e bounded fixed Normal mean only',
        unavailable=c('general_public_execution','native_execute_report_dispatch','single_source_extension',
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
            result$readiness<-'PublicExecutionNotQualified'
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
