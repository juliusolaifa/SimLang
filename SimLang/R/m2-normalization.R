# Source-bound witnesses supply scientific applicability, never method dispatch.
sl_m2_specimen_local <- function(profile) {
    source <- sl_read(sl_installed_resource("examples","m2","BivariateNormalMoments.siml"))
    sl_c12a_need(identical(sl_m1_source_hash(source),
        "e5bf8fede6af25f4411ab13ca47eebd9e697938dde61dedf4f98edddc1bb3e49"),
        "M2_WITNESS","approved native procedure resource differs")
    sl_parse(source,profile,"module")$tree$declarations
}

sl_m2_target_local <- function(p) {
    shape <- sl_d_array_shape(p$carrier)
    if(identical(shape,list(2L))&&identical(p$carrier$domain,"Real")){
        p$coordinates <- "m2_bivariate_features_r1"
        p$m2_axes <- list(order=list("1","2"),se_order=list("1","2"),aliases=list(),
            scale="dimensionless",law_slot="mean")
    }else{
        sl_c12a_need(identical(shape,list(2L,2L))&&identical(p$carrier$domain,"PSD"),
            "M2_TARGET_CARRIER","approved vector or PSD(2) target required")
        p$coordinates <- "m2_bivariate_covariance_r1"
        p$m2_axes <- list(order=list("11","12","21","22"),se_order=list("11","12","22"),
            aliases=list("21"="12"),scale="dimensionless",law_slot="covariance")
    }
    sl_i3_canonical(p)
}

sl_m2_se_type_local <- function(target) {
    sl_d_fixed_array_type(sl_c_type("NonnegativeReal",list(sl_c_dim(length(target$m2_axes$se_order)))))
}

sl_m2_witness_index_local <- function(body,declarations,tag) {
    hits <- which(vapply(Filter(function(d) d$tag==tag,declarations),function(d)
        identical(sl_i3_canonical(sl_ast_payload(d$body)),body),logical(1)))
    sl_c12a_need(length(hits)==1L,"M2_PROCEDURE","exact approved native template body required")
    hits
}

# Retain the exact qualified generating-law restriction independently of method bodies.
sl_m2_generation_witness_local <- function(profile,datum,declarations=sl_m2_specimen_local(profile)) {
    need <- sl_c12a_need
    law <- sl_b_ungroup(datum$law)
    g <- Filter(function(x) x$tag=="generate",
        Filter(function(x) x$tag=="study_declaration",declarations)[[1L]]$body)[[1L]]
    need(identical(sl_i3_canonical(sl_ast_payload(g$body[[1L]]$law)),sl_i3_canonical(sl_ast_payload(law)))&&
        identical(datum$count$tag,"name")&&!length(datum$parents),
        "M2_GENERATOR","exact identity bivariate Normal law and direct count required")
    invisible(TRUE)
}

sl_m2_procedures_local <- function(source,profile,q,targets) {
    need <- sl_c12a_need
    st <- q$structural
    draw <- q$generator_contract
    need(length(q$scenarios)==1L&&length(draw$draws)==1L&&
        identical(names(draw$entries),names(draw$observed))&&length(draw$entries)==1L,
        "M2_STUDY_SCOPE","one scenario and one direct observation draw required")
    observation <- names(draw$observed)[[1L]]
    datum <- draw$entries[[observation]]$syntax
    law <- sl_b_ungroup(datum$law)
    declarations <- sl_m2_specimen_local(profile)
    sl_m2_generation_witness_local(profile,datum,declarations)
    count <- datum$count$name
    need(identical(unlist(q$design$public_requested,use.names=FALSE),count)&&
        identical(names(q$design$types),count)&&
        sl_f_integer(q$design$assignments[[1L]][[count]],4L)==4L,
        "M2_EXTENT","only the public extent four is qualified")
    need(length(targets$targets)==2L,"M2_TARGETS","exactly two structured targets required")
    invocations <- Filter(function(x) x$kind=="method",st$invocations)
    need(length(invocations)==2L,"M2_METHODS","two approved method invocations required")
    used <- character()
    procedures <- lapply(invocations,function(inv){
        body <- sl_reg_get(st$declaration$index$registry,inv$definition,"method")$payload$body
        hit <- sl_m2_witness_index_local(body,declarations,"method_declaration")
        slot <- c("mean","covariance")[[hit]]
        key <- inv$bindings$T$actual$key
        target <- sl_d_target_get(targets$registry,key)
        value <- sl_b_ungroup(law$arguments[[hit]]$expression)
        need(!slot %in% used&&identical(target$m2_axes$law_slot,slot)&&
            identical(sl_i3_canonical(value),target$definition),
            "M2_TARGET_LAW","exact estimand and generating-law parameter witness required")
        used <<- c(used,slot)
        list(schema="SimLang-M2-procedure-v1",
            witness=list(model="iid_identity_bivariate_normal",estimand=slot,
                estimate="estimate",se="standard_error",axes=target$m2_axes,
                exact_zero_sd="withhold_rounded_zero"),
            source_sha256=sl_m1_source_hash(source),invocation=inv$owner,
            definition=inv$definition,target=key,body_sha256=sl_w1e4_hash(body))
    })
    list(procedures=procedures,confidence=NULL)
}

sl_m2_metric_local <- function(metric,profile) {
    hit <- sl_m2_witness_index_local(metric$body,sl_m2_specimen_local(profile),"metric_declaration")
    list(operation="structured_error_first_moment",uncertainty="none",
        coordinates=c("m2_bivariate_features_r1","m2_bivariate_covariance_r1")[[hit]],
        target_slot="T",estimate_slot="estimate",truth_slot="truth")
}

sl_m2_compile <- function(source,namespace,revision,study) {
    sl_c16a_elaborate(source,sl_installed_profile(),namespace,revision,study,m1=TRUE,m2=TRUE)
}
