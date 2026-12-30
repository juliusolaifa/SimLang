# Qualification witnesses are installed, revisioned data. Matching a body
# proves the procedure profile only; realization uses the source's local and
# output nodes through the common expression evaluator.
sl_m1_procedures_local <- function(source, profile, structural) {
    need <- sl_c12a_need
    registered <- sl_read(sl_installed_resource("examples", "m1", "NormalLocationAndVariance.siml"))
    need(identical(sl_m1_source_hash(registered),
        "8a84aa63ec9a1102fdae0d721007283159adda904abab56b46f3d2ef17ce8182"),
        "M1_PROCEDURE_RESOURCE", "approved procedure witness integrity failure")
    witness <- Filter(function(x) x$tag == "method_declaration",
        sl_parse(registered, profile, "module")$tree$declarations)
    rules <- list(
        list(model="iid_normal", estimand="mean", estimate="estimate", se="standard_error",
            interval="interval95", level="0.95", critical_probability="0.975",
            exact_zero_sd="terminal_interval_failure"),
        list(model="iid_normal", estimand="variance", estimate="estimate", se="standard_error"))
    invocations <- Filter(function(x) x$kind == "method", structural$invocations)
    need(length(invocations) %in% 1:2, "M1_PROCEDURE_SCOPE", "one or two bounded method invocations required")
    procedures <- lapply(invocations, function(inv) {
        body <- sl_reg_get(structural$declaration$index$registry, inv$definition, "method")$payload$body
        hits <- which(vapply(witness, function(x)
            identical(sl_i3_canonical(sl_ast_payload(x$body)), body), logical(1)))
        need(length(hits) == 1L, "M1_PROCEDURE_UNSUPPORTED",
            "method body has no approved statistical procedure witness")
        target <- inv$bindings$T$actual$key
        list(schema="SimLang-M1-procedure-v1", witness=rules[[hits]],
            source_sha256=sl_m1_source_hash(source), invocation=inv$owner,
            definition=inv$definition, target=target, body_sha256=sl_w1e4_hash(body))
    })
    entries <- lapply(Filter(function(p) !is.null(p$witness$interval), procedures), function(p)
        list(port=list(producer=p$invocation, output=p$witness$interval), target=p$target,
            level=p$witness$level, representation="closed_interval", basis="registered_normal_student"))
    list(procedures=procedures, confidence=list(schema="SimLang-W1D1-metadata-v0.1",
        source_sha256=sl_m1_source_hash(source), study=structural$study, entries=unname(entries)))
}

sl_m1_source_hash <- function(source) digest::digest(source, algo="sha256", serialize=FALSE)

sl_m1_evaluation_local <- function(reg, aliases, scope, inventory, key, call) {
    need <- sl_c12a_need
    name <- call$callee$name
    need(name %in% c("bias", "coverage") && length(call$arguments) == 2L &&
        is.null(call$arguments[[1L]]$name) &&
        identical(call$arguments[[2L]]$name, "uncertainty"),
        "M1_EVALUATION", "supported evaluation requires one port and explicit uncertainty = none")
    uncertainty <- sl_b_ungroup(call$arguments[[2L]]$expression)
    need(uncertainty$tag == "name" && identical(uncertainty$name, "none"), "M1_UNCERTAINTY",
        "this fixed-cohort profile does not supply Monte Carlo uncertainty")
    field <- sl_b_ungroup(call$arguments[[1L]]$expression)
    need(field$tag == "field" && field$object$tag == "name", "M1_EVALUATION_PORT", "explicit method port required")
    producer <- sl_resolve(reg, aliases, scope, "method", field$object$name)
    port <- inventory[[sl_key_token(producer)]]$ports[[field$name]]
    need(!is.null(port) && is.null(port$standard_error) &&
        identical(!is.null(port$confidence), name == "coverage"),
        "M1_EVALUATION_PORT", "evaluation requires its corresponding estimate or confidence set")
    list(form="metric", key=key, template_key=sl_key("metric", sl_i3_path("M1", name), "r1"),
        template=list(operation=name, uncertainty="none"), target=port$target,
        producer=producer, output=field$name, reference_target=port$target,
        population="eligible", eligibility="all_registered_outer_units_in_scenario",
        denominator_policy="complete_declared_eligible_cohort", missing_operands="withhold_point_estimate",
        replication_obligation="pending_replication_contract", status="ContractCandidate", value=NULL)
}

sl_m1_compile <- function(source, namespace, revision, study) {
    sl_c16a_elaborate(source, sl_installed_profile(), namespace, revision, study, m1=TRUE)
}

sl_m1_verified_ir_local <- function(candidate, source, profile, namespace, revision, study) {
    sl_c16c_boundary(candidate, m1=TRUE)
    sl_c16a_check(candidate, source, profile, namespace, revision, study, m1=TRUE)
    candidate$ir
}
