# C1.4D: bind registered staged metric contracts to common target/port
# candidates. No numerical truth, population reduction or MCSE realization.
sl_c14d_resolve <- function(source,profile,namespace,revision,study,max_rows=256L,confidence_metadata=NULL,m1=FALSE,m2=FALSE,rc1=FALSE,rc2=FALSE,evaluation_profile=NULL) {
    need<-sl_c12a_need
    q<-sl_c14c_resolve(source,profile,namespace,revision,study,max_rows,confidence_metadata,m1=m1,m2=m2,rc1=rc1,rc2=rc2)
    reg<-q$registry;st<-q$inputs$structural
    aliases<-st$declaration$index$authoring_aliases
    root<-Filter(function(r)identical(r$study,st$study),st$declaration$roots)[[1L]]
    scope<-sl_i3_path(namespace,"study",study)
    mod<-sl_i3_path(namespace,"module")
    requests<-list()
    target_key<-function(a){
        a<-sl_b_ungroup(a)
        need(a$tag=="target_identity","METRIC_TARGET_BINDING","explicit target identity required")
        k<-sl_resolve(reg,aliases,scope,"target",a$name)
        need(sl_key_token(k) %in% names(q$target_contracts),"METRIC_TARGET_BINDING","selected target required")
        k
    }
    for(k in root$B$E){
        x<-sl_reg_get(reg,k,"evaluation")$payload;a<-sl_b_ungroup(x$expression)
        need(a$tag=="call"&&a$callee$tag=="name","METRIC_CALL","registered metric call required")
        n<-a$callee$name
        legacy_bias<-n=="bias"&&length(a$arguments)==2L&&
            identical(a$arguments[[2L]]$name,"uncertainty")&&
            identical(sl_b_ungroup(a$arguments[[2L]]$expression)$name,"none")
        if(rc2&&!legacy_bias){
            requests[[sl_key_token(k)]]<-sl_rc3_request_local(reg,aliases,scope,mod,q$inventory,
                q$target_contracts,requests,k,a,evaluation_profile)
            next
        }
        if(rc1){
            r<-sl_m1_evaluation_local(reg,aliases,scope,q$inventory,k,a)
            need(identical(r$template$operation,"bias"),"RC1_BIAS","estimate bias with no uncertainty required")
            t<-sl_d_target_get(reg,r$target)
            if(identical(t$carrier$kind,"array")){
                r$template_key<-sl_key("metric",sl_i3_path("RC1","structured_bias",t$coordinates),"r1")
                r$template<-list(operation="structured_error_first_moment",uncertainty="none",
                    coordinates=t$coordinates)
            }
            requests[[sl_key_token(k)]]<-r
            next
        }
        if(m1&&!m2){
            requests[[sl_key_token(k)]]<-sl_m1_evaluation_local(reg,aliases,scope,q$inventory,k,a)
            next
        }
        if(n=="mcse"){
            need(sl_f_call(a,"mcse",1L),"METRIC_MCSE","one preceding evaluation required")
            b<-sl_b_ungroup(a$arguments[[1L]]$expression)
            need(b$tag=="name","METRIC_MCSE","named evaluation required")
            ek<-sl_resolve(reg,aliases,scope,"evaluation",b$name)
            r<-requests[[sl_key_token(ek)]]
            need(!is.null(r)&&r$form=="metric","METRIC_MCSE","preceding metric evaluation required")
            requests[[sl_key_token(k)]]<-list(form="uncertainty",key=k,operand=ek,
                method="delta_sqrt_mean_squared_error",status="UncertaintyPending",
                conditions=list("complete_cohort","at_least_two_units","positive_mean_squared_error",
                    "finite_second_moment_of_contributions","iid_outer_unit_premise"),value=NULL)
            next
        }
        mk<-sl_resolve(reg,aliases,mod,"metric",n)
        mt<-sl_reg_get(reg,mk,"metric")$payload
        template<-if(m2)sl_m2_metric_local(mt,profile)else sl_metric_rmse_template(mt,need)
        slots<-c(template$target_slot,template$estimate_slot,template$truth_slot)
        need(all(vapply(a$arguments,function(b)!is.null(b$name),logical(1))),
            "METRIC_ARGUMENTS","explicit named metric arguments required")
        an<-vapply(a$arguments,function(b)b$name,character(1))
        need(!anyDuplicated(an)&&setequal(an,c(slots,if(m2)"uncertainty")),"METRIC_ARGUMENTS","exact metric slots required")
        actual<-setNames(lapply(a$arguments,function(b)sl_b_ungroup(b$expression)),an)
        tk<-target_key(actual[[slots[1L]]])
        if(m2){
            need(identical(actual$uncertainty$tag,"name")&&identical(actual$uncertainty$name,"none"),
                 "M2_UNCERTAINTY","explicit uncertainty = none required")
            need(identical(sl_d_target_get(reg,tk)$coordinates,template$coordinates),
                 "M2_METRIC_COORDINATES","metric signature differs from exact target coordinates")
        }else need(sl_b_type_same(sl_d_target_get(reg,tk)$carrier,sl_c_type("Real"))$status=="satisfied",
            "METRIC_TYPES","scalar Real target required")
        b<-actual[[slots[2L]]]
        need(b$tag=="field"&&b$object$tag=="name","METRIC_PORT","explicit method port required")
        pk<-sl_resolve(reg,aliases,scope,"method",b$object$name)
        port<-q$inventory[[sl_key_token(pk)]]$ports[[b$name]]
        need(!is.null(port)&&is.null(port$confidence)&&is.null(port$standard_error),"METRIC_PORT","known estimate port required")
        need(identical(sl_key_token(port$target),sl_key_token(tk)),"METRIC_TARGET_ALIGNMENT","estimate target differs from metric target")
        t<-actual[[slots[3L]]]
        need(sl_f_call(t,"reference",1L),"METRIC_REFERENCE","explicit reference request required")
        rk<-target_key(t$arguments[[1L]]$expression)
        need(identical(sl_key_token(rk),sl_key_token(tk)),"METRIC_TARGET_ALIGNMENT","reference target differs from metric target")
        requests[[sl_key_token(k)]]<-list(form="metric",key=k,template_key=mk,template=template,
            target=tk,producer=pk,output=b$name,reference_target=rk,
            population="eligible",eligibility="all_registered_outer_units_in_scenario",
            denominator_policy="complete_declared_eligible_cohort",missing_operands="withhold_point_estimate",
            replication_obligation="pending_replication_contract",status="ContractCandidate",value=NULL)
    }
    if(m2&&!rc1)need(length(requests)==2L&&setequal(
        vapply(requests,function(r)r$template$coordinates,character(1)),
        c("m2_bivariate_features_r1","m2_bivariate_covariance_r1")),
        "M2_EVALUATIONS","one registered evaluation required per structured target")
    scenarios<-lapply(q$scenarios,function(z){
        out<-list()
        for(r in requests){
            if(r$form!="metric"){out[[sl_key_token(r$key)]]<-r;next}
            p<-z$methods[[sl_key_token(r$producer)]]$ports[[r$output]]$role
            id<-z$instances[[sl_key_token(r$target)]]
            need(identical(p$identity,id),"METRIC_TARGET_ALIGNMENT","scenario estimate identity mismatch")
            target<-sl_d_target_get(reg,r$target)
            carrier<-target$carrier
            if(rc1&&identical(carrier$kind,"array"))
                carrier<-sl_d_target_array_type(carrier,target$context_schema,sl_d_context_values(id))
            if(identical(r$template$operation,"vector_mse"))
                need(prod(as.double(sl_c4_shape(carrier)))^2<=4096,
                    "RC3_METRIC_RESOURCE","MSE matrix exceeds the existing 4096-cell array profile")
            truth<-sl_d_role(reg,"Truth",id,carrier)
            # Exact is a requested reference form, not admitted evidence.
            bounded<-identical(r$reference_contract,"certified_scalar")
            ref<-sl_d_reference(reg,id,if(bounded)"Bounded"else"Exact","source_target_request","source_target_contract")
            rule<-if(bounded)"error_with_reference"else if(m1&&r$template$operation=="coverage")"covers"else"error"
            relation<-sl_d_relation(reg,rule,p,truth,ref)
            out[[sl_key_token(r$key)]]<-list(contract=r,estimate=p,truth=truth,reference=ref,
                relation=relation,reference_admitted=FALSE,aggregation_authorized=FALSE,
                value=NULL,status="ContractCandidate")
        }
        out
    })
    list(schema="SimLang-C1.4D-metric-binding-candidate-v0.1",ports=q,requests=requests,
        scenarios=scenarios,scientific_ir=FALSE,scientific_admission=FALSE,
        aggregation_authorized=FALSE,uncertainty_authorized=FALSE,authorization_granted=FALSE,
        runnable=FALSE,dispatch_authorized=FALSE)
}
sl_c14d_check <- function(candidate,source,profile,namespace,revision,study,max_rows=256L) {
    sl_c12a_need(identical(candidate,sl_c14d_resolve(source,profile,namespace,revision,study,max_rows)),
        "METRIC_REPLAY","metric binding differs from source reconstruction")
    invisible(TRUE)
}
