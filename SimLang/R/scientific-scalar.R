# A reached guard is not a disposition until it is checked against the
# registered port and the effective, authorized operand.
sl_sr_log_formal_local <- function(expression,exp_required=FALSE) {
    inner<-sl_sr_unary_local(expression,"exp")
    if(is.null(inner)&&exp_required)return(NULL)
    operand<-sl_sr_unary_local(if(is.null(inner))expression else inner,"log")
    if(identical(operand$tag,"name"))operand$name
}

sl_sr_admit_domain_local <- function(ctx,task,method,outputs,admitted,session) {
    for(n in names(outputs)){
        output<-outputs[[n]]
        r<-output$record
        expression<-method$ports[[n]]$syntax$expression
        formal<-sl_sr_log_formal_local(expression)
        if(is.null(formal)||!formal%in%names(method$inputs))next
        sl_m1_access_local(ctx,method$owner,"input",formal)
        operand<-session$state$store[[formal]]
        if(is.null(operand)||!identical(operand$status,"Available")||
            !identical(operand$outcome$type$kind,"scalar"))next
        x<-sl_c4_values(operand$outcome)
        exact<-identical(unname(unlist(operand$element_exactness)),TRUE)
        guard<-sl_c2_primitive_guard("call","log",as.list(x),exact)
        if(is.null(guard)||!guard$diagnostic)next

        declaration<-sl_m1_method_source_local(ctx,method,method$owner)
        source_port<-Filter(function(stmt)identical(stmt$tag,"output")&&identical(stmt$name,n),
            declaration$body)
        sl_w1b_need(length(source_port)==1L&&identical(
            sl_i3_canonical(sl_ast_payload(source_port[[1L]]$expression)),
            sl_i3_canonical(sl_ast_payload(expression))),
            "SCIENTIFIC_FAILURE_CUSTODY","source occurrence must match the normalized registered port")
        source_expression<-source_port[[1L]]$expression
        text<-sl_5d_text(ctx$text,source_expression)
        ast<-sl_parse(charToRaw(enc2utf8(text)),ctx$profile,"expression")$tree
        node<-sl_sr_unary_local(ast,"exp")
        if(is.null(node))node<-sl_b_ungroup(ast)
        expected<-sl_c4_catalog(sl_rc2_catalog_local())[[sl_i3_path("call","log")]]$key
        proof<-Filter(function(t)identical(t$event,"proved_domain_failure"),r$result$trace)
        sl_w1b_need(identical(r$status,"Diagnostic")&&identical(r$result$outcome$code,guard$code)&&
            length(proof)==1L&&identical(proof[[1L]]$span,sl_i3_canonical(node$span))&&
            identical(proof[[1L]]$details$key,expected)&&
            identical(proof[[1L]]$details$source,operand$outcome$provenance)&&
            identical(proof[[1L]]$details$bits,sl_a4_hex(x))&&
            identical(proof[[1L]]$details$code,guard$code),
            "SCIENTIFIC_FAILURE_CUSTODY","reached registered log guard must match the exact authorized operand")
        evidence<-list(rule="required_log_nonpositive_r1",invocation=method$owner,port=r$port,
            definition=r$definition,expression_sha256=sl_w1e4_hash(expression),
            source_span=source_expression$span,plan_id=task$plan_id,
            unit=task$unit,observation_sha256=r$observation_sha256,operand_sha256=sl_w1e4_hash(operand),
            shared_links_sha256=sl_w1e4_hash(session$links),output_sha256=output$sha256,guard=proof[[1L]])
        admitted[[n]]$status<-"TerminalScientificFailure"
        admitted[[n]]$reason<-"registered_mathematical_domain"
        admitted[[n]]$terminal_evidence<-list(record=evidence,sha256=sl_w1e4_hash(evidence))
    }
    admitted
}

# A finite registered hierarchical model. All evaluated parameters are fixed
# premises of the generator; this witness never reads a latent realization.
sl_sr_count_basis_local <- function(ctx,sid,a) {
    h<-ctx$plan$identity
    b<-h$blocks[[sid]]
    reg<-ctx$verified$ir$rho
    g<-sl_reg_get(reg,h$generator,"generator")$payload
    stream<-b$streams[[a$name]]
    parents<-unlist(g$draws[[a$name]]$parents,use.names=FALSE)
    if(!identical(stream$law,"Poisson")||!identical(stream$visibility,"observed")||
        stream$count<1L||length(parents)!=1L||length(sl_c4_shape(stream$type))!=1L)return(NULL)
    sl_m1_access_local(ctx,h$generator,"observed",a$name)
    parent<-parents[[1L]]
    latent<-b$streams[[parent]]
    if(!identical(latent$law,"Normal")||!identical(latent$visibility,"private")||
        latent$count!=1L||length(sl_c4_shape(latent$type))||length(g$draws[[parent]]$parents))return(NULL)
    source<-sl_b_ungroup(ctx$entries[[a$name]]$rule$law)
    rate<-if(sl_f_call(source,"Poisson",1L))sl_sr_unary_local(source$arguments[[1L]]$expression,"exp")
    if(!identical(rate$tag,"binary")||!identical(rate$operator,"+"))return(NULL)
    left<-sl_b_ungroup(rate$left)
    right<-sl_b_ungroup(rate$right)
    is_parent<-function(x)identical(x$tag,"name")&&identical(x$name,parent)
    fixed<-if(is_parent(right))left else if(is_parent(left))right else NULL
    if(is.null(fixed))return(NULL)
    env<-lapply(b$premises,function(x)sl_c_binding(x$type,authorized=TRUE))
    store<-lapply(b$premises,function(x)sl_e4_input(x$outcome,x$type))
    for(n in names(env))sl_m1_access_local(ctx,h$generator,"input",n)
    law<-sl_e4_core("fixed parent law",ctx$profile,env,store,"registered-parent",
        ctx$entries[[parent]]$rule$law,rc2=TRUE)
    z<-sl_e4_core("fixed log rate",ctx$profile,env,store,"registered-log-rate",fixed,rc2=TRUE)
    if(!identical(law$status,"Available")||!identical(law$outcome$type$law,"Normal")||
        !sl_d4_exact(z))return(NULL)
    p<-sl_rc2_law_values_local(law$outcome$payload$rc2)
    intercept<-sl_m1_numeric_bits_local(z,"SCIENTIFIC_MODEL")
    if(p$mean!=0||p$variance<=0||p$variance>1||intercept< -2||intercept> -1)return(NULL)
    list(profile="fixed_iid_normal_conditional_poisson_r1",scenario=sid,producer=h$generator,
        component=a$name,shared_parent=parent,count=stream$count,finite_moment_order=4L,
        positive_conditioning_probability=TRUE,allocation_sha256=sl_w1e4_hash(h$allocation$config),
        law_sha256=sl_w1e4_hash(list(source,ctx$entries[[parent]]$rule$law,law$outcome,
            z$outcome,stream$request_template$contract,latent$request_template$contract)))
}

sl_sr_contributions_local <- function(ctx,s,sid,indices,e) {
    port<-ctx$verified$scenarios[[sid]]$methods[[sl_key_token(e$producer)]]$ports[[e$output]]$role
    rows<-lapply(indices,function(i){
        unit<-sl_rc2_unit_key_local(ctx$plan,as.integer(i-1L))
        state<-s$status[[i]]
        receipt<-if(state=="Recorded")s$terminal[[i]]$record
        m<-receipt$methods[[sl_key_token(e$producer)]]
        use<-m$admission[[e$output]]
        a<-m$outputs[[e$output]]
        row<-list(unit=unit,observation_sha256=receipt$observation$sha256,
            state=state,selected=NA,failed=NA,value=NA_real_)
        if(is.null(use)){
            if(state=="Recorded")row$state<-"GeneratorUnavailable"
            return(row)
        }
        sl_w1b_need(identical(use$role,port)&&identical(use$unit,unit)&&
            identical(use$output_sha256,a$sha256)&&identical(a$sha256,sl_w1e4_hash(a$record))&&
            identical(a$record$observation_sha256,row$observation_sha256),
            "SCIENTIFIC_COHORT_CUSTODY","effective output must align with its scientific unit and observation")
        row$state<-use$status
        if(identical(use$status,"Withheld")&&identical(a$record$result$outcome$code,"INTERNAL_ERROR"))
            row$state<-"ComputationalFailure"
        if(use$status=="Admitted"){
            row$selected<-TRUE
            row$failed<-FALSE
            row$value<-sl_m1_numeric_bits_local(a$record$result,"SCIENTIFIC_CONTRIBUTION")
        }else if(use$status=="TerminalScientificFailure"){
            row$selected<-FALSE
            row$failed<-TRUE
        }
        row
    })
    list(port=port$qualifiers$port,rows=rows)
}

sl_sr_counts_local <- function(rows,selected) {
    state<-vapply(rows,function(r)r$state,character(1))
    list(registered=length(rows),eligible=length(rows),ineligible=0L,unknown_eligibility=0L,
        recorded=as.integer(sum(!state%in%c("Pending","Running","Interrupted"))),
        pending=as.integer(sum(state=="Pending")),running=as.integer(sum(state=="Running")),
        interrupted=as.integer(sum(state=="Interrupted")),valid_port=as.integer(sum(state=="Admitted")),
        scientific_failure=as.integer(sum(state=="TerminalScientificFailure")),
        generator_unavailable=as.integer(sum(state=="GeneratorUnavailable")),
        unresolved=as.integer(sum(state=="Withheld")),
        computational_failure=as.integer(sum(state=="ComputationalFailure")),
        selected=as.integer(sum(selected,na.rm=TRUE)),unknown_selection=as.integer(sum(is.na(selected))))
}

sl_sr_withheld_local <- function(reason,status="Withheld") {
    list(status=status,reason=reason,value=NULL,denominator=NULL)
}

sl_sr_point_local <- function(values,selected,reference,operation) {
    pop<-sl_c4_population_summary(selected)
    if(!pop$classification_complete)return(sl_sr_withheld_local("unresolved_selection"))
    if(pop$included==0L)return(sl_sr_withheld_local("empty_selected_cohort","UndefinedEmptyCohort"))
    values<-values[selected]
    if(is.null(reference)||any(!is.finite(values)))return(sl_sr_withheld_local("incomplete_admitted_operands"))
    point<-sl_c4_point_functional(values,reference$point,operation,pop$included,pop$included)
    if(point$status!="Available")return(point[c("status","reason","value","denominator")])
    bounds<-if(reference$form=="Bounded")sl_sr_loss_bounds_local(values,reference$bounds,operation)
    if(reference$form=="Bounded"&&(is.null(bounds)||any(!is.finite(bounds))))
        return(sl_sr_withheld_local("certified_loss_enclosure_unavailable"))
    c(point[c("status","reason","value","denominator")],list(reference_enclosure=bounds))
}

sl_sr_sd_mean_bounds_local <- function(x) {
    a<-sl_inf_arithmetic_local
    n<-length(x)
    if(n<2L||any(!is.finite(unlist(x))))return(NULL)
    total<-function(v)Reduce(function(x,y)a(x,y,"+"),v,init=c(0,0))
    center<-a(total(x),n,"/")
    squares<-lapply(x,function(z){
        d<-a(z,center,"-")
        lo<-if(d[[1L]]<=0&&d[[2L]]>=0)0 else min(abs(d))
        hi<-max(abs(d))
        c(max(0,a(lo,lo,"*")[[1L]]),a(hi,hi,"*")[[2L]])
    })
    sl_sr_root_bounds_local(a(total(squares),n*(n-1),"/"))
}

sl_sr_mcse_bounds_local <- function(x,reference,operation) {
    a<-sl_inf_arithmetic_local
    errors<-lapply(x,function(y)a(y,reference$point,"-"))
    mse_se<-sl_sr_sd_mean_bounds_local(lapply(errors,function(d)a(d,d,"*")))
    bias_se<-sl_sr_sd_mean_bounds_local(lapply(x,function(v)c(v,v)))
    if(is.null(mse_se)||is.null(bias_se))return(NULL)
    radius<-max(abs(a(reference$bounds,reference$point,"-")))
    change<-a(a(2,radius,"*"),bias_se,"*")[[2L]]
    result<-c(max(0,a(mse_se[[1L]],change,"-")[[1L]]),a(mse_se[[2L]],change,"+")[[2L]])
    if(operation=="mse")return(result)
    risk<-sl_sr_loss_bounds_local(x,reference$bounds,"mse")
    if(any(!is.finite(risk))||risk[[1L]]<=0)return(NULL)
    root<-sl_sr_root_bounds_local(risk)
    if(is.null(root)||root[[1L]]<=0)return(NULL)
    a(result,a(2,root,"*"),"/")
}

sl_sr_mcse_local <- function(cell) {
    operation<-cell$operation
    selected<-cell$selected
    n<-length(selected)
    unavailable<-function(reason)sl_sr_withheld_local(reason)
    if(cell$report$status!="Available")return(unavailable("point_unavailable"))
    k<-sum(selected)
    if(n<2L||k<2L)return(unavailable("insufficient_independent_replications"))
    if(!length(cell$models)||any(vapply(cell$models,is.null,logical(1))))
        return(unavailable("registered_hierarchical_model_unestablished"))
    result<-list(status="ModelBasedMCSEAvailable",reason=NULL,value=NULL,
        denominator=as.integer(k),outer_denominator=n,covariance_denominator=n-1L,
        selected_variance_denominator=as.integer(k-1L),ratio_covariance_factor=NULL,
        reference_sensitivity=NULL,observed_zero_variation=FALSE,
        population_zero_variance_established=FALSE,
        model="fixed_iid_normal_conditional_poisson_r1",
        moment_order=if(operation%in%c("mse","rmse"))4L else 2L)
    if(operation=="failure_rate"){
        result$value<-sl_c4_binary_rate_mcse(sum(cell$values),n)
        result$observed_zero_variation<-all(cell$values==cell$values[[1L]])
        return(result)
    }
    reference<-cell$reference
    losses<-cell$values[selected]-reference$point
    if(operation%in%c("mse","rmse")){
        sq<-losses^2
        if(any(sq==0&losses!=0))return(unavailable("unrepresentable_moment_contribution"))
        losses<-sq
    }
    if(any(!is.finite(losses)))return(unavailable("unrepresentable_moment_contribution"))
    y<-numeric(n)
    y[selected]<-losses
    key<-sl_key_token(cell$report$evaluation)
    columns<-if(cell$conditional)c(key,"success_selector")else key
    v<-if(cell$conditional)list(y,as.double(selected))else list(y)
    premises<-setNames(rep(TRUE,4L),
        c("fixed_iid_outer","finite_second_moment","population_regular","reference_compatible"))
    preview<-sl_c4_regular_delta(v,cell$units,cell$units,columns,columns,as.integer(n),
        if(cell$conditional)"conditional_ratio"else"identity",premises)
    if(!identical(preview$status,"ConditionalNumericalPreviewAvailable"))
        return(unavailable(preview$reason))
    factor<-if(cell$conditional)k*(n-1)/(n*(k-1))else 1
    se<-unname(preview$mcse[[1L]])*sqrt(factor)
    if(operation=="rmse"){
        risk<-if(reference$form=="Bounded")sl_sr_loss_bounds_local(cell$values[selected],reference$bounds,"mse")else mean(losses)
        if(any(!is.finite(risk))||min(risk)<=0)return(unavailable("nonregular_root_risk"))
        se<-se/(2*cell$report$value)
    }
    if(reference$form=="Bounded"&&operation%in%c("rmse","mse")){
        bounds<-sl_sr_mcse_bounds_local(cell$values[selected],reference,operation)
        if(is.null(bounds)||any(!is.finite(bounds)))return(unavailable("reference_sensitivity_unavailable"))
        result$reference_sensitivity<-as.list(bounds)
    }
    if(!is.finite(se))return(unavailable("unrepresentable_mcse"))
    result$value<-se
    result$ratio_covariance_factor<-if(cell$conditional)factor else NULL
    result$observed_zero_variation<-all(losses==losses[[1L]])
    result
}

sl_sr_cell_local <- function(ctx,s,sid,indices,e,preceding) {
    get_cell<-function(key) {
        cell<-preceding[[sl_key_token(key)]]
        sl_w1b_need(!is.null(cell)&&identical(cell$report$evaluation,key),
            "SCIENTIFIC_EVALUATION_CUSTODY","registered operand evaluation must precede dependent request")
        cell
    }
    if(e$form=="uncertainty"){
        cell<-get_cell(e$operand)
        return(list(report=c(list(evaluation=e$key,operand=e$operand,operation="mcse",
            population=cell$report$population,cohort=cell$report$cohort),
            sl_sr_mcse_local(cell))))
    }
    conditional<-identical(e$population,"successful")
    if(e$form=="comparison"){
        left<-get_cell(e$operands[[1L]])
        right<-get_cell(e$operands[[2L]])
        left_ref<-left$reference
        right_ref<-right$reference
        sl_w1b_need(identical(left$units,right$units)&&identical(left$observations,right$observations)&&
            identical(left_ref$sha256,right_ref$sha256)&&identical(left_ref$target,right_ref$target),
            "SCIENTIFIC_PAIR_CUSTODY","paired units, observations and mathematical reference must align")
        successful<-sl_c4_population_intersection(left$successful,right$successful)
        selected<-if(conditional)successful else rep(TRUE,length(successful))
        models<-c(left$models,right$models)
        compatible<-length(models)==2L&&all(vapply(models,function(m)!is.null(m$basis),logical(1)))&&
            identical(models[[1L]]$basis,models[[2L]]$basis)
        partial<-left$partial||right$partial
        reference<-list(point=0,form="Exact")
        values<-left$values-right$values
        point<-if(!conditional&&partial)sl_sr_withheld_local("partial_estimator_unconditional")else
            if(conditional&&!compatible&&any(selected,na.rm=TRUE))
                sl_sr_withheld_local("positive_joint_conditioning_unestablished")else
                sl_sr_point_local(values,selected,reference,"bias")
        report<-c(list(evaluation=e$key,operation="paired_difference",target=e$target,operands=e$operands,
            population=e$population,cohort=list(registered=length(selected),eligible=length(selected),
                selected=sum(selected,na.rm=TRUE),unknown_selection=sum(is.na(selected)),
                jointly_successful=sum(successful,na.rm=TRUE),left=left$report$cohort,right=right$report$cohort),
            reference_sha256=left_ref$sha256,reference_cancellation="same_fixed_target"),point)
        return(list(report=report,units=left$units,values=values,selected=selected,conditional=conditional,
            reference=reference,operation="bias",models=if(compatible)models else list()))
    }

    contributions<-sl_sr_contributions_local(ctx,s,sid,indices,e)
    rows<-contributions$rows
    model<-ctx$report_conditional_models[[sl_rc3_port_token_local(contributions$port)]]
    p<-ctx$verified$scenarios[[sid]]$methods[[sl_key_token(e$producer)]]$ports[[e$output]]
    partial<-!is.null(sl_sr_log_formal_local(p$syntax$expression))
    successful<-vapply(rows,function(r)r$selected,logical(1))
    selected<-if(conditional)successful else rep(TRUE,length(rows))
    values<-vapply(rows,function(r)r$value,numeric(1))
    cohort<-sl_sr_counts_local(rows,selected)
    reference<-NULL
    if(e$form=="failure_rate"){
        operation<-"failure_rate"
        values<-as.double(vapply(rows,function(r)r$failed,logical(1)))
        f<-sl_fixed_terminal_failure_local(cohort$eligible,
            cohort$pending+cohort$running+cohort$interrupted,cohort$unresolved+cohort$computational_failure+cohort$generator_unavailable,
            cohort$scientific_failure)
        point<-f[c("status","reason","value","denominator")]
    }else{
        operation<-e$template$operation
        reference<-sl_sr_reference_read_local(ctx,sid,e)
        point<-if(!conditional&&partial)sl_sr_withheld_local("partial_estimator_unconditional")else
            if(conditional&&is.null(model)&&any(selected,na.rm=TRUE))
                sl_sr_withheld_local("positive_conditioning_unestablished")else
                sl_sr_point_local(values,selected,reference,operation)
    }
    public_reference<-if(!is.null(reference))c(reference[c("form","sha256")],
        list(uncertainty=if(reference$form=="Bounded")"deterministic_numerical_reference_enclosure"else"exact_reference"))
    report<-c(list(evaluation=e$key,operation=operation,target=e$target,port=contributions$port,
        population=e$population,cohort=cohort,reference=public_reference),point)
    list(report=report,units=vapply(rows,function(r)sl_w1e4_hash(r$unit),character(1)),
        observations=lapply(rows,function(r)r$observation_sha256),values=values,selected=selected,
        successful=successful,conditional=conditional,reference=reference,operation=operation,
        partial=partial,models=list(model))
}
