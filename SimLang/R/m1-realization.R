# C04/R02: both method definitions are realized by one typed expression loop.
# Exactness on the represented input is not exactness of the ideal draw.
sl_m1_access_local <- function(context,key,kind,name=NULL) {
    parts <- c(list(sl_key_token(key),kind),if(!is.null(name))list(name))
    node <- do.call(sl_i3_path,parts)
    if(!is.null(context$oracle) && identical(sl_key_token(key),context$oracle$registration[["consumer"]]))
        return(sl_finite_oracle_access_local(context,key,kind,name,node))
    a <- context$verified$access[[node]]
    sl_w1b_need(!is.null(a) && a$status %in% c("authorized","no_external_information"),
        "M1_ACCESS","unresolved scientific information use")
    if(!is.null(a$information)){
        fresh <- sl_d_access(context$verified$policy,key,a$information)
        sl_w1b_need(identical(fresh,a$access)&&fresh$status=="authorized"&&!fresh$oracle,
            "M1_ACCESS","exact consumer grant required for realized input")
    }
    invisible(TRUE)
}

sl_m1_numeric_bits_local <- function(result, code) {
    x <- result$outcome
    sl_w1b_need(identical(result$status,"Available") && identical(x$type$kind,"scalar") &&
        length(x$payload$items)==1L && identical(x$payload$items[[1L]]$kind,"binary64"),
        code,"available represented scalar required")
    sl_c3_represented_scalar(x$payload$items[[1L]]$bits,code,"finite represented scalar required")
}

sl_m1_method_source_local <- function(context,method,key) {
    ir <- context$verified$ir
    registered <- sl_reg_get(ir$rho,key,"method")$payload
    def <- sl_reg_get(ir$rho,method$definition,"method")$payload
    declarations <- Filter(function(y)y$tag=="method_declaration" &&
        identical(sl_key("method",sl_i3_path(ir$rho$lineage,"module",y$name),key$revision),method$definition),
        context$ast)
    sl_w1b_need(length(declarations)==1L &&
        identical(sl_i3_canonical(sl_ast_payload(declarations[[1L]]$body)),def$body) &&
        identical(sl_i3_canonical(method$procedure),registered$procedure),
        "M1_METHOD_CUSTODY","exact normalized definition and invocation required")
    declarations[[1L]]
}

sl_m1_realize_method_local <- function(context,task,key,x,observation_sha256,rounded,session=NULL,shared=list(),retained_fits=NULL) {
    ir <- context$verified$ir
    token <- sl_key_token(key)
    m <- context$verified$scenarios[[task$unit$scenario]]$methods[[token]]
    declaration <- sl_m1_method_source_local(context,m,key)
    if(isTRUE(context$rc1)&&!isTRUE(context$rc2))session<-sl_rc1_session_local(context,task,key,m,x,observation_sha256,shared)
    if(is.null(session)){
        # The verified plan restricts the inputs to the public extent and the
        # observed projection. There is no numeric target/reference input.
        bindings <- lapply(m$inputs,function(b)sl_c_binding(b$expected,authorized=TRUE))
        for(n in names(bindings))sl_m1_access_local(context,key,"input",n)
        inputs <- setNames(lapply(names(m$inputs),function(name){
            b <- m$inputs[[name]]
            if(identical(b$actual$source$form,"context"))
                return(sl_m1_exact_scalar_local(b$expected,b$actual$value,name))
            sl_w1b_need(identical(b$actual$source$form,"observed")&&
                identical(b$actual$source$owner,task$port$producer)&&
                identical(b$actual$source$name,task$port$output),"M1_OBSERVED_INPUT",
                "exact authorized observation producer and projection required")
            value <- sl_a4_realize(b$expected,as.list(x),"native",paste0("observed-",name),
                if(context$m2)sl_c4_shape(b$expected)else task$count)
            sl_w1b_need(identical(value$status,"Available"),
                "M1_OBSERVED_VALUE","valid represented observation required")
            value
        }),names(m$inputs))
        if(!context$m2)inputs <- inputs[c("n","X")]
        base <- sl_e4_start(bindings,inputs,context$profile)
        state <- sl_e4_replay(base,context$profile)
    }else{
        base <- session$base
        state <- session$state
    }
    outputs <- list();adapter_fits<-list()
    for(stmt in declaration$body) {
        if(!stmt$tag %in% c("binding","output"))next
        n <- stmt$name
        sl_m1_access_local(context,key,if(stmt$tag=="binding")"local"else"port",n)
        checked<-if(stmt$tag=="binding")m$locals[[n]]else m$ports[[n]]
        syntax<-if(is.null(m$inference))stmt$expression else
            sl_inf_branch_local(stmt$expression,m$inputs)$expression
        expr <- sl_5d_text(context$text,syntax)
        id <- paste0(stmt$tag,":",n)
        if(stmt$tag=="binding"&&identical(checked$active,FALSE))next
        if(!is.null(checked$guard))
            sl_m1_access_local(context,key,"input",checked$guard$formal)
        if(isTRUE(context$rc2)&&!is.null(checked$adapter)){
            adapter_fits[[n]]<-if(is.null(retained_fits))
                sl_rc2_fit_from_state_local(context,task,key,n,checked$adapter,state,observation_sha256)else retained_fits[[n]]
            next
        }
        result <- if(!is.null(checked$inference)){
            sl_inf_realize_port_local(checked,state,outputs,context,id,expr)
        }else if(stmt$tag=="binding"&&!is.null(checked$projection)){
            q<-checked$projection
            if(q$kind=="likelihood_ratio"){
                read<-lapply(c("x","y"),function(n)sl_c4_values(state$store[[n]]$outcome))
                sl_inf_lr_local(adapter_fits[[q$fit]],adapter_fits[[q$restricted]],read[[1L]],read[[2L]],id)
            }else sl_inf_coordinate_local(adapter_fits[[q$fit]],q,id)
        }else if(isTRUE(context$rc2)){
            if(!is.null(checked$projection))sl_regression_projection_local(adapter_fits[[checked$projection$fit]],id,checked$projection)
            else if(is.null(checked$coefficient))sl_e4_core(expr,context$profile,state$env,state$store,id,
                rc2=TRUE,dimensions=state$dimensions,domain_trace=stmt$tag=="output"&&
                    !is.null(context$plan$identity$evaluation_profile))
            else sl_rc2_coefficient_outcome_local(adapter_fits[[checked$coefficient]],id)
        }else sl_w1c4_core(base,state,expr,context$profile,id)
        if(stmt$tag=="binding"){
            # The W1C evaluator treats submitted binary64 operands as exact
            # represented inputs. An all-equal rounded draw cannot certify
            # exact mathematical zero SD for the registered procedure.
            if(!isTRUE(context$rc1) && rounded && sl_f_call(stmt$expression,"sd",1L) &&
                identical(result$status,"Available") && sl_m1_numeric_bits_local(result,"M1_SD")==0){
                result <- sl_e4_record(sl_a4_unavailable(result$outcome$type,"UNRESOLVED_ZERO_SD",
                    sl_a4_provenance(id,"sample_sd"),"rounded observation does not establish zero ideal SD"))
            }
            if(identical(result$status,"Diagnostic")){
                result <- sl_e4_record(sl_a4_unavailable(m$locals[[n]]$annotation$type,
                    "M1_LOCAL_DIAGNOSTIC",sl_a4_provenance(id,"method_local"),result$outcome$code))
            }
            state <- sl_w1c4_add(state,n,result,arrays=context$m2 || !is.null(session))
        }else{
            role <- m$ports[[n]]$role
            sl_d_role_check(ir$rho,role)
            if(identical(result$status,"Available")){
                t <- result$outcome$type
                compatible <- if((context$m2||isTRUE(context$rc2))&&(!isTRUE(context$rc1)||role$carrier$kind=="array"))identical(t$kind,"array")&&sl_c_numeric(t)&&
                    identical(sl_d_array_shape(t),sl_d_array_shape(role$carrier)) else identical(t,role$carrier)
                sl_w1b_need(compatible,"M1_PORT_CARRIER","wrong realized carrier")
            }
            row <- list(unit=task$unit,port=role$qualifiers$port,role=role,
                definition=m$definition,procedure=m$procedure,plan_id=task$plan_id,
                observation_sha256=observation_sha256,status=result$status,result=result)
            outputs[[n]] <- list(record=row,sha256=sl_w1e4_hash(row))
        }
    }
    sl_w1b_need(identical(names(outputs),names(m$ports)),"M1_METHOD_PORTS","exact output inventory required")
    answer <- list(executor="m1-common-w1c-r1",invocation=key,definition=m$definition,
        unit=task$unit,observation_sha256=observation_sha256,outputs=outputs)
    if(isTRUE(context$rc1))answer$shared_inputs<-session$links
    if(isTRUE(context$rc2))answer$adapter_fits<-adapter_fits
    answer
}

sl_m1_port_check_local <- function(context,task,key,name,receipt,observation_sha256) {
    ir <- context$verified$ir
    m <- context$verified$scenarios[[task$unit$scenario]]$methods[[sl_key_token(key)]]
    row <- receipt$record
    sl_c3_output_port_view(ir$rho,m$ports[[name]]$role,row,task$unit)
    sl_w1b_need(identical(receipt$sha256,sl_w1e4_hash(row)) &&
        identical(row$definition,m$definition) && identical(row$procedure,m$procedure) &&
        identical(row$observation_sha256,observation_sha256) &&
        identical(row$plan_id,task$plan_id) && identical(row$status,row$result$status),
        "M1_PORT_CUSTODY","exact producer, procedure, observation and result version required")
    if(identical(row$status,"Available")){
        if((context$m2||isTRUE(context$rc2))&&(!isTRUE(context$rc1)||row$role$carrier$kind=="array")){
            sl_w1b_need(identical(row$result$outcome$type,m$ports[[name]]$expression$contract$type),
                "M2_PORT_CARRIER","realized expression differs from the static carrier")
            sl_m2_structured_bits_local(row$result,sl_c4_shape(row$role$carrier))
            return(invisible(TRUE))
        }
        sl_w1b_need(identical(row$result$outcome$type,row$role$carrier),
            "M1_PORT_CARRIER","wrong represented scientific carrier")
        if(row$role$role=="ConfidenceSet"){
            sl_w1b_need(identical(row$result$outcome$schema,"SimLang-W1C4-interval-preview-v0.1") &&
                identical(row$result$outcome$payload$kind,"closed_interval"),
                "M1_INTERVAL_CARRIER","represented closed interval required")
            p <- row$result$outcome$payload
            lo <- sl_c3_represented_scalar(p$lower_bits,"M1_INTERVAL_BITS","finite lower endpoint required")
            hi <- sl_c3_represented_scalar(p$upper_bits,"M1_INTERVAL_BITS","finite upper endpoint required")
            sl_w1b_need(lo<=hi,"M1_INTERVAL_ORDER","closed endpoints out of order")
        }else if(row$role$role=="TestDecision"){
            items<-row$result$outcome$payload$items
            sl_w1b_need(length(items)==1L&&identical(items[[1L]]$kind,"boolean")&&
                is.logical(items[[1L]]$value)&&!is.na(items[[1L]]$value),
                "INFERENCE_BOOLEAN","represented Boolean decision required")
        }else sl_m1_numeric_bits_local(row$result,"M1_SCALAR_PORT")
    }
    invisible(TRUE)
}

sl_m1_admit_method_local <- function(context,task,key,outputs,observation_sha256,rounded,fits=list(),session=NULL) {
    ir <- context$verified$ir
    m <- context$verified$scenarios[[task$unit$scenario]]$methods[[sl_key_token(key)]]
    sl_w1b_need(identical(names(outputs),names(m$ports)),
        "M1_METHOD_PORTS","exact method output inventory required")
    for(n in names(outputs))sl_m1_port_check_local(context,task,key,n,outputs[[n]],observation_sha256)
    if(!is.null(m$inference))return(sl_inf_admission_local(ir$rho,m,outputs,fits))
    if(any(vapply(m$ports,function(p)!is.null(p$projection),logical(1))))
        return(sl_regression_admit_local(ir$rho,m,outputs,fits))
    if(isTRUE(context$rc1)){
        admitted<-sl_rc1_admit_estimates_local(ir$rho,outputs)
        if(!is.null(context$plan$identity$evaluation_profile))
            return(sl_sr_admit_domain_local(context,task,m,outputs,admitted,session))
        return(admitted)
    }
    if(context$m2)return(sl_m2_admit_ports_local(ir$rho,m,outputs,rounded))
    rule <- m$procedure$witness
    estimate <- outputs[[rule$estimate]]
    se <- outputs[[rule$se]]
    relation <- sl_d_relation(ir$rho,"se_association",estimate$record$role,se$record$role)
    pair <- identical(estimate$record$status,"Available") && identical(se$record$status,"Available")
    se_value <- if(pair)sl_m1_numeric_bits_local(se$record$result,"M1_SE")else NULL
    sl_w1b_need(!pair || se_value>=0,"M1_SE","represented SE must be nonnegative")
    lapply(outputs,function(receipt){
        row <- receipt$record
        role <- row$role$role
        status <- if(row$status=="Available")"Admitted"else"Withheld"
        reason <- if(status=="Withheld")row$result$outcome$reasons[[1L]]$code else NULL
        if(role=="StandardError"&&!pair){
            status <- "Withheld"
            reason <- if(is.null(reason))"ESTIMATOR_ASSOCIATION_UNAVAILABLE"else reason
        }
        if(role=="ConfidenceSet"){
            if(!pair || status!="Admitted"){
                status <- "Withheld"
                reason <- if(is.null(reason))"STUDENT_OPERAND_UNAVAILABLE"else reason
            }else{
                value <- row$result$outcome$payload
                width_ok <- sl_a4_unhex(value$lower_bits)<sl_a4_unhex(value$upper_bits)
                if(se_value==0 && !rounded && identical(rule$exact_zero_sd,"terminal_interval_failure")){
                    status <- "TerminalScientificFailure"
                    reason <- "EXACT_ZERO_SD"
                }else if(se_value<=0 || !width_ok){
                    status <- "Withheld"
                    reason <- "STUDENT_POSITIVE_WIDTH_UNRESOLVED"
                }
            }
        }
        list(role=row$role,port=row$port,unit=task$unit,status=status,reason=reason,
            represented_status=row$status,output_sha256=receipt$sha256,
            estimate_sha256=if(role!="Estimate")estimate$sha256 else NULL,
            se_sha256=if(role=="ConfidenceSet")se$sha256 else NULL,
            association=if(role=="StandardError")relation else NULL,
            scope="registered_represented_procedure",ideal_law_exactness=FALSE)
    })
}

sl_m1_unit_local <- function(context,slot) {
    task <- sl_m1_task_local(context$plan,slot)
    observation <- sl_m1_observe_local(context,slot)
    sl_m1_observation_check_local(context,slot,observation)
    methods <- setNames(vector("list",length(context$plan$identity$methods)),
        vapply(context$plan$identity$methods,sl_key_token,character(1)))
    sample <- observation$sample
    shared <- list()
    if(sample$status=="Available"){
        x <- vapply(sample$payload$items,function(i)
            sl_c3_represented_scalar(i$bits,"M1_OBSERVATION_BITS","finite represented observation required"),numeric(1))
        if(isTRUE(context$rc1))shared<-sl_rc1_shared_realize_local(context,task,x,observation$receipt_sha256)
        for(key in context$plan$identity$methods){
            result <- sl_m1_realize_method_local(context,task,key,x,observation$receipt_sha256,rounded=TRUE,shared=shared)
            result$admission <- sl_m1_admit_method_local(context,task,key,result$outputs,
                observation$receipt_sha256,rounded=TRUE)
            methods[[sl_key_token(key)]] <- result
        }
    }
    receipt <- list(schema=if(isTRUE(context$rc1))"SimLang-RC1-unit-v1"else if(context$m2)"SimLang-M2-unit-v1"else"SimLang-M1-unit-v1",plan_id=task$plan_id,slot=slot,unit=task$unit,
        observation=observation,methods=methods,status=if(sample$status=="Available")"Recorded"else"GeneratorUnavailable")
    if(isTRUE(context$rc1))receipt$shared<-shared
    list(record=receipt,sha256=sl_w1e4_hash(receipt))
}

sl_m1_unit_check_local <- function(context,slot,receipt) {
    task <- sl_m1_task_local(context$plan,slot)
    r <- receipt$record
    sl_w1b_need(identical(r$schema,if(isTRUE(context$rc1))"SimLang-RC1-unit-v1"else if(context$m2)"SimLang-M2-unit-v1"else"SimLang-M1-unit-v1") &&
        identical(receipt$sha256,sl_w1e4_hash(r)) && identical(r$plan_id,task$plan_id) &&
        identical(r$slot,slot) && identical(r$unit,task$unit) &&
        identical(names(r$methods),vapply(context$plan$identity$methods,sl_key_token,character(1))),
        "M1_UNIT_CUSTODY","exact planned unit receipt required")
    sl_m1_observation_check_local(context,slot,r$observation)
    if(r$observation$sample$status!="Available"){
        sl_w1b_need(identical(r$status,"GeneratorUnavailable")&&all(vapply(r$methods,is.null,logical(1))),
            "M1_UNIT_STATUS","generator unavailability cannot produce a method result")
        if(isTRUE(context$rc1))sl_w1b_need(identical(r$shared,list()),"RC1_SHARED_CUSTODY",
            "unavailable observation cannot produce a shared result")
        return(invisible(TRUE))
    }
    if(isTRUE(context$rc1))sl_rc1_shared_check_local(context,task,r$shared,r$observation$receipt_sha256)
    sl_w1b_need(identical(r$status,"Recorded"),"M1_UNIT_STATUS","recorded generated cohort required")
    for(key in context$plan$identity$methods){
        m <- r$methods[[sl_key_token(key)]]
        expected <- sl_reg_get(context$verified$ir$rho,key,"method")$payload
        sl_w1b_need(identical(m$executor,"m1-common-w1c-r1")&&identical(m$invocation,key)&&
            identical(sl_key_check(m$definition),sl_key_check(expected$definition))&&identical(m$unit,task$unit)&&
            identical(m$observation_sha256,r$observation$receipt_sha256),
            "M1_METHOD_CUSTODY","method did not bind the effective producer and sample")
        if(isTRUE(context$rc1)){
            shared_inputs<-Filter(function(b)identical(b$actual$source$form,"operation"),
                context$verified$scenarios[[task$unit$scenario]]$methods[[sl_key_token(key)]]$inputs)
            links<-setNames(lapply(names(shared_inputs),function(n)sl_rc1_shared_read_local(
                context,task,key,n,shared_inputs[[n]],r$shared,r$observation$receipt_sha256)$link),
                names(shared_inputs))
            if(!length(links))links<-list()
            sl_w1b_need(identical(m$shared_inputs,links),"RC1_SHARED_CUSTODY","effective producer links differ")
        }
        sl_w1b_need(identical(m$admission,sl_m1_admit_method_local(context,task,key,m$outputs,
            r$observation$receipt_sha256,rounded=TRUE)),
            "M1_PORT_ADMISSION","admission differs from exact role and procedure checks")
    }
    invisible(TRUE)
}
