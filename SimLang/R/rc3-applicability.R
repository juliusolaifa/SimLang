# Exact affine proof over a closed expression subset. Rational bounds are
# inherited from I3B; an unresolved coefficient supplies no proof.
sl_rc3_affine_expression_local <- function(x,bindings,mean_basis) {
    x<-sl_b_ungroup(x)
    constant<-function(q)if(!is.null(q))list(basis=NULL,slope=c(0,1),offset=q)
    if(x$tag=="number")return(constant(sl_c_rat(sl_b_scalar(x$value))))
    if(x$tag=="name")return(bindings[[x$name]])
    if(x$tag=="call"&&identical(x$callee$tag,"name")&&identical(x$callee$name,"mean")&&
        length(x$arguments)==1L){
        arg<-x$arguments[[1L]]
        v<-sl_b_ungroup(arg$expression)
        if(v$tag!="name"||(!is.null(arg$name)&&!identical(arg$name,"x")))return(NULL)
        basis<-mean_basis(v$name)
        if(!is.null(basis))return(list(basis=basis,slope=c(1,1),offset=c(0,1)))
        return(NULL)
    }
    if(x$tag=="unary"&&x$operator%in%c("+","-")){
        v<-sl_rc3_affine_expression_local(x$operand,bindings,mean_basis)
        if(is.null(v)||x$operator=="+")return(v)
        v$slope[[1L]]<--v$slope[[1L]]
        v$offset[[1L]]<--v$offset[[1L]]
        return(v)
    }
    if(x$tag!="binary"||!x$operator%in%c("+","-","*"))return(NULL)
    a<-sl_rc3_affine_expression_local(x$left,bindings,mean_basis)
    b<-sl_rc3_affine_expression_local(x$right,bindings,mean_basis)
    if(is.null(a)||is.null(b))return(NULL)
    both<-!is.null(a$basis)&&!is.null(b$basis)
    if(both&&(!identical(a$basis,b$basis)||x$operator=="*"))return(NULL)
    basis<-if(is.null(a$basis))b$basis else a$basis
    product<-function(p,q)sl_b_rat(p[[1L]]*q[[1L]],p[[2L]]*q[[2L]])
    if(x$operator=="*"){
        slope<-if(is.null(a$basis))product(b$slope,a$offset)else product(a$slope,b$offset)
        offset<-product(a$offset,b$offset)
    }else{
        sign<-if(x$operator=="+")1 else -1
        combine<-function(p,q)sl_b_rat(p[[1L]]*q[[2L]]+sign*q[[1L]]*p[[2L]],p[[2L]]*q[[2L]])
        slope<-combine(a$slope,b$slope)
        offset<-combine(a$offset,b$offset)
    }
    if(!is.null(slope)&&!is.null(offset))list(basis=basis,slope=slope,offset=offset)
}

sl_rc3_affine_model_local <- function(ctx,sid,port,conditional_count=FALSE) {
    h<-ctx$plan$identity
    if(!isTRUE(ctx$rc2)||is.null(h$resources)||!identical(h$replication$policy,"fixed")||
        !identical(h$replication$scope,"per_scenario"))return(NULL)
    s<-ctx$verified$scenarios[[sid]]
    b<-h$blocks[[sid]]
    m<-s$methods[[sl_key_token(port$producer)]]
    p<-m$ports[[port$output]]
    if(!identical(p$role$role,"Estimate")||!identical(p$role$qualifiers$port,port))return(NULL)
    if(conditional_count&&(!is.null(p$projection)||!is.null(m$inference)||
        any(vapply(m$locals,function(l)!is.null(l$adapter),logical(1)))))return(NULL)
    if(identical(p$projection$kind,"coefficients"))
        return(sl_regression_mcse_model_local(ctx,sid,port,m,p))
    if(identical(p$role$carrier$kind,"array"))return(sl_rc3_vector_model_local(ctx,sid,port,m,p))
    if(!sl_d_numeric_scalar(p$role$carrier))return(NULL)
    access<-function(owner,kind,name){
        a<-ctx$verified$access[[sl_i3_path(sl_key_token(owner),kind,name)]]
        identical(a$status,"authorized")&&!isTRUE(a$access$oracle)
    }
    basis_for<-function(a){
        if(!identical(a$form,"observed")||!identical(a$owner,h$generator))return(NULL)
        if(conditional_count)return(sl_sr_count_basis_local(ctx,sid,a))
        stream<-b$streams[[a$name]]
        draw<-sl_reg_get(ctx$verified$ir$rho,h$generator,"generator")$payload$draws[[a$name]]
        rule<-ctx$entries[[a$name]]$rule
        law<-sl_b_ungroup(rule$law)
        if(!identical(stream$law,"Normal")||!identical(stream$visibility,"observed")||
            length(draw$parents)||length(sl_c4_shape(stream$type))!=1L||stream$count<1L||
            !identical(law$tag,"call")||!identical(law$callee$name,"Normal")||
            length(law$arguments)!=2L||!access(h$generator,"observed",a$name))return(NULL)
        # Restrict parameters to literals and verified fixed scenario inputs.
        # The existing law evaluator supplies the qualified numerical domain.
        fixed<-vapply(law$arguments,function(arg){
            x<-sl_b_ungroup(arg$expression)
            if(x$tag=="name")return(!is.null(b$premises[[x$name]])&&access(h$generator,"input",x$name))
            !is.null(tryCatch(sl_f_literal(x),simlang_i3f_error=function(e)NULL))
        },logical(1))
        if(!all(fixed))return(NULL)
        env<-lapply(b$premises,function(x)sl_c_binding(x$type,authorized=TRUE))
        values<-lapply(b$premises,function(x)sl_e4_input(x$outcome,x$type))
        z<-sl_e4_core("registered Normal law",ctx$profile,env,values,"rc3-affine-law",law,rc2=TRUE)
        if(!identical(z$status,"Available")||!identical(z$outcome$type$law,"Normal"))return(NULL)
        list(producer=h$generator,component=a$name,scenario=sid,count=stream$count,
            sampler=stream$request_template$contract,parameters=z$outcome$payload$rc2$parameters)
    }
    bindings<-lapply(names(m$inputs),function(n){
        input<-m$inputs[[n]]
        actual<-input$actual$source
        if(!identical(input$status,"satisfied")||!access(m$owner,"input",n))return(NULL)
        if(actual$form%in%c("literal","context")){
            q<-sl_c_rat(input$actual$value)
            if(!is.null(q))return(list(basis=NULL,slope=c(0,1),offset=q))
        }
        if(identical(actual$form,"operation")){
            op<-s$operations[[sl_key_token(actual$owner)]]$ports[[actual$name]]
            if(is.null(op)||!access(actual$owner,"port",actual$name))return(NULL)
            design<-sl_reg_get(ctx$verified$ir$rho,ctx$verified$ir$B$D[[1L]],"design")$payload
            constants<-lapply(op$inputs,function(a){
                if(!identical(a$form,"context"))return(NULL)
                q<-sl_c_rat(design$assignments[[sid]][[a$name]])
                if(!is.null(q))list(basis=NULL,slope=c(0,1),offset=q)
            })
            return(sl_rc3_affine_expression_local(op$syntax$expression,constants,function(name){
                a<-op$inputs[[name]]
                if(is.null(a))return(NULL)
                a$owner<-s$observed[[a$name]]$owner
                basis_for(a)
            }))
        }
        NULL
    })
    names(bindings)<-names(m$inputs)
    mean_input<-function(n)basis_for(m$inputs[[n]]$actual$source)
    for(n in names(m$locals))bindings[n]<-list(sl_rc3_affine_expression_local(
        m$locals[[n]]$syntax$expression,bindings,mean_input))
    expression<-p$syntax$expression
    partial<-FALSE
    if(conditional_count){
        formal<-sl_sr_log_formal_local(expression,exp_required=TRUE)
        if(!is.null(formal)){
            # The identity is used only on the declared positive domain
            # to prove population moments. The evaluator still runs exp(log(x)).
            proof<-bindings[[formal]]
            if(is.null(proof)||!identical(proof$slope,c(1,1))||
                !identical(proof$offset,c(0,1)))return(NULL)
            partial<-TRUE
        }else proof<-sl_rc3_affine_expression_local(expression,bindings,mean_input)
    }else proof<-sl_rc3_affine_expression_local(expression,bindings,mean_input)
    if(is.null(proof$basis))return(NULL)
    if(conditional_count)proof$partial<-partial
    proof$port<-port
    proof$target<-p$role$identity
    proof
}

sl_rc3_affine_witness_local <- function(ctx,sid,cell,metric) {
    model<-ctx$report_models[[sl_i3_path(sl_key_token(cell$port$producer),cell$port$output)]]
    if(is.null(model)||!identical(model$target,cell$target)||!identical(model$port,cell$port))return(NULL)
    if(identical(model$profile,"affine_vector"))return(sl_rc3_vector_witness_local(ctx,sid,cell,metric,model))
    if(!metric%in%c("bias","mse","mae","rmse","staged_rmse"))return(NULL)
    if(metric%in%c("rmse","staged_rmse")&&model$slope[[1L]]==0&&
        model$offset[[1L]]/model$offset[[2L]]==sl_a4_unhex(cell$reference$bits))return(NULL)
    # Ledger and port custody were checked by the ordinary report lifecycle.
    # Bind the actual admitted units to the fixed numerical law in the proof.
    if(length(ctx$report_records)!=cell$declared||!all(vapply(ctx$report_records,function(receipt){
        r<-receipt$record
        obs<-r$observation$record
        n<-model$basis$component
        x<-obs$records[[n]]
        d<-x$law$outcome$payload$rc2
        identical(r$unit$scenario,sid)&&identical(obs$unit,r$unit)&&
            identical(obs$producer,model$basis$producer)&&!is.null(obs$observed[[n]])&&
            identical(x$law$outcome$type$law,"Normal")&&
            identical(d$parameters,model$basis$parameters)&&identical(x$sample$count,model$basis$count)&&
            identical(x$sample$start$record$request$contract,model$basis$sampler)
    },logical(1))))return(NULL)
    model
}

sl_rc3_affine_contract_local <- function(model,metric) {
    # Law parameters remain inside the verified plan and are not report inputs.
    if(identical(model$profile,"affine_vector"))return(list(
        id="fixed_iid_affine_multivariate_normal_mean_delta_v1",
        replication="fixed_iid_conditional_on_scenario_mathematical_model",reference="exact_fixed",
        basis_sha256=sl_w1e4_hash(model$basis),port=model$port,axes=model$axes,
        projection_numerator=model$slope,offset_numerator=model$offset,denominator=model$denominator,
        population_error_moment_order=if(metric=="vector_bias")2L else 4L,
        procedure="first_order_delta",covariance_denominator="R-1",mc_denominator="R",
        guarantee="model_based_plugin_not_certified_exact_or_finite_sample"))
    list(id="fixed_iid_affine_normal_mean_delta_v1",replication="fixed_iid_conditional_on_scenario_mathematical_model",
        reference="exact_fixed",basis_sha256=sl_w1e4_hash(model$basis),port=model$port,
        population_error_moment_order=if(metric%in%c("bias","mae"))2L else 4L,
        slope=model$slope,offset=model$offset,procedure="first_order_delta",covariance_denominator="R-1",
        mc_denominator="R",fallback=FALSE,guarantee="model_based_plugin_not_certified_exact_or_finite_sample")
}

sl_rc3_affine_pair_preview_local <- function(left,right) {
    d<-left$errors-right$errors
    if(any(!is.finite(d)))return(list(status="NumericalUnavailable",reason="unrepresentable_paired_error"))
    premises<-setNames(rep(TRUE,4L),c("fixed_iid_outer","finite_second_moment",
        "population_regular","reference_compatible"))
    sl_c4_regular_delta(list(d),left$units,left$roster,"paired_bias","paired_bias",left$recorded,
        "identity",premises)
}

# Certify a row mean by its contraction, exact uniform weights and divisor.
# The expressions and source links come exclusively from the verified IR.
sl_rc3_vector_mean_basis_local <- function(ctx,sid,actual,access) {
    h <- ctx$plan$identity
    s <- ctx$verified$scenarios[[sid]]
    b <- h$blocks[[sid]]
    op <- s$operations[[sl_key_token(actual$owner)]]$ports[[actual$name]]
    if(is.null(op)||!access(actual$owner,"port",actual$name))return(NULL)
    x <- sl_b_ungroup(op$syntax$expression)
    if(!identical(x$tag,"binary")||!identical(x$operator,"/"))return(NULL)
    product <- sl_b_ungroup(x$left)
    if(!identical(product$tag,"binary")||!identical(product$operator,"@"))return(NULL)
    transposed <- sl_b_ungroup(product$left)
    if(!sl_f_call(transposed,"transpose",1L))return(NULL)
    name <- sl_b_ungroup(transposed$arguments[[1L]]$expression)
    if(!identical(name$tag,"name"))return(NULL)
    input <- op$inputs[[name$name]]
    stream <- b$streams[[name$name]]
    draw <- ctx$entries[[name$name]]
    if(!identical(input$form,"observed")||!identical(s$observed[[name$name]]$owner,h$generator)||
        !identical(stream$law,"MVNormal")||!identical(stream$visibility,"observed")||
        !access(h$generator,"observed",name$name)||length(draw$parents)||stream$count<1L)return(NULL)
    shape <- sl_c4_shape(stream$type)
    if(length(shape)!=2L||shape[[1L]]!=stream$count||!shape[[2L]]%in%1:4)return(NULL)
    design <- sl_reg_get(ctx$verified$ir$rho,ctx$verified$ir$B$D[[1L]],"design")$payload
    public <- Filter(function(a)identical(a$form,"context"),op$inputs)
    fixed <- lapply(public,function(a)design$assignments[[sid]][[a$name]])
    divisor <- sl_structured_decimal_local(x$right,fixed)
    weights <- sl_structured_decimal_local(product$right,fixed)
    if(!identical(divisor,1e6*stream$count)||!identical(weights,rep(1e6,stream$count)))return(NULL)

    definition <- draw$rule$law
    if(!sl_f_call(definition,"MVNormal",2L))return(NULL)
    premises <- b$premises
    if(!all(vapply(names(premises),function(n)access(h$generator,"input",n),logical(1))))
        return(NULL)
    dims <- lapply(premises,function(a)sl_b_dim_binding(a$type$domain,a$premise,TRUE))
    env <- lapply(premises,function(a)sl_c_binding(a$type,authorized=TRUE))
    values <- lapply(premises,function(a)sl_e4_input(a$outcome,a$type))
    # Only the transitive deterministic aliases of the distribution may enter.
    aliases <- Filter(function(a)identical(a$form,"alias")&&!length(a$parents),ctx$entries)
    required <- sl_b_dim_names(definition)
    for(n in rev(names(aliases)))if(n %in% required)
        required <- union(required,sl_b_dim_names(aliases[[n]]$rule$expression))
    if(!all(required %in% c(names(premises),names(aliases))))return(NULL)
    for(n in intersect(names(aliases),required)){
        if(!access(h$generator,"local",n))return(NULL)
        r <- sl_e4_core("fixed model parameter",ctx$profile,env,values,"rc3-vector-parameter",
            ast=aliases[[n]]$rule$expression,rc2=TRUE,dimensions=dims)
        if(!identical(r$status,"Available"))return(NULL)
        values[[n]] <- r
        env[[n]] <- sl_c_binding(r$outcome$type,authorized=TRUE)
    }
    source <- sl_rc2_covariance_source_local(definition,aliases,premises)
    r <- sl_e4_core("fixed multivariate law",ctx$profile,env,values,"rc3-vector-law",
        ast=definition,rc2=TRUE,dimensions=dims,covariance_source=source)
    if(!identical(r$status,"Available"))return(NULL)
    law <- r$outcome$payload$rc2
    if(!identical(law$factor$rank,shape[[2L]]))return(NULL)
    list(producer=h$generator,component=name$name,scenario=sid,count=stream$count,
        width=shape[[2L]],sampler=stream$request_template$contract,
        parameters=law$parameters,factor=law$factor)
}

# Closed degree check prevents accepting an expression merely because it
# happens to agree at the origin and unit vectors. Those evaluations
# recover exact coefficients only after this check.
sl_rc3_vector_affine_degree_local <- function(x,degree) {
    x <- sl_b_ungroup(x)
    visit <- function(a)sl_rc3_vector_affine_degree_local(a,degree)
    if(x$tag=="name"){
        z <- degree[[x$name]]
        return(if(is.null(z))Inf else z)
    }
    if(x$tag=="number")return(0)
    if(x$tag=="index"){
        selectors <- Filter(function(a)a$tag!="all",x$selectors)
        if(all(vapply(selectors,visit,numeric(1))==0))return(visit(x$object))
    }
    if(x$tag=="unary"&&x$operator%in%c("+","-"))return(visit(x$operand))
    if(x$tag=="binary"&&x$operator%in%c("+","-","*","/","@")){
        a <- visit(x$left)
        b <- visit(x$right)
        if(x$operator=="/")return(if(b==0)a else Inf)
        return(if(x$operator%in%c("*","@"))a+b else max(a,b))
    }
    if(x$tag=="call"&&x$callee$tag=="name"&&x$callee$name%in%c("identity","zero")&&
        length(x$arguments)==1L&&visit(x$arguments[[1L]]$expression)==0)return(0)
    Inf
}

sl_rc3_vector_model_local <- function(ctx,sid,port,m,p) {
    if(!identical(p$role$carrier$domain,"Real")||length(p$role$carrier$dimensions)!=1L)return(NULL)
    access <- function(owner,kind,name){
        a <- ctx$verified$access[[sl_i3_path(sl_key_token(owner),kind,name)]]
        identical(a$status,"authorized")&&!isTRUE(a$access$oracle)
    }
    fixed <- list()
    producers <- list()
    bases <- list()
    for(n in names(m$inputs)){
        entry <- m$inputs[[n]]
        actual <- entry$actual$source
        if(!identical(entry$status,"satisfied")||!access(m$owner,"input",n))return(NULL)
        if(actual$form%in%c("literal","context")&&!is.null(entry$actual$value)){
            fixed[n] <- list(entry$actual$value)
        }else if(identical(actual$form,"operation")){
            basis <- sl_rc3_vector_mean_basis_local(ctx,sid,actual,access)
            if(is.null(basis))return(NULL)
            bases[n] <- list(basis)
            producers[n] <- list(actual)
        }else return(NULL)
    }
    if(!length(bases)||!all(vapply(bases,identical,logical(1),bases[[1L]])))return(NULL)
    basis <- bases[[1L]]
    degree <- c(setNames(rep(0,length(fixed)),names(fixed)),
        setNames(rep(1,length(bases)),names(bases)))
    expressions <- lapply(m$locals,function(a)a$syntax$expression)
    for(n in names(expressions)){
        z <- sl_rc3_vector_affine_degree_local(expressions[[n]],degree)
        if(z>1)return(NULL)
        degree[[n]] <- z
    }
    result <- p$syntax$expression
    if(sl_rc3_vector_affine_degree_local(result,degree)>1)return(NULL)
    at <- function(value){
        grids <- setNames(rep(list(value),length(bases)),names(bases))
        for(n in names(expressions)){
            z <- sl_structured_decimal_local(expressions[[n]],fixed,grids=grids)
            if(is.null(z))return(NULL)
            grids[n] <- list(z)
        }
        sl_structured_decimal_local(result,fixed,grids=grids)
    }
    q <- basis$width
    offset <- at(numeric(q))
    if(is.null(offset)||!is.null(dim(offset))||length(offset)!=sl_c4_shape(p$role$carrier)[[1L]])
        return(NULL)
    columns <- lapply(seq_len(q),function(j)at(1e6*diag(q)[,j]))
    if(any(lengths(columns)!=length(offset)))return(NULL)
    slope <- sweep(do.call(cbind,columns),1L,offset,"-")
    list(profile="affine_vector",basis=basis,shared=producers,slope=slope,
        offset=offset,denominator=1000000L,port=port,target=p$role$identity,
        axes=as.character(seq_along(offset)))
}

sl_rc3_vector_witness_local <- function(ctx,sid,cell,metric,model) {
    if(!metric%in%c("vector_bias","vector_mse","vector_rmse")||
        !identical(model$axes,cell$metric_layout$axes)||
        !identical(ctx$report_roster,lapply(cell$contributions,function(u)u$unit))||
        !identical(cell$status,"Available"))return(NULL)
    reference <- cell$reference$record
    if(!identical(reference$target,model$target)||!identical(reference$form,"Exact")||
        !identical(reference$admission,"Admitted")||!identical(reference$use,cell$evaluation)||
        !identical(cell$reference$sha256,sl_w1e4_hash(reference)))return(NULL)
    # Require a nonzero slope for root-risk. With full-rank covariance that
    # proves strictly positive population risk independently of sample risk.
    if(metric=="vector_rmse"&&!any(model$slope!=0))return(NULL)
    basis <- model$basis
    component <- basis$component
    if(length(ctx$report_records)!=cell$declared||!all(vapply(seq_along(ctx$report_records),function(i){
        r <- ctx$report_records[[i]]$record
        obs <- r$observation$record
        m <- r$methods[[sl_key_token(model$port$producer)]]
        sample <- obs$records[[component]]
        law <- sample$law$outcome$payload$rc2
        identical(r$unit,ctx$report_roster[[i]])&&identical(r$unit$scenario,sid)&&
            identical(obs$unit,r$unit)&&identical(obs$producer,basis$producer)&&
            identical(obs$observed[[component]],sample$result)&&!is.null(sample$result)&&
            (if(identical(basis$kind,"independent_fixed_design_gaussian"))
                 sl_regression_mcse_record_local(ctx,r,m,sample,model)
             else identical(sample$law$outcome$type$law,"MVNormal")&&
                 identical(law$parameters,basis$parameters)&&identical(law$factor,basis$factor))&&
            identical(sample$sample$count,basis$count)&&
            identical(sample$sample$start$record$request$contract,basis$sampler)&&
            identical(m$outputs[[model$port$output]]$sha256,cell$contributions[[i]]$output_sha256)&&
            all(vapply(names(model$shared),function(n){
                a <- model$shared[[n]]
                receipt <- r$shared[[sl_key_token(a$owner)]]
                link <- m$shared_inputs[[n]]
                identical(link$port,list(producer=a$owner,output=a$name))&&
                    identical(link$producer_sha256,receipt$sha256)&&
                    identical(link$result_sha256,receipt$record$ports[[a$name]]$result_sha256)
            },logical(1)))
    },logical(1))))return(NULL)
    model
}
