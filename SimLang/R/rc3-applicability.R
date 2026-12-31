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

sl_rc3_affine_model_local <- function(ctx,sid,port) {
    h<-ctx$plan$identity
    if(!isTRUE(ctx$rc2)||is.null(h$resources)||!identical(h$replication$policy,"fixed")||
        !identical(h$replication$scope,"per_scenario"))return(NULL)
    s<-ctx$verified$scenarios[[sid]]
    b<-h$blocks[[sid]]
    m<-s$methods[[sl_key_token(port$producer)]]
    p<-m$ports[[port$output]]
    if(!identical(p$role$role,"Estimate")||!identical(p$role$qualifiers$port,port)||
        !sl_d_numeric_scalar(p$role$carrier))return(NULL)
    access<-function(owner,kind,name){
        a<-ctx$verified$access[[sl_i3_path(sl_key_token(owner),kind,name)]]
        identical(a$status,"authorized")&&!isTRUE(a$access$oracle)
    }
    basis_for<-function(a){
        if(!identical(a$form,"observed")||!identical(a$owner,h$generator))return(NULL)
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
    proof<-sl_rc3_affine_expression_local(p$syntax$expression,bindings,mean_input)
    if(is.null(proof$basis))return(NULL)
    proof$port<-port
    proof$target<-p$role$identity
    proof
}

sl_rc3_affine_witness_local <- function(ctx,sid,cell,metric) {
    model<-ctx$report_models[[sl_i3_path(sl_key_token(cell$port$producer),cell$port$output)]]
    if(is.null(model)||!identical(model$target,cell$target)||!identical(model$port,cell$port))return(NULL)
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
