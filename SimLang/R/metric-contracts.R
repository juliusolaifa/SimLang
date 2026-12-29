# Shared scoped scientific metric definition validation. No realization.
sl_metric_rmse_template <- function(mt,need) {
    b <- mt$body
    need(length(b)==5L&&identical(vapply(b,function(a)a$tag,character(1)),c('target_slot','input_slot','input_slot','binding','binding')),'METRIC_TEMPLATE','target, two inputs and two staged bindings required')
    tn <- b[[1L]]$name;en <- b[[2L]]$name;tr <- b[[3L]]$name;cn <- b[[4L]]$name;vn <- b[[5L]]$name
    need(!anyDuplicated(c(tn,en,tr,cn,vn))&&identical(sl_b_type(b[[1L]]$type),sl_c_type('Real'))&&is.null(b[[4L]]$type)&&is.null(b[[5L]]$type),'METRIC_TYPES','distinct slots and scalar Real target required')
    name_is <- function(a,n){a<-sl_b_ungroup(a);identical(a$tag,'name')&&identical(a$name,n)}
    for(i in 2:3)need(sl_f_call(b[[i]]$type,c('Estimate','Truth')[[i-1L]],1L)&&name_is(sl_b_ungroup(b[[i]]$type)$arguments[[1L]]$expression,tn),'METRIC_ROLE','inputs must share template target')
    co <- sl_b_ungroup(b[[4L]]$expression)
    need(identical(co$tag,'superscript_power')&&identical(co$exponent,'2')&&sl_f_call(co$base,'error',2L),'METRIC_CONTRIBUTION','squared scientific error required')
    ea <- sl_b_ungroup(co$base)$arguments
    need(name_is(ea[[1L]]$expression,en)&&name_is(ea[[2L]]$expression,tr),'METRIC_ERROR','ordered aligned estimate and truth required')
    va <- sl_b_ungroup(b[[5L]]$expression)
    need(sl_f_call(va,'sqrt',1L),'METRIC_FUNCTIONAL','root expectation required')
    ex <- sl_b_ungroup(va$arguments[[1L]]$expression)
    need(identical(ex$tag,'call')&&identical(ex$callee$tag,'math_callable')&&identical(ex$callee$name,'expectation')&&length(ex$arguments)==1L&&is.null(ex$arguments[[1L]]$name)&&name_is(ex$arguments[[1L]]$expression,cn),'METRIC_STAGE','expectation must bind declared contribution')
    template<-list(target_slot=tn,estimate_slot=en,truth_slot=tr,contribution_slot=cn,value_slot=vn,syntax=sl_ast_payload(mt),contribution_type=sl_c_type('NonnegativeReal'),value_type=sl_c_type('NonnegativeReal'),contribution_stage='replicate',functional_stage='population',contribution='squared_error',functional='sqrt_expectation')
    template
}
