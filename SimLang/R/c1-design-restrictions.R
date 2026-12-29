# C1.3C: pure, exact Boolean restrictions on complete candidate assignments.
# No approximate comparisons, scientific eligibility inference, or implicit filtering.
sl_c13c_shape <- function(a) {
    a<-sl_b_ungroup(a)
    if(a$tag %in% c("number","boolean","name"))return(invisible(TRUE))
    if(a$tag=="unary"&&a$operator %in% c("+","-","not"))return(sl_c13c_shape(a$operand))
    if(a$tag=="binary"&&a$operator %in% c("+","-","*","/","<","<=",">",">=","==","!=","and","or")){
        sl_c13c_shape(a$left);return(sl_c13c_shape(a$right))
    }
    sl_c12a_fail("DESIGN_PREDICATE_PROFILE","pure registered scalar restriction fragment required")
}
sl_c13c_contracts <- function(predicates,types,bindings) {
    env<-lapply(types,function(t)sl_c_binding(t,authorized=TRUE))
    lapply(predicates,function(a){
        sl_c13c_shape(a)
        refs<-sl_e_refs(a,bindings)
        sl_c12a_need(!length(refs$issues),"DESIGN_REFERENCE","unresolved restriction reference")
        st<-sl_c_infer(a,env)
        sl_c12a_need(sl_c_bool(st$type),"DESIGN_PREDICATE_TYPE","restriction must be scalar Boolean")
        # Domain evidence is conditional on each assignment and guards; do
        # not evaluate a guarded branch at static preflight.
        list(syntax=sl_ast_payload(a),references=refs,contract=st)
    })
}
sl_c13c_bool <- function(x) {
    sl_c12a_need(is.list(x)&&identical(x$kind,"boolean")&&is.logical(x$value)&&
        length(x$value)==1L&&!is.na(x$value),"DESIGN_PREDICATE_TYPE","exact Boolean required")
    x$value
}
sl_c13c_compare <- function(x,y,op) {
    xb<-is.list(x)&&identical(x$kind,"boolean")
    yb<-is.list(y)&&identical(y$kind,"boolean")
    if(xb||yb){
        sl_c12a_need(xb&&yb&&op %in% c("==","!="),"DESIGN_PREDICATE_TYPE","incompatible comparison")
        z<-identical(sl_c13c_bool(x),sl_c13c_bool(y))
        return(if(op=="==")z else !z)
    }
    # Use exact canonical decimal equality for literal/alias operands even
    # outside the bounded arithmetic profile. Ordering uses exact rational
    # cross-products in the inherited budget, never binary64 approximations.
    if(op %in% c("==","!=")&&is.list(x)&&is.list(y)){
        sl_c12a_need(identical(x$kind,"decimal")&&identical(y$kind,"decimal")&&
            !is.null(x$exact)&&!is.null(y$exact),"DESIGN_EXACT_UNRESOLVED","exact decimal comparison unavailable")
        z<-identical(x$exact,y$exact)
        return(if(op=="==")z else !z)
    }
    a<-sl_c13b_rat(x);b<-sl_c13b_rat(y)
    l<-a[1L]*b[2L];r<-b[1L]*a[2L]
    switch(op,"<"=l<r,"<="=l<=r,">"=l>r,">="=l>=r,"=="=l==r,"!="=l!=r)
}
sl_c13c_eval <- function(a,row) {
    a<-sl_b_ungroup(a)
    if(a$tag=="unary"&&a$operator=="not")return(sl_b_scalar(!sl_c13c_bool(sl_c13c_eval(a$operand,row))))
    if(a$tag=="binary"){
        op<-a$operator
        if(op %in% c("and","or")){
            x<-sl_c13c_bool(sl_c13c_eval(a$left,row))
            if(op=="and"&&!x)return(sl_b_scalar(FALSE))
            if(op=="or"&&x)return(sl_b_scalar(TRUE))
            return(sl_b_scalar(sl_c13c_bool(sl_c13c_eval(a$right,row))))
        }
        if(op %in% c("<","<=",">",">=","==","!="))
            return(sl_b_scalar(sl_c13c_compare(sl_c13c_eval(a$left,row),sl_c13c_eval(a$right,row),op)))
    }
    # The arithmetic fragment has no Boolean-valued subexpressions in
    # well-typed arithmetic operand positions.
    sl_c13b_eval(a,row)
}
sl_c13c_select <- function(candidate,predicates,contracts) {
    # Evaluate every declared restriction for every complete assignment.
    # Multiple restrictions are conjunction, but no cross-statement shortcut
    # may conceal an unresolved predicate. Within expressions, normal
    # guarded short-circuit semantics apply after static validation.
    rows<-candidate$assignments;ledger<-list()
    for(id in names(rows)){
        decisions<-vapply(predicates,function(a)sl_c13c_bool(sl_c13c_eval(a,rows[[id]])),logical(1))
        ledger[[id]]<-list(decisions=as.list(decisions),selected=all(decisions))
    }
    keep<-vapply(ledger,function(x)x$selected,logical(1))
    candidate$schema<-"SimLang-C1.3C-restricted-design-candidate-v0.1"
    candidate$restriction_contracts<-contracts
    candidate$unrestricted_assignments<-rows
    candidate$selection_ledger<-ledger
    candidate$assignments<-rows[keep]
    candidate$status<-if(length(candidate$assignments))"finite_assignment_set_candidate"else"empty_assignment_set"
    candidate
}
sl_c13c_resolve <- function(source,profile,namespace,revision,name,kind="template",max_rows=256L) {
    sl_c13b_core(source,profile,namespace,revision,name,kind,max_rows,TRUE)
}
sl_c13c_check <- function(candidate,source,profile,namespace,revision,name,kind="template",max_rows=256L) {
    sl_c12a_need(identical(candidate,sl_c13c_resolve(source,profile,namespace,revision,name,kind,max_rows)),
        "DESIGN_REPLAY","restricted assignment candidate differs from source reconstruction")
    invisible(TRUE)
}
