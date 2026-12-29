# C1.3B exact finite dependent scalar factors. No host evaluation or
# approximate scenario equality. Arithmetic uses I3B bounded rational kernel.
sl_c13b_shape <- function(a) {
    a<-sl_b_ungroup(a);tag<-a$tag
    if(tag %in% c("number","boolean","name"))return(invisible(TRUE))
    if(tag=="unary"&&a$operator %in% c("+","-"))return(sl_c13b_shape(a$operand))
    if(tag=="binary"&&a$operator %in% c("+","-","*","/")){
        sl_c13b_shape(a$left);return(sl_c13b_shape(a$right))
    }
    sl_c12a_fail("DESIGN_EXPRESSION","unsupported exact scalar selection expression")
}
sl_c13b_rat <- function(v) {
    if(is.numeric(v)&&length(v)==2L)return(v)
    sl_c12a_need(identical(v$kind,"decimal"),"DESIGN_EXPRESSION","numeric operand required")
    r<-sl_c_rat(v)
    sl_c12a_need(!is.null(r),"DESIGN_EXACT_UNRESOLVED","operand outside inherited exact rational budget")
    r
}
sl_c13b_eval <- function(a,row) {
    a<-sl_b_ungroup(a);tag<-a$tag
    if(tag=="number")return(sl_b_scalar(a$value))
    if(tag=="boolean")return(sl_b_scalar(a$value))
    if(tag=="name"){
        sl_c12a_need(a$name %in% names(row),"DESIGN_REFERENCE","unbound factor")
        return(row[[a$name]])
    }
    # Retain rational intermediate values even when not finite decimals.
    if(tag=="unary"){
        v<-sl_c13b_eval(a$operand,row)
        # Exact signed literals need not enter the small arithmetic profile.
        if(a$operand$tag=="number")return(sl_f_literal(a))
        r<-sl_c13b_rat(v)
        if(a$operator=="-")r[1L]<- -r[1L]
        return(r)
    }
    if(tag=="binary"){
        x<-sl_c13b_rat(sl_c13b_eval(a$left,row));y<-sl_c13b_rat(sl_c13b_eval(a$right,row))
        sl_c12a_need(a$operator!="/"||y[1L]!=0,"DESIGN_DOMAIN","division by zero")
        z<-switch(a$operator,
            "+"=sl_b_rat(x[1L]*y[2L]+y[1L]*x[2L],x[2L]*y[2L]),
            "-"=sl_b_rat(x[1L]*y[2L]-y[1L]*x[2L],x[2L]*y[2L]),
            "*"=sl_b_rat(x[1L]*y[1L],x[2L]*y[2L]),
            "/"=sl_b_rat(x[1L]*y[2L],x[2L]*y[1L]))
        sl_c12a_need(!is.null(z),"DESIGN_EXACT_UNRESOLVED","result outside inherited exact rational budget")
        return(z)
    }
    sl_c12a_fail("DESIGN_EXPRESSION","unsupported exact selection expression")
}
sl_c13b_decimal <- function(r) {
    if(is.list(r))return(r)
    # Reduced denominator must divide a power of ten. Long division uses
    # bounded integers: 10 * remainder <= 10 * 2^25 < 2^53.
    d<-r[2L];k<-d
    while(k%%2==0)k<-k/2
    while(k%%5==0)k<-k/5
    sl_c12a_need(k==1,"DESIGN_EXACT_UNRESOLVED","nonterminating rational has no admitted exact decimal carrier")
    n<-abs(r[1L]);whole<-floor(n/d);rem<-n-whole*d
    digits<-character()
    while(rem!=0){
        m<-10*rem;v<-floor(m/d);digits<-c(digits,as.character(v));rem<-m-v*d
    }
    sl_b_scalar(paste0(if(r[1L]<0)"-"else"",sprintf("%.0f",whole),
        if(length(digits))paste0(".",paste(digits,collapse=""))else""))
}
sl_c13b_value <- function(a,row,t) {
    v<-sl_c13b_decimal(sl_c13b_eval(a,row))
    # Reuse C1.3A exact membership and canonicalization, not a new equality rule.
    sl_c13a_value(if(v$kind=="boolean")list(tag="boolean",value=v$value)
                  else list(tag="number",value=v$literal),t)
}
sl_c13b_core <- function(source,profile,namespace,revision,name,kind="template",max_rows=256L,restrictions=FALSE,descriptors=FALSE) {
    need<-sl_c12a_need
    need(is.integer(max_rows)&&length(max_rows)==1L&&!is.na(max_rows)&&max_rows>0L,
         "DESIGN_RESOURCE","positive integer materialization budget required")
    q<-sl_c12a_collect(source,profile,namespace,revision);name<-sl_i3_id(name)
    need(kind %in% c("template","inline"),"DESIGN_PROFILE","explicit design scope required")
    ds<-sl_parse(source,profile,"module")$tree$declarations
    hits<-Filter(function(d)identical(d$name,name)&&identical(d$tag,
        if(kind=="template")"design_declaration"else"study_declaration"),ds)
    need(length(hits)==1L,"DESIGN_PROFILE","one selected design required")
    d<-hits[[1L]]
    if(kind=="template")key<-sl_key("design",sl_i3_path(namespace,"module",name),revision)
    else {
        sk<-sl_key("study",sl_i3_path(namespace,"module",name),revision)
        rt<-Filter(function(r)identical(r$study,sk),q$roots)
        need(length(rt)==1L,"DESIGN_PROFILE","selected root required")
        key<-rt[[1L]]$B$D[[1L]]
        dd<-Filter(function(x)x$tag=="design",d$body)
        need(length(dd)==1L,"DESIGN_PROFILE","inline design required")
        d<-dd[[1L]]
    }
    rec<-sl_reg_get(q$index$registry,key,"design")
    need(identical(rec$payload,sl_i3_canonical(sl_ast_payload(d))),"DESIGN_SOURCE","source and registry mismatch")
    types<-list();items<-list();syntax<-list();public<-character();predicates<-list();law_values<-list()
    for(x in d$body){
        if(x$tag=="public"){public<-c(public,unlist(x$names,use.names=FALSE));next}
        if(isTRUE(restrictions)&&x$tag=="where"){predicates[[length(predicates)+1L]]<-x$expression;next}
        need(x$tag=="binding"&&!is.null(x$type),"DESIGN_PROFILE","typed scalar factors required; restrictions separate")
        n<-x$name;need(!n %in% names(types),"DUPLICATE_FACTOR","duplicate factor")
        t<-sl_b_type(x$type)
        law<-isTRUE(descriptors)&&identical(t$domain,"Distribution")&&identical(t$kind,"deferred")
        need(sl_c12b_scalar(t)||law,"DESIGN_PROFILE","registered scalar or descriptor factor carrier required")
        a<-sl_b_ungroup(x$expression)
        # Preflight every expression even if another factor has no alternatives.
        aa<-if(a$tag=="sequence")a$items else list(a)
        if(law)law_values[n]<-list(lapply(aa,sl_c13f_descriptor))else for(v in aa)sl_c13b_shape(v)
        types[[n]]<-t;items[[n]]<-aa;syntax[[n]]<-sl_ast_payload(x)
    }
    nn<-names(types)
    need(length(nn)>0L,"DESIGN_PROFILE","at least one factor required")
    need(!anyDuplicated(public)&&all(public %in% nn),"DESIGN_PUBLIC","distinct declared public factors required")
    # Use I3E reference extraction against all exact factor identities.
    bindings<-lapply(nn,function(n)sl_e_binding(list(n),sl_i3_path(sl_key_token(key),"factor",n)))
    deps<-setNames(lapply(nn,function(n){
        rr<-lapply(items[[n]],sl_e_refs,bindings=bindings)
        need(all(vapply(rr,function(r)!length(r$issues),logical(1))),"DESIGN_REFERENCE","unresolved factor reference")
        sort(unique(as.character(unlist(lapply(rr,function(r)vapply(r$references,function(z)z$path[[1L]],character(1))),use.names=FALSE))),method="radix")
    }),nn)
    if(length(law_values)){
        # The two qualified descriptor choices are closed literals, not numeric values.
        for(n in setdiff(nn,names(law_values)))need(!any(deps[[n]] %in% names(law_values)),
            "DESIGN_DESCRIPTOR_REFERENCE","descriptor factors cannot be scalar operands")
        for(p in predicates){
            rr<-sl_e_refs(p,bindings)
            reads<-vapply(rr$references,function(r)r$path[[1L]],character(1))
            need(!any(reads %in% names(law_values)),"DESIGN_DESCRIPTOR_REFERENCE","descriptor predicates outside this profile")
        }
        declared<-vapply(Filter(function(x)!x$tag %in% c("execute_declaration","report_declaration"),ds),function(x)x$name,character(1))
        need(!any(c("Normal","StudentT") %in% c(nn,declared)),"DESIGN_DESCRIPTOR_CALL","shadowed law constructor")
    }
    # C1.3C preflight checks all predicates before any materialization.
    restriction_contracts<-if(isTRUE(restrictions))sl_c13c_contracts(predicates,types,bindings)else NULL
    # Canonical tie-breaking, with no dependence on source order.
    schedule<-character();remaining<-sort(nn,method="radix")
    while(length(remaining)){
        ready<-remaining[vapply(remaining,function(n)all(deps[[n]] %in% schedule),logical(1))]
        need(length(ready)>0L,"DESIGN_CYCLE","cyclic factor dependency")
        n<-ready[1L];schedule<-c(schedule,n);remaining<-setdiff(remaining,n)
    }
    rows<-list(list());custody<-list()
    for(n in schedule){
        nexts<-list();ledger<-list()
        for(r in rows){
            v<-if(n %in% names(law_values))law_values[[n]]else lapply(items[[n]],sl_c13b_value,row=r,t=types[[n]])
            tok<-vapply(v,sl_c13a_value_token,character(1),t=types[[n]])
            keep<-!duplicated(tok)
            ledger[[length(ledger)+1L]]<-list(prefix=r,source_count=length(v),unique_count=sum(keep),duplicate_count=sum(!keep))
            need(length(nexts)+sum(keep)<=max_rows,"DESIGN_RESOURCE","intermediate materialization budget exceeded")
            for(z in v[keep]){a<-r;a[[n]]<-z;nexts[[length(nexts)+1L]]<-a}
        }
        custody[[n]]<-ledger;rows<-nexts
    }
    rows<-lapply(rows,function(r)r[sort(names(r),method="radix")])
    ids<-vapply(rows,sl_c13a_row_token,character(1),types=types)
    need(!anyDuplicated(ids),"DESIGN_IDENTITY","duplicate assignment after exact collapse")
    names(rows)<-ids
    out<-list(schema="SimLang-C1.3B-dependent-design-candidate-v0.1",declaration=q,owner=key,
         types=types[sort(nn,method="radix")],syntax=syntax,dependencies=deps[sort(nn,method="radix")],
         schedule=as.list(schedule),custody=custody,assignments=rows[order(ids,method="radix")],
         public_requested=as.list(sort(public,method="radix")),
         materialization_budget=max_rows,status=if(length(rows))"finite_assignment_set_candidate"else"empty_assignment_set",
         scientific_ir=FALSE,scientific_admission=FALSE,authorization_granted=FALSE,runnable=FALSE,dispatch_authorized=FALSE)
    if(isTRUE(restrictions))sl_c13c_select(out,predicates,restriction_contracts)else out
}
sl_c13b_resolve <- function(source,profile,namespace,revision,name,kind="template",max_rows=256L) {
    sl_c13b_core(source,profile,namespace,revision,name,kind,max_rows,FALSE)
}
sl_c13b_check <- function(candidate,source,profile,namespace,revision,name,kind="template",max_rows=256L) {
    sl_c12a_need(identical(candidate,sl_c13b_resolve(source,profile,namespace,revision,name,kind,max_rows)),
        "DESIGN_REPLAY","dependent assignment candidate differs from source reconstruction")
    invisible(TRUE)
}
