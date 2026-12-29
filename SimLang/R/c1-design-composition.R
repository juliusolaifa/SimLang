# C1.3D: source-bound finite assignment composition. Typed equality uses
# C1.3A canonical keys. Public requests are not scientific authorization.
sl_c13d_combine <- function(op,left,right,max_rows) {
    need<-sl_c12a_need
    ln<-as.character(names(left$types));rn<-as.character(names(right$types))
    shared<-sort(intersect(ln,rn),method="radix")
    need(op %in% c("cross","join"),"DESIGN_OPERATOR","unsupported design operator")
    if(op=="cross")need(!length(shared),"DESIGN_SCHEMA","cross requires disjoint factor schemas")
    for(n in shared)need(identical(left$types[[n]],right$types[[n]]),
        "DESIGN_SCHEMA",paste("incompatible shared factor type:",n))
    types<-c(left$types,right$types[setdiff(rn,ln)])
    # Two zero-coordinate schemas compose to the canonical empty list.
    types<-if(length(types))types[sort(names(types),method="radix")]else list()
    lp<-as.character(unlist(left$public_requested,use.names=FALSE))
    rp<-as.character(unlist(right$public_requested,use.names=FALSE))
    public<-sort(unique(c(setdiff(lp,shared),setdiff(rp,shared),intersect(lp,rp))),method="radix")
    # Exact equijoin via shared-key index. With no shared keys, join equals
    # cross; empty operands still retain schema and requests.
    key<-function(r)sl_c13a_row_token(r,left$types[shared])
    la<-left$assignments;ra<-right$assignments
    lk<-vapply(la,key,character(1));rk<-vapply(ra,key,character(1))
    groups<-split(seq_along(ra),rk)
    rows<-list();ledger<-list()
    for(i in seq_along(la)){
        js<-groups[[lk[[i]]]]
        need(length(rows)+length(js)<=max_rows,"DESIGN_RESOURCE",
             "composition materialization budget exceeded")
        for(j in js){
            r<-c(la[[i]],ra[[j]][setdiff(rn,ln)])
            r<-if(length(types))r[names(types)]else list()
            id<-sl_c13a_row_token(r,types)
            need(!id %in% names(rows),"DESIGN_IDENTITY","unexpected duplicate composition assignment")
            rows[[id]]<-r
            ledger[[id]]<-list(left=names(la)[i],right=names(ra)[j])
        }
    }
    # Empty assignment sets have NULL names; preserve their schema and ledger.
    ix<-if(length(rows))order(names(rows),method="radix")else integer(0)
    list(form=op,types=types,assignments=rows[ix],public_requested=as.list(public),
         shared=as.list(shared),operands=list(left,right),lineage=ledger[ix])
}
sl_c13d_core <- function(source,profile,namespace,revision,name,kind="template",max_rows=256L,set_ops=FALSE,descriptors=FALSE) {
    need<-sl_c12a_need
    need(is.integer(max_rows)&&length(max_rows)==1L&&!is.na(max_rows)&&max_rows>0L,
         "DESIGN_RESOURCE","positive integer materialization budget required")
    q<-sl_c12a_collect(source,profile,namespace,revision);name<-sl_i3_id(name)
    need(kind %in% c("template","inline"),"DESIGN_PROFILE","explicit design scope required")
    ds<-sl_parse(source,profile,"module")$tree$declarations
    # Resolve exact module design names before any composition, with memoized
    # source replay. Never accept a caller-supplied assignment set as evidence.
    module<-Filter(function(x)x$tag %in% c("design_declaration","design_declaration_reference"),ds)
    names(module)<-vapply(module,function(x)x$name,character(1))
    declarations<-Filter(function(x)!x$tag %in% c("execute_declaration","report_declaration"),ds)
    declared_names<-vapply(declarations,function(x)x$name,character(1))
    cache<-list();active<-character()
    leaf<-function(x,n,k){
        a<-if(isTRUE(descriptors))sl_c13b_core(source,profile,namespace,revision,n,k,max_rows,TRUE,TRUE)
           else sl_c13c_resolve(source,profile,namespace,revision,n,k,max_rows)
        list(form="literal_or_dependent",owner=a$owner,types=a$types,
             assignments=a$assignments,public_requested=a$public_requested,
             source_contract=a)
    }
    expression<-function(a){
        a<-sl_b_ungroup(a)
        if(a$tag=="name")return(resolve_name(a$name))
        need(a$tag=="call"&&a$callee$tag=="name","DESIGN_OPERATOR","registered direct design operator required")
        op<-a$callee$name
        allowed<-c("cross","join",if(isTRUE(set_ops))c("union","intersect","difference","project"))
        need(op %in% allowed&&!op %in% declared_names,
             "DESIGN_OPERATOR","unknown, unsupported or shadowed design operator")
        if(op=="project"){
            need(length(a$arguments)==2L&&is.null(a$arguments[[1L]]$name)&&identical(a$arguments[[2L]]$name,"factors"),
                 "DESIGN_ARGUMENT","project requires one positional design and named factors")
            return(sl_c13e_project(expression(a$arguments[[1L]]$expression),a$arguments[[2L]]$expression,max_rows))
        }
        need(length(a$arguments)==2L&&all(vapply(a$arguments,function(x)is.null(x$name),logical(1))),
             "DESIGN_ARGUMENT","two positional design operands required")
        combine<-if(op %in% c("cross","join"))sl_c13d_combine else sl_c13e_sets
        combine(op,expression(a$arguments[[1L]]$expression),
                expression(a$arguments[[2L]]$expression),max_rows)
    }
    resolve_name<-function(n){
        need(n %in% names(module),"DESIGN_REFERENCE","unresolved or wrong-kind design reference")
        need(!n %in% active,"DESIGN_CYCLE","cyclic reusable design composition")
        if(n %in% names(cache))return(cache[[n]])
        active<<-c(active,n);on.exit({active<<-head(active,-1L)},add=TRUE)
        d<-module[[n]]
        key<-sl_key("design",sl_i3_path(namespace,"module",n),revision)
        rec<-sl_reg_get(q$index$registry,key,"design")
        need(identical(rec$payload,sl_i3_canonical(sl_ast_payload(d))),"DESIGN_SOURCE","source and registry mismatch")
        if(d$tag=="design_declaration")a<-leaf(d,n,"template")
        else {
            z<-expression(d$expression)
            a<-list(form="reference",owner=key,types=z$types,assignments=z$assignments,
                   public_requested=z$public_requested,expression=sl_ast_payload(d$expression),operand=z)
        }
        cache[[n]]<<-a;a
    }
    if(kind=="template")a<-resolve_name(name)
    else {
        sk<-sl_key("study",sl_i3_path(namespace,"module",name),revision)
        roots<-Filter(function(r)identical(r$study,sk),q$roots)
        hits<-Filter(function(x)x$tag=="study_declaration"&&identical(x$name,name),ds)
        need(length(roots)==1L&&length(hits)==1L,"DESIGN_PROFILE","selected study required")
        dd<-Filter(function(x)x$tag %in% c("design","design_reference"),hits[[1L]]$body)
        need(length(dd)==1L,"DESIGN_PROFILE","one selected design required")
        d<-dd[[1L]];key<-roots[[1L]]$B$D[[1L]]
        rec<-sl_reg_get(q$index$registry,key,"design")
        need(identical(rec$payload,sl_i3_canonical(sl_ast_payload(d))),"DESIGN_SOURCE","source and registry mismatch")
        if(d$tag=="design")a<-leaf(d,name,"inline")
        else {
            z<-expression(d$expression)
            a<-list(form="reference",owner=key,types=z$types,assignments=z$assignments,
                   public_requested=z$public_requested,expression=sl_ast_payload(d$expression),operand=z)
        }
    }
    list(schema=if(isTRUE(descriptors))"SimLang-C1.3F1-descriptor-design-candidate-v0.1"else if(isTRUE(set_ops))"SimLang-C1.3E-set-design-candidate-v0.1"else"SimLang-C1.3D-composed-design-candidate-v0.1",declaration=q,
         owner=a$owner,composition=a,types=a$types,assignments=a$assignments,
         public_requested=a$public_requested,materialization_budget=max_rows,
         status=if(length(a$assignments))"finite_assignment_set_candidate"else"empty_assignment_set",
         scientific_ir=FALSE,scientific_admission=FALSE,authorization_granted=FALSE,
         runnable=FALSE,dispatch_authorized=FALSE)
}
sl_c13d_resolve <- function(source,profile,namespace,revision,name,kind="template",max_rows=256L) {
    sl_c13d_core(source,profile,namespace,revision,name,kind,max_rows,FALSE)
}
sl_c13d_check <- function(candidate,source,profile,namespace,revision,name,kind="template",max_rows=256L) {
    sl_c12a_need(identical(candidate,sl_c13d_resolve(source,profile,namespace,revision,name,kind,max_rows)),
        "DESIGN_REPLAY","composed design differs from source reconstruction")
    invisible(TRUE)
}
