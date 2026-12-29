# C1.3A: finite typed literal assignment sets. No scenario registration,
# method authorization, sampling, implicit filtering or public dispatch.
# Exact equality is the existing I3B decimal / Boolean representation.
sl_c13a_value <- function(a,t) {
    a<-sl_b_ungroup(a)
    v<-if(a$tag=="boolean")sl_b_scalar(a$value)else sl_f_literal(a)
    m<-sl_b_membership(t,v)
    sl_c12a_need(identical(m$status,"satisfied"),"DESIGN_MEMBERSHIP",
        paste("exact factor membership not established:",m$reason))
    if(v$kind=="boolean")return(v)
    z<-v$exact
    # Canonical value independent of decimal spelling; raw source separately retained.
    lit<-if(z$sign==0L)"0"else paste0(if(z$sign<0L)"-"else"",z$digits,"e",z$exponent)
    sl_b_scalar(lit)
}
sl_c13a_value_token <- function(v,t) {
    if(identical(t$domain,"Distribution"))return(sl_i3_path("Distribution",sl_c13f_kind(v)))
    if(v$kind=="boolean")return(sl_i3_path(t$domain,if(v$value)"true"else"false"))
    z<-v$exact
    sl_i3_path(t$domain,as.character(z$sign),z$digits,as.character(z$exponent))
}
sl_c13a_row_token <- function(row,types) {
    parts<-list("scenario")
    # The empty schema has the unique zero-coordinate assignment key.
    for(n in sort(as.character(names(types)),method="radix")){
        v<-row[[n]];t<-types[[n]]
        parts<-c(parts,list(n,t$domain))
        if(identical(t$domain,"Distribution"))parts<-c(parts,list(sl_c13f_kind(v)))
        else if(v$kind=="boolean")parts<-c(parts,list(if(v$value)"true"else"false"))
        else {z<-v$exact;parts<-c(parts,list(as.character(z$sign),z$digits,as.character(z$exponent)))}
    }
    do.call(sl_i3_path,parts)
}
sl_c13a_resolve <- function(source,profile,namespace,revision,name,kind="template",max_rows=256L) {
    need<-sl_c12a_need
    need(is.integer(max_rows)&&length(max_rows)==1L&&!is.na(max_rows)&&max_rows>0L,
        "DESIGN_RESOURCE","explicit positive integer materialization budget required")
    q<-sl_c12a_collect(source,profile,namespace,revision);name<-sl_i3_id(name)
    need(kind %in% c("template","inline"),"DESIGN_PROFILE","explicit template or inline design required")
    ds<-sl_parse(source,profile,"module")$tree$declarations
    hits<-Filter(function(d)identical(d$name,name)&&identical(d$tag,
        if(kind=="template")"design_declaration"else"study_declaration"),ds)
    need(length(hits)==1L,"DESIGN_PROFILE","one selected literal design required")
    d<-hits[[1L]]
    if(kind=="template")key<-sl_key("design",sl_i3_path(namespace,"module",name),revision)
    else {
        sk<-sl_key("study",sl_i3_path(namespace,"module",name),revision)
        rt<-Filter(function(r)identical(r$study,sk),q$roots)
        need(length(rt)==1L,"DESIGN_PROFILE","selected study root required")
        key<-rt[[1L]]$B$D[[1L]]
        dd<-Filter(function(x)x$tag=="design",d$body)
        need(length(dd)==1L,"DESIGN_PROFILE","inline design required; composition separate")
        d<-dd[[1L]]
    }
    rec<-sl_reg_get(q$index$registry,key,"design")
    need(identical(rec$payload,sl_i3_canonical(sl_ast_payload(d))),"DESIGN_SOURCE","source and registry mismatch")
    types<-list();choices<-list();custody<-list();public<-character()
    for(x in d$body){
        if(x$tag=="public"){public<-c(public,unlist(x$names,use.names=FALSE));next}
        need(x$tag=="binding"&&!is.null(x$type),"DESIGN_PROFILE",
            "explicit typed literal factors only in this increment; no restriction or dependency silently ignored",key)
        n<-x$name
        need(!n %in% names(types),"DUPLICATE_FACTOR","duplicate immutable factor",key)
        t<-sl_b_type(x$type)
        need(sl_c12b_scalar(t),"DESIGN_PROFILE","scalar mathematical factor required",key)
        a<-sl_b_ungroup(x$expression)
        items<-if(a$tag=="sequence")a$items else list(a)
        vals<-lapply(items,sl_c13a_value,t=t)
        tokens<-vapply(vals,sl_c13a_value_token,character(1),t=t)
        keep<-!duplicated(tokens)
        types[[n]]<-t;choices[[n]]<-vals[keep]
        custody[[n]]<-list(source_count=length(vals),unique_count=sum(keep),
            duplicate_count=sum(!keep),syntax=sl_ast_payload(x))
    }
    need(length(types)>0L,"DESIGN_PROFILE","at least one named factor in this increment",key)
    need(!anyDuplicated(public)&&all(public %in% names(types)),"DESIGN_PUBLIC",
         "public requests must name distinct declared factors",key)
    # Empty factors make the Cartesian product empty. No materialization or
    # resource refusal for an earlier nonempty prefix of an empty design.
    counts<-lengths(choices)
    rows<-list()
    if(all(counts>0L)){
        total<-1
        for(n in counts){
            need(total<=floor(max_rows/n),"DESIGN_RESOURCE",
                 "assignment materialization budget exceeded; not a scientific domain restriction",key)
            total<-total*n
        }
        rows<-list(list())
        for(n in names(choices)){
            nexts<-list()
            for(r in rows)for(v in choices[[n]]){
                a<-r;a[[n]]<-v;nexts[[length(nexts)+1L]]<-a
            }
            rows<-nexts
        }
    }
    # Keep traversal order separately from canonical assignment-set identity.
    # No scientific ordering or execution priority inferred from this order.
    rows<-lapply(rows,function(r)r[sort(names(r),method="radix")])
    ids<-vapply(rows,sl_c13a_row_token,character(1),types=types)
    need(!anyDuplicated(ids),"DESIGN_IDENTITY","duplicate assignment identity after collapse",key)
    names(rows)<-ids
    set_order<-order(ids,method="radix")
    list(schema="SimLang-C1.3A-literal-design-candidate-v0.1",declaration=q,owner=key,
         types=types[sort(names(types),method="radix")],choices=choices,custody=custody,
         traversal_ids=as.list(ids),assignments=rows[set_order],
         public_requested=as.list(sort(public,method="radix")),
         status=if(length(rows))"finite_assignment_set_candidate"else"empty_assignment_set",
         materialization_budget=max_rows,scientific_ir=FALSE,scientific_admission=FALSE,
         authorization_granted=FALSE,runnable=FALSE,dispatch_authorized=FALSE)
}
sl_c13a_check <- function(candidate,source,profile,namespace,revision,name,kind="template",max_rows=256L) {
    sl_c12a_need(identical(candidate,sl_c13a_resolve(source,profile,namespace,revision,name,kind,max_rows)),
        "DESIGN_REPLAY","assignment candidate differs from source-bound reconstruction")
    invisible(TRUE)
}
