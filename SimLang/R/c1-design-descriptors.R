# C1.3F1: the two already qualified W3D literal law choices.
# No new law type, general distribution equality, parameter evaluation,
# sampler realization, or change to W3D scenario keys.
sl_c13f_descriptor <- function(a) {
    need<-sl_c12a_need
    a<-sl_b_ungroup(a)
    need(identical(a$tag,"call")&&identical(a$callee$tag,"name")&&a$callee$name %in% c("Normal","StudentT"),
        "DESIGN_DESCRIPTOR_PROFILE","registered W3D literal law choice required")
    law<-a$callee$name
    signature<-sl_c_lookup(sl_c_catalog(),"call",law)
    args<-sl_d4_args(a,signature)
    values<-lapply(args,function(x){
        x<-sl_b_ungroup(x)
        need(x$tag=="number"||(x$tag=="unary"&&x$operator %in% c("+","-")&&x$operand$tag=="number"),
             "DESIGN_DESCRIPTOR_PROFILE","exact literal parameters required")
        sl_f_literal(x)
    })
    expected<-if(law=="Normal")c("0","1")else"3"
    for(j in seq_along(values)){
        t<-sl_c_type(signature$domains[[j]])
        need(identical(sl_b_membership(t,values[[j]])$status,"satisfied"),
            "DESIGN_DESCRIPTOR_DOMAIN","law parameter violates mathematical domain")
        need(identical(values[[j]]$exact,sl_b_scalar(expected[j])$exact),
            "DESIGN_DESCRIPTOR_PROFILE","law parameters outside existing W3D profile")
    }
    # Canonical descriptor payload intentionally excludes original spelling;
    # original source syntax stays in the declaration/custody.
    list(kind=if(law=="Normal")"Normal"else"StudentT3",
         law=law,revision=signature$revision,
         parameters=setNames(lapply(expected,sl_b_scalar),names(args)),
         sampling_authorized=FALSE)
}
sl_c13f_kind <- function(v) {
    sl_c12a_need(is.list(v)&&identical(v$sampling_authorized,FALSE)&&v$kind %in% c("Normal","StudentT3"),
        "DESIGN_DESCRIPTOR_PROFILE","unknown descriptor identity")
    v$kind
}
sl_c13f_resolve <- function(source,profile,namespace,revision,name,kind="template",max_rows=256L) {
    sl_c13d_core(source,profile,namespace,revision,name,kind,max_rows,TRUE,TRUE)
}
sl_c13f_check <- function(candidate,source,profile,namespace,revision,name,kind="template",max_rows=256L) {
    sl_c12a_need(identical(candidate,sl_c13f_resolve(source,profile,namespace,revision,name,kind,max_rows)),
        "DESIGN_REPLAY","descriptor design differs from source reconstruction")
    invisible(TRUE)
}

# C7.6E1A: Book I typed finite weighted and alternative-schema contracts.
# Internal source-reconstructed contracts, not new grammar or dispatch.
sl_c7_design_map_local <- function(x,code){
    sl_c12a_need(is.list(x)&&!is.null(names(x))&&!anyNA(names(x))&&
        all(nzchar(names(x)))&&!anyDuplicated(names(x)),
        code,'unique nonempty named contract map required')
    x[sort(names(x),method='radix')]
}
sl_c7_tagged_design_local <- function(source,profile,namespace,revision,branches,max_rows=256L){
    need<-sl_c12a_need
    branches<-sl_c7_design_map_local(branches,'DESIGN_TAGS')
    need(length(branches)>0L&&is.integer(max_rows)&&length(max_rows)==1L&&!is.na(max_rows)&&max_rows>0L,
        'DESIGN_RESOURCE','positive bounded materialization budget required')
    rows<-list();schemas<-list();contracts<-list();common<-list()
    for(tag in names(branches)){
        sl_i3_id(tag);b<-branches[[tag]]
        need(is.list(b)&&identical(names(b),c('design','meaning')),'DESIGN_TAGS','explicit design and scientific tag meaning required')
        sl_i3_id(b$design);sl_i3_text(b$meaning)
        need(nzchar(b$meaning),'DESIGN_TAGS','nonempty scientific tag meaning required')
        q<-sl_c13f_resolve(source,profile,namespace,revision,b$design,'template',max_rows)
        for(n in intersect(names(common),names(q$types)))need(identical(common[[n]],q$types[[n]]),
            'DESIGN_SCHEMA','conflicting common factor type across alternatives requires explicit mapping')
        common<-c(common,q$types[setdiff(names(q$types),names(common))])
        schemas[[tag]]<-list(meaning=b$meaning,owner=q$owner,types=q$types,public_requested=q$public_requested)
        contracts[[tag]]<-q
        need(length(rows)+length(q$assignments)<=max_rows,'DESIGN_RESOURCE','tagged materialization budget exceeded')
        for(id in names(q$assignments)){
            key<-sl_i3_path('tagged_scenario',tag,id)
            rows[[key]]<-list(tag=tag,assignment_id=id,assignment=q$assignments[[id]])
        }
    }
    if(length(rows))rows<-rows[sort(names(rows),method='radix')]
    id<-list(schema='SimLang-C7-tagged-design-v0.1',namespace=namespace,revision=revision,
        source_sha256=digest::digest(source,algo='sha256',serialize=FALSE),
        software_sha256=digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE),
        branches=branches,schemas=schemas,assignments=rows,materialization_budget=max_rows)
    list(identity=id,design_id=sl_w1e4_hash(id),branch_contracts=contracts,
        scope='source_bound_tagged_finite_design_contract',scientific_admission=FALSE,
        authorization_granted=FALSE,runnable=FALSE,dispatch_authorized=FALSE)
}
sl_c7_tagged_design_check_local <- function(candidate,source,profile,namespace,revision,branches,max_rows=256L){
    sl_c12a_need(identical(candidate,sl_c7_tagged_design_local(source,profile,namespace,revision,branches,max_rows)),
        'DESIGN_REPLAY','exact tagged design reconstruction required')
    invisible(TRUE)
}
# Exact bounded rational arithmetic uses the inherited I3B kernel.
sl_c7_design_rat_local <- function(text){
    sl_c12a_need(is.character(text)&&length(text)==1L&&!is.na(text)&&is.null(attributes(text)),
        'DESIGN_WEIGHT_VALUE','explicit exact decimal text required')
    sl_c13b_rat(sl_b_scalar(text))
}
sl_c7_design_rat_op_local <- function(a,b,op){
    z<-switch(op,'+'=sl_b_rat(a[1L]*b[2L]+b[1L]*a[2L],a[2L]*b[2L]),
        '*'=sl_b_rat(a[1L]*b[1L],a[2L]*b[2L]))
    sl_c12a_need(!is.null(z),'DESIGN_EXACT_UNRESOLVED','weighted arithmetic outside inherited exact rational budget')
    z
}
sl_c7_design_measure_local <- function(source,profile,namespace,revision,design,weights,meaning,max_rows=256L,branches=NULL){
    need<-sl_c12a_need
    sl_i3_text(meaning);need(nzchar(meaning),'DESIGN_WEIGHT_MEANING','explicit scientific weighting objective required')
    if(is.null(branches)){
        q<-sl_c13f_resolve(source,profile,namespace,revision,design,'template',max_rows)
        assignments<-q$assignments
        owner<-list(kind='finite',owner=q$owner,types=q$types,assignments=assignments)
    }else{
        need(is.null(design),'DESIGN_WEIGHT_SCHEMA','one finite or tagged design contract required')
        q<-sl_c7_tagged_design_local(source,profile,namespace,revision,branches,max_rows)
        assignments<-q$identity$assignments;owner<-list(kind='tagged',design_id=q$design_id)
    }
    w<-sl_c7_design_map_local(weights,'DESIGN_WEIGHT_ALIGNMENT')
    need(length(assignments)>0L&&identical(names(w),sort(names(assignments),method='radix')),
        'DESIGN_WEIGHT_ALIGNMENT','exact complete realized scenario weight inventory required')
    w<-lapply(w,sl_c7_design_rat_local)
    need(all(vapply(w,function(x)x[1L]>=0,logical(1))),'DESIGN_WEIGHT_DOMAIN','nonnegative scientific weights required')
    total<-Reduce(function(a,b)sl_c7_design_rat_op_local(a,b,'+'),w,init=c(0,1))
    need(all(total==c(1,1)),'DESIGN_WEIGHT_NORMALIZATION','exact unit total required; no implicit normalization')
    id<-list(schema='SimLang-C7-finite-scientific-measure-v0.1',namespace=namespace,revision=revision,
        source_sha256=digest::digest(source,algo='sha256',serialize=FALSE),
        software_sha256=digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE),
        design=owner,meaning=meaning,weights=w,weight_scope='scientific_measure_not_selection_replication_or_priority')
    list(identity=id,measure_id=sl_w1e4_hash(id),design=q,scientific_admission=FALSE,
        runnable=FALSE,dispatch_authorized=FALSE)
}
# Supplied scenario values are arithmetic previews, not admitted estimates.
# No missing-value renormalization or implicit transformation.
sl_c7_design_weighted_preview_local <- function(measure,source,profile,namespace,revision,design,
        weights,meaning,metric,values,max_rows=256L,branches=NULL){
    need<-sl_c12a_need
    need(identical(measure,sl_c7_design_measure_local(source,profile,namespace,revision,design,weights,meaning,max_rows,branches)),
        'DESIGN_REPLAY','exact scientific measure reconstruction required')
    sl_i3_id(metric)
    values<-sl_c7_design_map_local(values,'DESIGN_WEIGHT_ALIGNMENT')
    w<-measure$identity$weights
    need(identical(names(values),names(w)),'DESIGN_WEIGHT_ALIGNMENT','full aligned scenario value map required')
    v<-lapply(values,sl_c7_design_rat_local)
    a<-Map(function(x,y)sl_c7_design_rat_op_local(x,y,'*'),w,v)
    total<-Reduce(function(x,y)sl_c7_design_rat_op_local(x,y,'+'),a,init=c(0,1))
    list(measure_id=measure$measure_id,metric=metric,values=v,weighted_contributions=a,
        exact=total,value=total[1L]/total[2L],scope='supplied_scenario_values_conditional_arithmetic_only',
        scientific_admission=FALSE,uncertainty_authorized=FALSE,dispatch_authorized=FALSE)
}
