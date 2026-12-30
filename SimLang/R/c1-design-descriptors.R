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
sl_c7_design_weights_local <- function(weights,assignments){
    need<-sl_c12a_need
    w<-sl_c7_design_map_local(weights,'DESIGN_WEIGHT_ALIGNMENT')
    need(length(assignments)>0L&&identical(names(w),sort(names(assignments),method='radix')),
        'DESIGN_WEIGHT_ALIGNMENT','exact complete realized scenario weight inventory required')
    w<-lapply(w,sl_c7_design_rat_local)
    need(all(vapply(w,function(x)x[1L]>=0,logical(1))),'DESIGN_WEIGHT_DOMAIN','nonnegative scientific weights required')
    total<-Reduce(function(a,b)sl_c7_design_rat_op_local(a,b,'+'),w,init=c(0,1))
    need(all(total==c(1,1)),'DESIGN_WEIGHT_NORMALIZATION','exact unit total required; no implicit normalization')
    w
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
    w<-sl_c7_design_weights_local(weights,assignments)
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
    sl_c7_design_weighted_values_local(measure$measure_id,metric,measure$identity$weights,values)
}

sl_c7_design_weighted_values_local <- function(measure_id,metric,w,values){
    need<-sl_c12a_need
    sl_i3_id(metric)
    values<-sl_c7_design_map_local(values,'DESIGN_WEIGHT_ALIGNMENT')
    need(identical(names(values),names(w)),'DESIGN_WEIGHT_ALIGNMENT','full aligned scenario value map required')
    v<-lapply(values,sl_c7_design_rat_local)
    a<-Map(function(x,y)sl_c7_design_rat_op_local(x,y,'*'),w,v)
    total<-Reduce(function(x,y)sl_c7_design_rat_op_local(x,y,'+'),a,init=c(0,1))
    list(measure_id=measure_id,metric=metric,values=v,weighted_contributions=a,
        exact=total,value=total[1L]/total[2L],scope='supplied_scenario_values_conditional_arithmetic_only',
        scientific_admission=FALSE,uncertainty_authorized=FALSE,dispatch_authorized=FALSE)
}

# C7.6E1B: bounded mixed continuous/finite product domain and selection
# custody. The native literal grid supplies the exact typed schema and
# a finite selected set, NOT a definition of the entire admissible domain.
# Dependent/restricted/descriptor templates require a separate contract;
# do not drop their restrictions to infer an unrestricted box.
sl_c7_domain_value_local <- function(x,t){
    need<-sl_c12a_need
    need((is.character(x)||is.logical(x))&&length(x)==1L&&!is.na(x)&&is.null(attributes(x)),
        'DESIGN_DOMAIN_VALUE','explicit exact decimal text or Boolean required')
    sl_c13a_value(if(is.logical(x))list(tag='boolean',value=x)else list(tag='number',value=x),t)
}
sl_c7_domain_row_local <- function(row,types,coordinates){
    need<-sl_c12a_need
    need(is.list(row)&&identical(names(row),names(types)),'DESIGN_DOMAIN_SCHEMA','exact typed coordinate inventory required')
    for(n in names(types)){
        v<-row[[n]];t<-types[[n]];d<-coordinates[[n]]
        need(identical(sl_b_membership(t,v)$status,'satisfied'),'DESIGN_DOMAIN_VALUE','typed coordinate membership required')
        if(d$kind=='finite'){
            key<-sl_c13a_value_token(v,t)
            need(key %in% names(d$values),'DESIGN_DOMAIN_OUTSIDE','coordinate outside finite admissible set')
        }else{
            a<-sl_c13b_rat(v);lo<-d$lower;hi<-d$upper
            left<-a[1L]*lo[2L]-lo[1L]*a[2L]
            right<-hi[1L]*a[2L]-a[1L]*hi[2L]
            need((left>0||(left==0&&d$closed[[1L]]))&&(right>0||(right==0&&d$closed[[2L]])),
                'DESIGN_DOMAIN_OUTSIDE','coordinate outside declared admissible interval')
        }
    }
    invisible(TRUE)
}
sl_c7_domain_contract_local <- function(source,profile,namespace,revision,design,coordinates,meaning,max_rows=256L){
    need<-sl_c12a_need
    sl_i3_text(meaning);need(nzchar(meaning),'DESIGN_DOMAIN_MEANING','explicit scientific domain meaning required')
    q<-sl_c13a_resolve(source,profile,namespace,revision,design,'template',max_rows)
    types<-q$types
    coordinates<-sl_c7_design_map_local(coordinates,'DESIGN_DOMAIN_SCHEMA')
    need(identical(names(coordinates),names(types)),'DESIGN_DOMAIN_SCHEMA','explicit domain for every native typed factor required')
    out<-list();has_interval<-FALSE
    for(n in names(types)){
        x<-coordinates[[n]];t<-types[[n]]
        need(is.list(x)&&is.character(x$kind)&&length(x$kind)==1L&&!is.na(x$kind),
            'DESIGN_DOMAIN_CONTRACT','one typed coordinate contract required')
        if(x$kind=='finite'){
            need(identical(names(x),c('kind','values'))&&is.list(x$values)&&is.null(names(x$values))&&length(x$values)>0L,
                'DESIGN_DOMAIN_CONTRACT','explicit nonempty finite set required')
            v<-lapply(x$values,sl_c7_domain_value_local,t=t)
            keys<-vapply(v,sl_c13a_value_token,character(1),t=t)
            need(!anyDuplicated(keys),'DESIGN_DOMAIN_DUPLICATE','finite admissible set must contain distinct exact values')
            names(v)<-keys
            out[[n]]<-list(kind='finite',values=v[sort(keys,method='radix')])
        }else{
            need(identical(x$kind,'interval')&&identical(names(x),c('kind','lower','upper','closed'))&&
                t$domain %in% c('Real','PositiveReal','NonnegativeReal','Probability'),
                'DESIGN_DOMAIN_CONTRACT','bounded continuous real-domain interval required')
            need(is.logical(x$closed)&&length(x$closed)==2L&&!anyNA(x$closed)&&is.null(attributes(x$closed)),
                'DESIGN_DOMAIN_CONTRACT','explicit endpoint inclusion flags required')
            # Bounds are represented exactly; the declared type must contain
            # the interval. PositiveReal allows zero only as an open bound.
            lo<-sl_c7_design_rat_local(x$lower);hi<-sl_c7_design_rat_local(x$upper)
            need(lo[1L]*hi[2L]<hi[1L]*lo[2L],'DESIGN_DOMAIN_CONTRACT','strictly ordered nondegenerate bounds required')
            need((t$domain=='Real')||
                (lo[1L]>=0&&(t$domain!='PositiveReal'||lo[1L]>0||!x$closed[[1L]])&&
                    (t$domain!='Probability'||hi[1L]<=hi[2L])),
                'DESIGN_DOMAIN_VALUE','interval must lie in declared mathematical domain')
            out[[n]]<-list(kind='interval',lower=lo,upper=hi,closed=x$closed)
            has_interval<-TRUE
        }
    }
    need(has_interval,'DESIGN_DOMAIN_CONTRACT','at least one continuous coordinate required in this profile')
    for(row in q$assignments)sl_c7_domain_row_local(row,types,out)
    id<-list(schema='SimLang-C7-product-admissible-domain-v0.1',namespace=namespace,revision=revision,owner=q$owner,
        source_sha256=digest::digest(source,algo='sha256',serialize=FALSE),
        software_sha256=digest::digest(file=sl_installed_manifest(),algo='sha256',serialize=FALSE),
        meaning=meaning,types=types,coordinates=out,public_requested=q$public_requested,
        source_grid_ids=names(q$assignments),source_grid_sha256=sl_w1e4_hash(q$assignments),
        materialization_budget=max_rows)
    list(identity=id,domain_id=sl_w1e4_hash(id),source_grid=q$assignments,source_contract=q,
        domain_scope='bounded_typed_product_not_finite_grid',scientific_admission=FALSE,
        authorization_granted=FALSE,runnable=FALSE,dispatch_authorized=FALSE)
}
# Record an explicitly supplied ordered selection sequence or the original
# finite native grid. The former is custody of supplied values, not proof
# of a random or adaptive policy. No replication or weight inferred.
sl_c7_selection_local <- function(source,profile,namespace,revision,design,coordinates,meaning,
        mode,selection,provenance,max_rows=256L,max_records=1024L){
    need<-sl_c12a_need
    d<-sl_c7_domain_contract_local(source,profile,namespace,revision,design,coordinates,meaning,max_rows)
    need(is.integer(max_records)&&length(max_records)==1L&&!is.na(max_records)&&max_records>0L,
        'DESIGN_RESOURCE','positive integer selection-record budget required')
    need(is.character(mode)&&length(mode)==1L&&!is.na(mode)&&mode %in% c('native_grid','supplied_ordered'),
        'DESIGN_SELECTION_MODE','explicit grid or supplied ordered selection required')
    sl_i3_text(provenance);need(nzchar(provenance),'DESIGN_SELECTION_PROVENANCE','explicit selection provenance required')
    types<-d$identity$types
    if(mode=='native_grid'){
        need(is.null(selection),'DESIGN_SELECTION_MODE','native grid comes only from source')
        # The canonical source-set order is inventory order, not a claim
        # about the order in which scientific actions were executed.
        input<-unname(d$source_grid)
    }else{
        need(is.list(selection)&&is.null(names(selection)),'DESIGN_SELECTION_MODE','explicit ordered list of selected assignments required')
        need(length(selection)<=max_records,'DESIGN_RESOURCE','selection-record budget exceeded')
        input<-lapply(selection,function(row){
            row<-sl_c7_design_map_local(row,'DESIGN_DOMAIN_SCHEMA')
            need(identical(names(row),names(types)),'DESIGN_DOMAIN_SCHEMA','exact typed coordinate inventory required')
            Map(sl_c7_domain_value_local,row,types)
        })
    }
    need(length(input)<=max_records,'DESIGN_RESOURCE','selection-record budget exceeded')
    rows<-list();history<-list();multiplicity<-list();tip<-sl_w1e4_hash(list(domain_id=d$domain_id,mode=mode,provenance=provenance))
    for(i in seq_along(input)){
        row<-input[[i]]
        sl_c7_domain_row_local(row,types,d$identity$coordinates)
        key<-sl_c13a_row_token(row,types)
        fresh<-!key %in% names(rows)
        if(fresh){
            need(length(rows)<max_rows,'DESIGN_RESOURCE','distinct selected scenario budget exceeded')
            rows[[key]]<-row;multiplicity[[key]]<-0L
        }else need(identical(rows[[key]],row),'DESIGN_IDENTITY','inconsistent canonical selected assignment')
        multiplicity[[key]]<-multiplicity[[key]]+1L
        a<-list(index=as.integer(i),scenario_id=key,first_selection=fresh,occurrence=multiplicity[[key]],previous=tip)
        tip<-sl_w1e4_hash(a)
        history[[i]]<-list(record=a,sha256=tip)
    }
    if(length(rows)){ix<-sort(names(rows),method='radix');rows<-rows[ix];multiplicity<-multiplicity[ix]}
    id<-list(schema='SimLang-C7-finite-selection-v0.1',domain_id=d$domain_id,mode=mode,provenance=provenance,
        selection_count=as.integer(length(history)),distinct_count=as.integer(length(rows)),assignments=rows,
        multiplicity=multiplicity,history=history,tip=tip,materialization_budget=max_rows,selection_budget=max_records,
        selection_scope=if(mode=='native_grid')'canonical_grid_inventory_not_execution_order'else'supplied_ordered_selection_not_policy_qualification')
    list(identity=id,selection_id=sl_w1e4_hash(id),domain=d,
        population_scope='selected_finite_scenarios_only',global_domain_inference=FALSE,
        randomization_authorized=FALSE,replication_inferred=FALSE,scientific_weights_inferred=FALSE,
        scientific_admission=FALSE,runnable=FALSE,dispatch_authorized=FALSE)
}
sl_c7_selection_check_local <- function(candidate,source,profile,namespace,revision,design,coordinates,meaning,
        mode,selection,provenance,max_rows=256L,max_records=1024L){
    sl_c12a_need(identical(candidate,sl_c7_selection_local(source,profile,namespace,revision,design,coordinates,
        meaning,mode,selection,provenance,max_rows,max_records)),
        'DESIGN_REPLAY','exact domain and finite selection reconstruction required')
    invisible(TRUE)
}

# C7.6E1C: deterministic, source-bound conditional adaptive selection.
# A declared finite action map may include off-grid admissible points.
# Only the pending request may receive one explicitly supplied outcome.
# Supplied outcomes are NOT independently admitted scientific evidence.
sl_c7_adaptive_design_local <- function(source,profile,namespace,revision,design,coordinates,meaning,
        policy,outcomes=list(),max_rows=256L,max_records=1024L){
    need<-sl_c12a_need
    d<-sl_c7_domain_contract_local(source,profile,namespace,revision,design,coordinates,meaning,max_rows)
    need(is.integer(max_records)&&length(max_records)==1L&&!is.na(max_records)&&max_records>0L,
        'DESIGN_RESOURCE','positive integer selection-record budget required')
    need(is.list(policy)&&identical(names(policy),c('producer','metric','threshold','actions','initial','below','at_or_above','max_epochs')),
        'DESIGN_POLICY','explicit deterministic scalar threshold policy required')
    sl_i3_id(policy$producer);sl_i3_id(policy$metric)
    need(is.integer(policy$max_epochs)&&length(policy$max_epochs)==1L&&!is.na(policy$max_epochs)&&
        policy$max_epochs>=1L&&policy$max_epochs<=max_records,
        'DESIGN_POLICY_BUDGET','positive registered epoch budget within materialization budget required')
    threshold<-sl_c7_design_rat_local(policy$threshold)
    types<-d$identity$types
    actions<-sl_c7_design_map_local(policy$actions,'DESIGN_POLICY_ACTION')
    actions<-lapply(actions,function(row){
        row<-sl_c7_design_map_local(row,'DESIGN_DOMAIN_SCHEMA')
        need(identical(names(row),names(types)),'DESIGN_DOMAIN_SCHEMA','exact action coordinate inventory required')
        v<-Map(sl_c7_domain_value_local,row,types)
        sl_c7_domain_row_local(v,types,d$identity$coordinates)
        list(scenario_id=sl_c13a_row_token(v,types),assignment=v)
    })
    for(n in names(actions))sl_i3_id(n)
    for(n in c('initial','below','at_or_above')){
        sl_i3_id(policy[[n]])
        need(policy[[n]] %in% names(actions),'DESIGN_POLICY_ACTION','declared action identity required')
    }
    id<-list(schema='SimLang-C7-adaptive-threshold-policy-v0.1',domain_id=d$domain_id,
        producer=policy$producer,metric=policy$metric,threshold=threshold,actions=actions,
        initial=policy$initial,below=policy$below,at_or_above=policy$at_or_above,max_epochs=policy$max_epochs,
        information='only_completed_current_epoch_outcome',tie_rule='at_or_above',
        unavailable_rule='block_without_imputation',selection_budget=max_records)
    policy_id<-sl_w1e4_hash(id)
    need(is.list(outcomes)&&is.null(names(outcomes))&&length(outcomes)<=policy$max_epochs,
        'DESIGN_POLICY_HISTORY','ordered bounded outcome prefix required')
    tip<-sl_w1e4_hash(list(policy_id=policy_id,scope='adaptive_epoch_history'))
    pending_local<-function(epoch,action,previous){
        q<-list(policy_id=policy_id,epoch=as.integer(epoch),action=action,
            scenario_id=actions[[action]]$scenario_id,producer=id$producer,metric=id$metric,previous=previous)
        list(identity=q,request_id=sl_w1e4_hash(q))
    }
    pending<-pending_local(1L,id$initial,tip);selected<-list();history<-list();status<-'AwaitingOutcome'
    add<-function(action){
        # E1B owns canonical selection-set and multiplicity construction.
        # Convert its existing exact carrier back to explicit literal input.
        lapply(actions[[action]]$assignment,function(x)if(x$kind=='boolean')x$value else x$literal)
    }
    selected[[1L]]<-add(id$initial)
    for(i in seq_along(outcomes)){
        need(identical(status,'AwaitingOutcome')&&!is.null(pending),'DESIGN_POLICY_AFTER_STOP','no outcome after terminal or blocked epoch')
        o<-outcomes[[i]]
        need(is.list(o)&&identical(names(o),c('request','status','value'))&&identical(o$request,pending),
            'DESIGN_POLICY_OUTCOME','exact current epoch request required, including producer, metric and history identity')
        need(is.character(o$status)&&length(o$status)==1L&&!is.na(o$status)&&o$status %in% c('Available','Unavailable'),
            'DESIGN_POLICY_OUTCOME','explicit outcome disposition required')
        value<-NULL;next_action<-NULL
        if(o$status=='Unavailable'){
            need(is.null(o$value),'DESIGN_POLICY_OUTCOME','no value for unavailable outcome')
            status<-'BlockedUnavailable'
        }else{
            value<-sl_c7_design_rat_local(o$value)
            if(i==id$max_epochs)status<-'BudgetExhausted'
            else{
                below<-value[1L]*threshold[2L]<threshold[1L]*value[2L]
                next_action<-if(below)id$below else id$at_or_above
            }
        }
        a<-list(request=pending,status=o$status,value=value,decision=status,next_action=next_action,previous=tip)
        tip<-sl_w1e4_hash(a);history[[i]]<-list(record=a,sha256=tip)
        if(is.null(next_action))pending<-NULL
        else{
            pending<-pending_local(i+1L,next_action,tip)
            selected[[length(selected)+1L]]<-add(next_action)
        }
    }
    selection<-sl_c7_selection_local(source,profile,namespace,revision,design,coordinates,meaning,
        'supplied_ordered',selected,paste0('conditional policy ',policy_id),max_rows,max_records)
    state<-list(schema='SimLang-C7-adaptive-design-state-v0.1',policy_id=policy_id,
        selection_id=selection$selection_id,completed_epochs=as.integer(length(history)),status=status,
        pending=pending,history=history,tip=tip)
    list(identity=state,state_id=sl_w1e4_hash(state),policy=id,selection=selection,
        scope='conditional_deterministic_policy_replay_on_supplied_outcomes',
        scientific_admission=FALSE,outcome_authentication=FALSE,stopping_authorized=FALSE,
        uncertainty_authorized=FALSE,global_domain_inference=FALSE,randomization_authorized=FALSE,
        runnable=FALSE,dispatch_authorized=FALSE)
}
sl_c7_adaptive_design_check_local <- function(candidate,source,profile,namespace,revision,design,coordinates,meaning,
        policy,outcomes=list(),max_rows=256L,max_records=1024L){
    sl_c12a_need(identical(candidate,sl_c7_adaptive_design_local(source,profile,namespace,revision,design,coordinates,
        meaning,policy,outcomes,max_rows,max_records)),
        'DESIGN_REPLAY','exact policy, outcome prefix and selection reconstruction required')
    invisible(TRUE)
}

# C7.6E1D: explicit same-tag branchwise algebra. Reuse common C1 set,
# join and projection operations; no implicit cross-tag schema mapping.
sl_c7_tagged_algebra_local <- function(source,profile,namespace,revision,left,op,right=NULL,factors=NULL,max_rows=256L){
    need<-sl_c12a_need
    need(is.character(op)&&length(op)==1L&&!is.na(op)&&op %in% c('union','intersect','difference','cross','join','project'),
        'DESIGN_OPERATOR','registered tagged branchwise operator required')
    l<-sl_c7_tagged_design_local(source,profile,namespace,revision,left,max_rows)
    tags<-names(l$identity$schemas);r<-NULL
    if(op=='project'){
        need(is.null(right),'DESIGN_ARGUMENT','projection has no right operand')
        factors<-sl_c7_design_map_local(factors,'DESIGN_TAGS')
        need(identical(names(factors),tags),'DESIGN_TAGS','explicit factor selection for every retained tag required')
    }else{
        need(is.null(factors),'DESIGN_ARGUMENT','binary algebra has no projection selection')
        r<-sl_c7_tagged_design_local(source,profile,namespace,revision,right,max_rows)
        need(identical(names(r$identity$schemas),tags),'DESIGN_TAGS','same tag inventory required; no implicit mapping')
    }
    branches<-list();schemas<-list();rows<-list();common<-list()
    for(tag in tags){
        u<-l$branch_contracts[[tag]]
        if(op=='project'){
            f<-factors[[tag]]
            need(is.character(f)&&!anyNA(f)&&is.null(attributes(f))&&!anyDuplicated(f),
                'DESIGN_ARGUMENT','explicit distinct coordinate names required')
            ast<-list(tag='sequence',items=lapply(f,function(n)list(tag='string',value=n)))
            z<-sl_c13e_project(u,ast,max_rows)
        }else{
            v<-r$branch_contracts[[tag]]
            need(identical(l$identity$schemas[[tag]]$meaning,r$identity$schemas[[tag]]$meaning),
                'DESIGN_TAGS','same declared scientific meaning required for matching tag')
            z<-if(op %in% c('cross','join'))sl_c13d_combine(op,u,v,max_rows)else sl_c13e_sets(op,u,v,max_rows)
        }
        for(n in intersect(names(common),names(z$types)))need(identical(common[[n]],z$types[[n]]),
            'DESIGN_SCHEMA','conflicting result factor type across alternatives')
        common<-c(common,z$types[setdiff(names(z$types),names(common))])
        branches[[tag]]<-z
        schemas[[tag]]<-list(meaning=l$identity$schemas[[tag]]$meaning,types=z$types,public_requested=z$public_requested)
        need(length(rows)+length(z$assignments)<=max_rows,'DESIGN_RESOURCE','tagged result materialization budget exceeded')
        for(id in names(z$assignments)){
            key<-sl_i3_path('tagged_scenario',tag,id)
            rows[[key]]<-list(tag=tag,assignment_id=id,assignment=z$assignments[[id]])
        }
    }
    if(length(rows))rows<-rows[sort(names(rows),method='radix')]
    id<-list(schema='SimLang-C7-tagged-algebra-v0.1',op=op,left=l$design_id,right=if(is.null(r))NULL else r$design_id,
        schemas=schemas,assignments=rows,branch_results_sha256=sl_w1e4_hash(branches),materialization_budget=max_rows)
    list(identity=id,design_id=sl_w1e4_hash(id),branch_results=branches,left=l,right=r,
        scope='explicit_same_tag_branchwise_algebra',scientific_admission=FALSE,authorization_granted=FALSE,runnable=FALSE,dispatch_authorized=FALSE)
}
sl_c7_tagged_algebra_check_local <- function(candidate,source,profile,namespace,revision,left,op,right=NULL,factors=NULL,max_rows=256L){
    sl_c12a_need(identical(candidate,sl_c7_tagged_algebra_local(source,profile,namespace,revision,left,op,right,factors,max_rows)),
        'DESIGN_REPLAY','exact source-bound tagged algebra reconstruction required')
    invisible(TRUE)
}
# A scientific measure over the distinct scenarios of a selected set.
# Exact selection reconstruction retains multiplicities but does not use
# them as weights. Only supplied-value conditional arithmetic is claimed.
sl_c7_selected_measure_local <- function(source,profile,namespace,revision,design,coordinates,meaning,
        mode,selection,provenance,weights,weight_meaning,max_rows=256L,max_records=1024L){
    sl_i3_text(weight_meaning)
    sl_c12a_need(nzchar(weight_meaning),'DESIGN_WEIGHT_MEANING','explicit scientific weighting objective required')
    q<-sl_c7_selection_local(source,profile,namespace,revision,design,coordinates,meaning,
        mode,selection,provenance,max_rows,max_records)
    w<-sl_c7_design_weights_local(weights,q$identity$assignments)
    id<-list(schema='SimLang-C7-selected-scientific-measure-v0.1',selection_id=q$selection_id,domain_id=q$domain$domain_id,
        meaning=weight_meaning,weights=w,scope='distinct_selected_scenarios_not_selection_multiplicity')
    list(identity=id,measure_id=sl_w1e4_hash(id),selection=q,scientific_admission=FALSE,global_domain_inference=FALSE,
        runnable=FALSE,dispatch_authorized=FALSE)
}
sl_c7_selected_weighted_preview_local <- function(measure,source,profile,namespace,revision,design,coordinates,meaning,
        mode,selection,provenance,weights,weight_meaning,metric,values,max_rows=256L,max_records=1024L){
    sl_c12a_need(identical(measure,sl_c7_selected_measure_local(source,profile,namespace,revision,design,coordinates,meaning,
        mode,selection,provenance,weights,weight_meaning,max_rows,max_records)),
        'DESIGN_REPLAY','exact selected scientific measure reconstruction required')
    sl_c7_design_weighted_values_local(measure$measure_id,metric,measure$identity$weights,values)
}
