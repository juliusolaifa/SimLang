# W4C3: ordered, finite-look conditional decision controller.
# Supplied prefix dispositions are not admitted scientific evidence.
# C4 binds this controller to locally reconstructed Student outcomes.
# No persistence, authentication or automatic scientific execution.
sl_w4c3_block_local <- function(contract_id,scenario,previous,first,states){
    need<-sl_w1b_need
    first<-sl_5a_int(first,1L,100000L)
    need(is.character(states)&&is.null(attributes(states))&&length(states)>=1L&&length(states)<=1000L&&!anyNA(states)&&
        all(states %in% c('Covered','Uncovered','Unresolved','TerminalScientificFailure','ValidReferenceUnavailable')),
        'PREC_PREFIX_STATE','ordered classified dispositions required; pending work is not a committed outcome')
    r<-list(contract_id=contract_id,scenario=scenario,previous=previous,first=first,
        last=as.integer(first+length(states)-1L),states=states)
    list(record=r,sha256=sl_w1e4_hash(r))
}
sl_w4c3_restore_local <- function(contract,scenario,blocks){
    need<-sl_w1b_need;h<-contract$identity;pr<-sl_w4c2_procedure()
    need(identical(h$schema,'SimLang-W4C2-sequence-contract-v0.1')&&identical(contract$contract_id,sl_w1e4_hash(h))&&
        !contract$scientific_admission&&!contract$stopping_authorized&&!contract$dispatch_authorized,
        'PREC_CONTROLLER_CONTRACT','local source-reconstructed conditional contract required')
    rows<-Filter(function(a)identical(a$scenario,scenario),h$rows)
    need(length(rows)==1L&&identical(rows[[1L]]$procedure,pr),'PREC_CONTROLLER_SCENARIO','one aligned scenario and procedure required')
    row<-rows[[1L]]
    need(is.list(blocks)&&is.null(attributes(blocks))&&length(blocks)<=100000L,'PREC_PREFIX_BLOCKS','bounded ordered block list required')
    N<-K<-0L;resolved<-0L;bad<-NULL;next_look<-1000L;history<-list()
    tip<-sl_w1e4_hash(list(contract_id=contract$contract_id,scenario=scenario,scope='W4C3-ordered-prefix-r1'))
    status<-'AwaitingLook';last_set<-NULL
    for(b in blocks){
        need(identical(status,'AwaitingLook'),'PREC_AFTER_STOP','no evidence may be appended after a terminal or blocked disposition')
        a<-b$record
        need(identical(b,sl_w4c3_block_local(contract$contract_id,scenario,tip,N+1L,a$states))&&
            a$last<=next_look,'PREC_PREFIX_ORDER','contiguous ordered block bounded by next registered look required')
        missing<-which(!a$states %in% c('Covered','Uncovered'))
        K<-as.integer(K+sum(a$states=='Covered'));N<-a$last;tip<-b$sha256
        if(length(missing)){
            bad<-list(replicate=as.integer(a$first+missing[[1L]]-1L),state=a$states[[missing[[1L]]]])
            resolved<-bad$replicate-1L
            status<-'UncertaintyUnavailable'
            if(N==next_look)history[[length(history)+1L]]<-list(N=N,K=NULL,set=NULL,disposition=status,prefix_tip=tip)
            next_look<-NULL
        }else{
            resolved<-N
            if(N==next_look){
                d<-sl_w4c3_decision_local(N,K);z<-d$set;last_set<-z;status<-d$status
                history[[length(history)+1L]]<-list(N=N,K=K,set=z,disposition=status,prefix_tip=tip)
                next_look<-d$next_look
            }
        }
    }
    terminal<-status %in% c('PrecisionAchieved','BudgetExhausted')
    point<-list(status=if(terminal)'AvailableAtConditionalStop'else'Withheld',
        value=if(terminal)K/N else NULL,denominator=if(terminal)N else NULL,
        unbiasedness_established=FALSE)
    mcse<-list(status='Withheld',value=NULL,denominator=NULL,
        reason=if(terminal)'fixed_count_MCSE_not_qualified_at_adaptive_stop'else'no_qualified_terminal_prefix')
    id<-list(schema='SimLang-W4C3-controller-v0.1',contract_id=contract$contract_id,scenario=scenario,
        target=row$target,point_evaluation=row$point_evaluation,port=row$port,ordered_prefix_tip=tip,
        recorded=N,resolved_prefix=resolved,covered=if(is.null(bad))K else NULL,
        history_sha256=sl_w1e4_hash(history),status=status,next_look=next_look,first_unresolved=bad)
    list(schema=id$schema,state_id=sl_w1e4_hash(id),identity=id,blocks=blocks,history=history,
        last_qualified_look=last_set,point=point,mcse=mcse,
        precision_achieved=identical(status,'PrecisionAchieved'),cap_reached=N==100000L,
        unmet_goal=if(terminal)!last_set$attained else NULL,
        evidence='ordered_supplied_dispositions_not_scientifically_admitted',
        applicability=row$applicability,scientific_admission=FALSE,stopping_authorized=FALSE,dispatch_authorized=FALSE)
}
sl_w4c3_append_local <- function(state,contract,scenario,first,states){
    need<-sl_w1b_need
    r<-sl_w4c3_restore_local(contract,scenario,state$blocks)
    need(identical(state,r)&&identical(r$identity$status,'AwaitingLook'),'PREC_CONTROLLER_REPLAY','current unblocked reconstructed state required')
    b<-sl_w4c3_block_local(contract$contract_id,scenario,r$identity$ordered_prefix_tip,first,states)
    need(first==r$identity$recorded+1L&&b$record$last<=r$identity$next_look,'PREC_PREFIX_ORDER','no gap, duplicate or skipped monitoring look')
    sl_w4c3_restore_local(contract,scenario,c(r$blocks,list(b)))
}
sl_w4c3_open <- function(contract,source,profile,namespace,revision,scenario){
    sl_w1b_need(identical(contract,sl_w4c2_contract(source,profile,namespace,revision)),
        'PREC_CONTROLLER_SOURCE','source-bound contract required')
    sl_w4c3_restore_local(contract,scenario,list())
}
sl_w4c3_check <- function(candidate,contract,source,profile,namespace,revision,scenario){
    sl_w1b_need(identical(contract,sl_w4c2_contract(source,profile,namespace,revision))&&
        identical(candidate,sl_w4c3_restore_local(contract,scenario,candidate$blocks)),
        'PREC_CONTROLLER_REPLAY','source and ordered-prefix reconstruction must agree')
    invisible(TRUE)
}

# Shared exact look disposition; no scientific evidence admitted here.
sl_w4c3_decision_local <- function(N,K){
    z<-sl_w4c2_counts_local(N,K)
    status<-if(z$attained)'PrecisionAchieved'else if(N==100000L)'BudgetExhausted'else'AwaitingLook'
    list(set=z,status=status,next_look=if(status=='AwaitingLook')N+1000L else NULL)
}
