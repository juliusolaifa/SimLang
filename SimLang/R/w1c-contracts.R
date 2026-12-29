# W1C1: compatibility projection of the common exact signature catalog.
# Retains the historical opt-in static typing boundary, not numerical dispatch.
sl_w1c_catalog <- function() sl_c2_catalog("W1C")
sl_w1c_infer <- function(ast, env=list()) sl_c_infer(ast, env, sl_w1c_catalog())

# C2.6: common evidence construction for scoped foundational statistics.
sl_c2_stat_signature <- function(op){
    sl_a4_require(op %in% c('sd','quantile','interval'),'STATISTICAL_PROFILE','registered foundational statistical operation required')
    sl_c2_lookup('call',op,'r1','W1C')
}
sl_c2_stat_proof <- function(sig,interval=FALSE){
    if(interval)return(list(signature=sig,accuracy='uncertified',scientific_admission='not_established'))
    list(signature=sig,input_scope='represented_binary64',accuracy='uncertified')
}
sl_c2_stat_scalar_outcome <- function(t,z,id,prov,exact){
    o<-sl_a4_realize(t,list(z),'native',id)
    if(o$status=='Available'){
        o$provenance<-prov
        o$payload$items[[1L]]$relation<-if(exact)'exact'else'rounded_unbounded'
        o<-sl_i3_canonical(o)
    }
    o
}
sl_c2_stat_prior <- function(t,code,prov,detail,r){
    o<-sl_a4_unavailable(t,code,prov,detail)
    o$reasons[[1L]]$prior<-r$outcome$reasons
    sl_i3_canonical(o)
}
